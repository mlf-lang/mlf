"""Instrument evaluated map reads in the shared Haskell compiler sources.

Use a separate GHC-hosted diagnostic executable and a fresh MLF67_MAP_SITES
file for each single-capability invocation. Verify its checked artifacts or
emitted LLVM against the ordinary compiler before interpreting counts.
"""
import argparse
import hashlib
import json
from pathlib import Path
import re

IMPORT = re.compile(r"^  import qualified Bootstrap\.IntMap as (\w+);[ \t]*$")
OPAQUE = re.compile(r'''"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])'|--|\{-|-\}''')
COMMENT_BOUNDARY = re.compile(r"\{-|-\}")
CALLS = "lookup|get|member|findWithDefault|notMember"
HASKELL_COUNTER = r'''{-# LANGUAGE ForeignFunctionInterface #-}
{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
module MlfIntMapSites (at2,at3) where
import Foreign.C.Types (CInt(..))
import System.IO.Unsafe (unsafePerformIO)
foreign import ccall unsafe "mlf67_note_map_site" note :: CInt -> IO ()
{-# NOINLINE observe #-}
observe :: Int -> a -> a
observe i value = unsafePerformIO (note (fromIntegral i) >> return value)
at2 :: Int -> (a -> b -> c) -> a -> b -> c
at2 i f x y = observe i (f x y)
at3 :: Int -> (a -> b -> c -> d) -> a -> b -> c -> d
at3 i f x y z = observe i (f x y z)
'''
C_COUNTER = r'''#include <stdint.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#define NSITES COUNT_SITES
static uint64_t counts[NSITES];
static void finish(void) {
    const char *path=getenv("MLF67_MAP_SITES");
    if (!path) return;
    FILE *f=fopen(path,"wx");
    if(!f) abort();
    for (unsigned i=0;i<NSITES;i++) if (fprintf(f,"%" PRIu64 "\n",counts[i])<0) abort();
    if(fclose(f)) abort();
}
__attribute__((constructor)) static void setup(void) { if(atexit(finish)) abort(); }
void mlf67_note_map_site(int i) {
    if(i<0 || (unsigned)i>=NSITES) abort();
    ++counts[i];
}
'''


def digest(data):
    return hashlib.sha256(data).hexdigest()


def mask_line(line, depth):
    """Keep code offsets while hiding comments and literals from the matcher."""
    result = list(line)
    position = 0
    while position < len(line):
        if depth:
            marker = COMMENT_BOUNDARY.search(line, position)
            end = marker.end() if marker else len(line)
            result[position:end] = " " * (end - position)
            if marker:
                depth += 1 if marker.group() == "{-" else -1
            position = end
            continue
        token = OPAQUE.search(line, position)
        if not token:
            break
        word = token.group()
        if word == "--":
            result[token.start():] = " " * (len(line) - token.start())
            break
        if word == "{-":
            depth = 1
            result[token.start():token.end()] = "  "
        elif word.startswith(('"', "'")):
            result[token.start():token.end()] = " " * len(word)
        position = token.end()
    return "".join(result), depth


def instrument(path, raw, sites):
    text = raw.decode("utf-8")
    lines = text.splitlines()
    depth = 0
    source = []
    for line in lines:
        code, depth = mask_line(line, depth)
        source.append((line, code))
    if depth:
        raise ValueError(f"unterminated block comment in {path}")
    imports = [(i, match) for i, (_, code) in enumerate(source) if (match := IMPORT.fullmatch(code))]
    if not imports:
        return None
    if len(imports) != 1:
        raise ValueError(f"expected one qualified IntMap import in {path}")
    position, match = imports[0]
    patterns = r"(?<![\w.'])" + re.escape(match[1]) + r"\.(" + CALLS + r")(?![\w'])"
    if path == "libraries/mlf-llvm/Bootstrap/LLVM/Optimize.hs":
        patterns += r"|(?<![\w.'])usesName(?![\w'])"
    api = re.compile(patterns)
    first = len(sites)
    output = []
    for i, (line, code) in enumerate(source):
        if i == position:
            output.extend([line, "  import qualified MlfIntMapSites as MlfIntMapSites;"])
            continue
        if code.startswith("  usesName ") and ("::" in code or " tree =" in code):
            output.append(line)
            continue
        parts, end = [], 0
        for call in api.finditer(code):
            token = line[call.start():call.end()]
            operation = token.rsplit(".", 1)[-1]
            index = len(sites)
            arity = 3 if operation == "findWithDefault" else 2
            parts.extend([line[end:call.start()], f"(MlfIntMapSites.at{arity} {index} {token})"])
            sites.append(dict(id=index, path=path, line=i + 1, operation=operation))
            end = call.end()
        output.append("".join(parts) + line[end:])
    return ("\n".join(output) + "\n").encode() if len(sites) != first else None


def prepare(source, output):
    libraries = source / "libraries"
    if not libraries.is_dir():
        raise ValueError("expected a repository containing libraries/")
    sites, modules, contents = [], {}, {}
    for path in sorted(libraries.glob("*/**/*.hs"), key=lambda p: p.relative_to(libraries).parts):
        relative = path.relative_to(source)
        owner = Path(*relative.parts[2:]).as_posix()
        raw = path.read_bytes()
        changed = instrument(relative.as_posix(), raw, sites)
        if changed is not None:
            if owner in contents:
                raise ValueError(f"duplicate overlay module {owner}")
            contents[owner] = changed
            modules[owner] = dict(source=digest(raw), overlay=digest(changed))
    if not sites:
        raise ValueError("no evaluated read sites found")
    output.mkdir(parents=True, exist_ok=False)
    directory = output / "overlay"
    for owner, changed in contents.items():
        target = directory / owner
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(changed)
    hs = HASKELL_COUNTER.encode()
    c = C_COUNTER.replace("COUNT_SITES", str(len(sites))).encode()
    (directory / "MlfIntMapSites.hs").write_bytes(hs)
    (output / "count.c").write_bytes(c)
    manifest = dict(sites=sites, modules=modules, haskell=digest(hs), c=digest(c))
    (output / "sites.json").write_bytes((json.dumps(manifest, indent=2) + "\n").encode())
    return manifest


def read_counts(sites, raw):
    rows = raw.decode("ascii").splitlines()
    if len(rows) != len(sites) or not sites:
        raise ValueError("counter length differs from the source manifest")
    result = []
    for i, (site, row) in enumerate(zip(sites, rows)):
        if site.get("id") != i or not re.fullmatch(r"(?:0|[1-9][0-9]{0,19})", row):
            raise ValueError(f"invalid counter or source id at row {i}")
        count = int(row)
        if count >= 1 << 64:
            raise ValueError(f"counter outside uint64 range at row {i}")
        result.append(dict(site, evaluations=count))
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    setup = commands.add_parser("prepare")
    setup.add_argument("source", type=Path)
    setup.add_argument("output", type=Path)
    report = commands.add_parser("report")
    report.add_argument("manifest", type=Path)
    report.add_argument("counts", type=Path)
    args = parser.parse_args()
    if args.command == "prepare":
        doc = prepare(args.source, args.output)
        print(f"{len(doc['sites'])} sites in {len(doc['modules'])} source modules")
    else:
        sites = json.loads(args.manifest.read_bytes())["sites"]
        print(json.dumps(read_counts(sites, args.counts.read_bytes()), indent=2))


if __name__ == "__main__":
    main()
