"""Generate a GHC-only diagnostic overlay for a production split build on Linux.

Build a separate hosted emlf with the generated overlay directory first on GHC's
module search path. Run the normal split workload with that binary. Each selected
crate gets an isolated name log. Match its LLVM digest, native link decisions and
final executable digests with the original producer before using the names.
"""
import argparse
import json
from pathlib import Path
import re


def replace(text, old, new, count=1):
    if text.count(old) != count:
        raise ValueError(f"unexpected occurrence count for {old!r}")
    return text.replace(old, new)


def sources(source, output, owners):
    if not owners or not all(re.fullmatch(r"[a-z0-9][a-z0-9-]*", name) for name in owners):
        raise ValueError("invalid library crate name")
    directory = source / "libraries/mlf-llvm/Bootstrap/LLVM"
    opt = (directory / "Optimize.hs").read_text(encoding="utf-8")
    gen = (directory / "Codegen.hs").read_text(encoding="utf-8")
    log_prefix = (output.resolve() / "names").as_posix() + "/"
    if any(ord(c) < 32 or ord(c) == 127 for c in log_prefix):
        raise ValueError("control character in output path")
    gen = replace(gen, "  import MLF.Primitive;", """  import MLF.Primitive;
  import qualified System.IO.Unsafe as Unsafe;
  import qualified System.IO as HIO;
  import qualified System.Environment as Env;
  import qualified Data.List as DL;
  import qualified MLF.Host.Base as HB;
  import qualified Prelude as HP;
""")
    anchor = "  resultSymbol :: XName -> String;"
    helpers = r'''  {-# NOINLINE traceSink #-};
  traceSink :: HP.Maybe HIO.Handle;
  traceSink = Unsafe.unsafePerformIO (do {
    argv <- Env.getArgs;
    case DL.find (\owner -> HP.any (DL.isInfixOf ("/jobs/library-prelude-" HP.++ owner HP.++ "/")) argv)
           (OWNERS :: [HP.String]) of {
      HP.Nothing -> HP.pure HP.Nothing;
      HP.Just owner -> do {
        h <- HIO.openFile (LOG_PREFIX HP.++ owner HP.++ ".log") HIO.AppendMode;
        HIO.hSetBuffering h HIO.LineBuffering;
        HP.pure (HP.Just h)
      }
    }
  });
  {-# NOINLINE profileName #-};
  profileName (XName n hint) symbol = case traceSink of {
    HP.Nothing -> symbol;
    HP.Just h -> Unsafe.unsafePerformIO (do {
      HIO.hPutStrLn h ("MLF-NAME " HP.++ HP.show n HP.++ " " HP.++ HB.unpack hint);
      HP.pure symbol
    })
  };
'''
    helpers = helpers.replace("OWNERS", json.dumps(owners))
    helpers = helpers.replace("LOG_PREFIX", json.dumps(log_prefix, ensure_ascii=False))
    gen = replace(gen, anchor, helpers + anchor)
    for kind in ("result", "worker", "st.worker"):
        symbol = f'"@mlf.{kind}." ++ showInt (O.nameId name)'
        gen = replace(gen, symbol, "profileName name (" + symbol + ")")
    anchor = "  nameId :: XName -> Int;"
    opt = replace(opt, anchor, r'''  freshFrom (XName _ hint) = Fresh (\seed -> (,) (XName seed hint) (L.advanceIdentity seed 1));
''' + anchor)
    opt = replace(opt, "renamed <- freshName;", "renamed <- freshFrom n;", 2)
    opt = replace(opt, r"(\ignored -> freshName) ds", r"(\entry -> freshFrom (L.fst entry)) ds")
    opt = replace(opt, r"(\ignored -> freshName) bound", "freshFrom bound")
    return {"Codegen.hs": gen, "Optimize.hs": opt}


def write_overlay(source, output, owners):
    files = sources(source, output, owners)
    output.mkdir(parents=True, exist_ok=False)
    (output / "names").mkdir()
    directory = output / "overlay/Bootstrap/LLVM"
    directory.mkdir(parents=True)
    for name, text in files.items():
        (directory / name).write_bytes(text.encode("utf-8"))


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--source", type=Path, default=Path(__file__).resolve().parents[3])
    cli.add_argument("--output", type=Path, required=True, help="new scratch directory")
    cli.add_argument("--crate", required=True, action="append", help="library package name, repeatable")
    args = cli.parse_args()
    write_overlay(args.source, args.output, args.crate)
