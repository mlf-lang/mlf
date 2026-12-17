"""Local handoff probe for one controlled run. Import only in the patched source."""
import hashlib
import json
import os
from pathlib import Path
import re
import runpy
import shutil
import subprocess
import time

ORDINARY = ["contracts","byte-array-storage","integer-demand","literal-arithmetic","string-compare","identity","filesystem","arguments","literal-arguments","panic"]
LEVELS = ["O0","O2"]
CUSTOM = ["numeric","cancellation"]
FLAGS = ["-XHaskell2010","-fpedantic-bottoms","-fno-state-hack","-dcore-lint","-rtsopts=ignoreAll","-package-env","-","-ihost/ghc","-itests/shared-host"]
SHARED = ["MLF.Host.Base","MLF.Host.IO","MLF.Host.Async","MLF.Primitive"]


def check(ok, what):
    if not ok:
        raise ValueError("host handoff: " + what)


def sig(x):
    return hashlib.sha256(json.dumps(x, sort_keys=True, separators=(",",":")).encode()).hexdigest()


def sha(p):
    with p.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def regular(p):
    return not p.is_symlink() and p.resolve(strict=True) == p and p.is_file() and p.stat().st_nlink == 1


def pairs(build):
    table = {}
    for m in SHARED:
        for e in ("hi", "o"):
            name = m.replace(".", "/") + "." + e
            path = build / name
            check(regular(path) and path.stat().st_size > 0, "unusable object pair")
            table[name] = sha(path)
    tree = build / "MLF"
    check(tree.resolve(strict=True)==tree and all(not f.is_symlink() for f in tree.rglob("*")),
          "noncanonical tree")
    actual = {str(x.relative_to(build)) for x in tree.rglob("*") if x.suffix in (".hi", ".o")}
    check(actual==set(table), "incorrect ordinary module closure")
    return table


def compiled(text):
    return re.findall(r"(?m)^\[\s*\d+\s*of\s*\d+\]\s*Compiling\s+([\w.]+)\s+\(", text)


def expected_modules(name, reused):
    check(name in ORDINARY + CUSTOM and (not reused or name in ORDINARY[1:]),"ineligible handoff")
    expected={"Main"}
    if name=="identity":
        expected.update(("SharedIdentity","ApplicativePure"))
    if name=="cancellation":
        expected.update(("MLF.Host.Base","MLF.Host.IO"))
    elif not reused:
        expected.update(SHARED)
    return expected


def validate_decision(name,copied,actual):
    check(copied in (0,4) and len(set(actual))==len(actual)
          and set(actual)==expected_modules(name,copied>0),"GHC decision differs")


class Probe:
    def __init__(self, root, out, ghc, mode):
        self.root, self.out, self.ghc, self.mode = root, out, Path(ghc), mode
        check(mode in ("A","B") and ghc==shutil.which("ghc"), "bad mode or compiler")
        self.seeds, self.events, self.provenance = {}, [], None
        self.diag = out.parent / "handoff-evidence"
        self.diag.mkdir(exist_ok=False)
        self.ghc_dir = self.ghc.resolve(strict=True).parent
        self.env_keys = ("GHC_ENVIRONMENT","GHC_PACKAGE_PATH","GHCRTS","CPATH","C_INCLUDE_PATH",
                         "CPLUS_INCLUDE_PATH","GCC_EXEC_PREFIX","COMPILER_PATH","LD_PRELOAD")
        check(all(not os.environ.get(k) for k in self.env_keys), "uncontrolled overrides")
        self.cost = 0.0
        self.times = {"compiler_identity":0.0,"preprocessing":0.0,"copy_verify":0.0}
        if self.mode=="B":
            begin=time.monotonic()
            self.provenance=self.full()
            self.cost+=time.monotonic()-begin
            self.times["compiler_identity"]=self.cost

    def full(self):
        package=self.ghc_dir / "ghc-pkg"
        if not package.exists():
            package=Path(shutil.which("ghc-pkg")).resolve(strict=True)
        check(subprocess.check_output([package,"list","--user","--simple-output"],timeout=15).strip()==b"",
              "non-empty user package db")
        check(subprocess.check_output([self.ghc,"--numeric-version"],timeout=15).strip()==b"9.14.1",
              "toolchain version")
        cc=Path(shutil.which("cc")).resolve(strict=True)
        shared=runpy.run_path(str(self.root/"tools/shared/generator_modules.py"))
        return shared["identity"](self.root,self.ghc.resolve(strict=True),cc)

    def closure(self, mode, index):
        # Obtain a dependency file and fully expanded input at the exact selected optimization.
        # No change to the real GHC command supplying the object.
        root=self.root
        fingerprints={}
        for module in SHARED:
            rel=module.replace(".", "/")+".hs"
            candidate=root/"host/ghc"/rel
            check(regular(candidate) and not (root/rel).exists()
                  and not (root/"tests/shared-host"/rel).exists(), "ambiguous source")
            fingerprints[rel]=sha(candidate)
        work=self.diag/("prep-%02d"%index)
        work.mkdir()
        dep=work/"dependencies"
        output=work/"effective.hs"
        subprocess.run([self.ghc,"-E","-cpp","-"+mode,*FLAGS,"-Iruntime",
                        "-optP-P","-optP-MD","-optP-MF","-optP"+str(dep),
                        "-keep-tmp-files","-tmpdir",work,"host/ghc/MLF/Host/IO.hs","-o",output],
                       cwd=root,timeout=30,check=True)
        flat=dep.read_text().replace("\\\n"," ")
        targets,sep,raw=flat.partition(":")
        check(sep and targets and "\\" not in raw and ":" not in raw, "unsupported preprocessor dependencies")
        hdr,generated={},[]
        for entry in raw.split():
            p=(root/entry).resolve(strict=True)
            check(p.is_file(),"non-file header")
            if p.is_relative_to(work):
                generated.append(sha(p))
            else:
                hdr[str(p)]=sha(p)
        check(any(Path(p).name=="MachDeps.h" for p in hdr),"MachDeps absent")
        return {"source":sig(fingerprints),"headers":sig(hdr),"generated":sig(sorted(generated)),
                "expanded":sha(output),"flags":sig(["-"+mode,*FLAGS,"-Iruntime"]),
                "environment":sig({k:os.environ.get(k) for k in (*self.env_keys,"PATH","LANG","LC_ALL","LD_LIBRARY_PATH")}),
                "provenance":self.provenance}

    def prepare(self, name, opt, flags, build, extra):
        start=time.monotonic()
        check(opt in LEVELS and name in ORDINARY+CUSTOM,"invalid selection")
        check(flags==["--make","-"+opt,*FLAGS,"-odir",build,"-hidir",build,"-Iruntime"],"flag drift")
        check(extra=={"numeric":["tests/shared-host/NumericOracle.c"],
                      "cancellation":["tests/shared-host/CancellationProbe.c","-threaded",
                                      "-optl-Wl,--wrap=mlf_ghc_host","-optl-Wl,--wrap=free"]}.get(name,())
              and build==self.out/(name+"-"+opt)
              and build.resolve(strict=True)==build and not any(build.iterdir()),"output or profile drift")
        before={"name":name,"opt":opt,"copied":0}
        if self.mode=="B" and name in ORDINARY:
            opened=time.monotonic()
            key=self.closure(opt,len(self.events))
            self.times["preprocessing"]+=time.monotonic()-opened
            before["key"]=key
            if name!="contracts":
                copying=time.monotonic()
                src,old,table=self.seeds[opt]
                check(key==old and pairs(src)==table,"seed no longer compatible")
                for rel,h in table.items():
                    dest=build/rel
                    dest.parent.mkdir(exist_ok=True,parents=True)
                    with (src/rel).open("rb") as a,dest.open("xb") as b:
                        shutil.copyfileobj(a,b)
                    check(regular(dest) and sha(dest)==h,"copy mismatch")
                check(pairs(build)==table,"handoff drift")
                before["copied"]=4
                self.times["copy_verify"]+=time.monotonic()-copying
        self.cost+=time.monotonic()-start
        before["pre"]=self.cost
        before["setup_seconds"]=time.monotonic()-start
        before["time"]=time.monotonic()
        return before

    def hold(self, data, reason):
        # Stop at the first observed discrepancy; retain only hashes, labels and counts.
        diagnostic={"prior":len(self.events),"current":data,"reason":reason}
        table=self.seeds.get(data["opt"])
        if table:
            diagnostic["seed"]=table[2]
        (self.diag/"hold.json").write_text(json.dumps(diagnostic,sort_keys=True))
        check(False,reason)

    def record(self, data, build, text):
        begin=time.monotonic()
        data["ghc_seconds"]=begin-data.pop("time")
        name,opt=data["name"],data["opt"]
        data["compiled"]=compiled(text)
        try:
            validate_decision(name,data["copied"],data["compiled"])
        except ValueError:
            self.hold(data,"GHC decision differs")
        if name in ORDINARY:
            table=pairs(build)
            data["module_bytes"]=table
            if name=="contracts":
                self.seeds[opt]=(build,data.get("key"),table)
            data["same_modules"]=self.seeds[opt][2]==table
            if not data["same_modules"]:
                self.hold(data,"ordinary common-module bytes differ")
        data["output_check_seconds"]=time.monotonic()-begin
        self.events.append(data)
        self.cost+=time.monotonic()-begin

    def end(self):
        if self.mode=="B":
            begin=time.monotonic()
            check(self.provenance==self.full(),"toolchain changed")
            self.times["compiler_identity"]+=time.monotonic()-begin
            check(all(pairs(src)==table for src,key,table in self.seeds.values()),"source output changed")
            self.cost+=time.monotonic()-begin
        check(len(self.events)==24 and {(e["opt"],e["name"]) for e in self.events}
              =={(v,n) for v in LEVELS for n in ORDINARY+CUSTOM},"incomplete event set")
        check(sum(e["copied"] for e in self.events)==(72 if self.mode=="B" else 0),"wrong reuse count")
        report={"events":self.events,"overhead":self.cost,"inside":self.times,"passed":True}
        (self.diag/"events.json").write_text(json.dumps(report,sort_keys=True))
