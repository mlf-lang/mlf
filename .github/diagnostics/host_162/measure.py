"""Inspect the ordinary shared-host adapter. Not a gate or a producer."""
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import shutil
import subprocess
import time

from _pilot import (check, sig, sha, regular, ORDINARY, CUSTOM, SHARED, LEVELS, compiled,
                    Probe, validate_decision)

ORIGINAL="e90578a1c358832761181fe7c685c7ca386e45cad4632c1f7b0fabb720bbe57a"
OVERLAY="643b7e0d15708d4772141cd92c7c3b6a92d4e91727c3cec39576e32600977b4c"
HELPER="f2824f64ce75b64bac9399979d5e38d36b06ea8b625312f0f8f958f6e1b32ee8"
EDITS=[["steps=[]\n","steps=[]\nfrom _pilot import Probe\nmeasurement=Probe(root, out, a.ghc, (root / '.measured-arm').read_text().strip())\n"],["        run(name+'-'+opt+'-build',","        context=measurement.prepare(name,opt,flags,build,extra)\n        trace=run(name+'-'+opt+'-build',"],["        return binary\n","        measurement.record(context,build,trace)\n        return binary\n"],["    receipt['passed']=True\n","    measurement.end()\n    receipt['passed']=True\n"]]
LABEL_HASH="4998750fed9f2c2c7fd2a794b61bfd68ffbb5ef1c1452b2d6e7b880cc73d6461"
BASE=os.environ["MEASURE_BASE"]
TREE=os.environ["MEASURE_TREE"]
check(re.fullmatch("[a-f0-9]{40}",BASE) and re.fullmatch("[a-f0-9]{40}",TREE),"unqualified base")
ORDER=("AB","BA","BA","AB")
WORKDIR=Path(os.environ["RUNNER_TEMP"])/"measurement-162-shared-host"
RECEIPTS=WORKDIR/"records"
STARTED=float(os.environ["MEASURE_START"])
LIMIT=1020
OUT=Path(".mlf-build/shared-host-contracts")
SCRIPT=Path("tests/shared-host/run.py")
RECORD={"git":os.environ["GITHUB_SHA"],"base":BASE,"tree":TREE,"run":os.environ["GITHUB_RUN_ID"],
        "attempt":os.environ["GITHUB_RUN_ATTEMPT"], "pairs":[], "arms":[], "complete":False,
        "scope":"Only full shared-host-adapter command and measured setup, not an integration-gate result."}


def load(path):
    return json.loads(path.read_text())


def git(*args):
    return subprocess.check_output(["git",*args], text=True, timeout=60).strip()


def publish():
    (RECEIPTS/"summary.json").write_text(json.dumps(RECORD,sort_keys=True,indent=2)+"\n")


def prepare(arm):
    check(shutil.disk_usage(WORKDIR).free>4*1024**3,"space")
    box=WORKDIR/"fixed"
    check(not box.exists(),"fresh tree")
    subprocess.run(["git","worktree","add","--detach",str(box),BASE],timeout=45,check=True)
    check(git("-C",str(box),"rev-parse","HEAD^{tree}")==TREE and
          git("-C",str(box),"status","--porcelain")=="" and not (box/".mlf-build").exists(),"dirty source")
    original=box/SCRIPT
    check(sha(original)==ORIGINAL,"source changed")
    body=original.read_text()
    for old,new in EDITS:
        check(body.count(old)==1,"overlay no longer applies")
        body=body.replace(old,new)
    original.write_text(body)
    check(sha(original)==OVERLAY,"overlay changed")
    helper=Path(__file__).with_name("_pilot.py")
    check(sha(helper)==HELPER and not (original.parent/"_pilot.py").exists(),"helper identity")
    shutil.copyfile(helper,original.parent/"_pilot.py")
    (box/".measured-arm").write_text(arm)
    return box


def normalize_build(raw):
    # Only remove authorized progress rows; never discard warnings, diagnostics or application output.
    keep=[]
    for line in raw.splitlines(keepends=True):
        x=re.match(rb"^\[\s*\d+\s*of\s*\d+\]\s*(Compiling|Linking)\s+(\S+)",line)
        if x and x[1]==b"Compiling":
            parsed=compiled(line.decode("utf-8","replace"))
            if len(parsed)==1 and parsed[0] in SHARED:
                continue
            if len(parsed)==1:
                line=line[x.start(1):]
        elif x and x[1]==b"Linking":
            line=line[x.start(1):]
        keep.append(line)
    return b"".join(keep)


def anchor(box,tools,phase):
    # Outside each timed command, identical in both arms; retain diagnostics separately.
    place=box/".mlf-build"/("witness-"+phase)
    place.mkdir(parents=True,exist_ok=False)
    witness=Probe(box,place/"unused",tools[0],"A")
    witness.provenance=witness.full()
    return {"profiles":{opt:witness.closure(opt,i) for i,opt in enumerate(LEVELS)},
            "native":{Path(t).name:sha(Path(t).resolve(strict=True)) for t in tools}}


def verify_profile(events,witness,arm):
    check(arm in ("A","B"),"arm")
    kinds={"source","headers","generated","expanded","flags","environment","provenance"}
    check(set(witness["profiles"])==set(LEVELS)
          and all(set(key)==kinds and all(re.fullmatch("[a-f0-9]{64}",val) for val in key.values())
                  for key in witness["profiles"].values())
          and witness["profiles"]["O0"]["flags"]!=witness["profiles"]["O2"]["flags"],
          "missing toolchain witness")
    names={x+"-"+o for x in ORDINARY+CUSTOM for o in LEVELS}
    check(set(events)==names,"missing request")
    for tag,row in events.items():
        name,opt=row["name"],row["opt"]
        check(tag==name+"-"+opt and opt in LEVELS and name in ORDINARY+CUSTOM,"request identity")
        direct=arm=="A" or name in CUSTOM
        expected=0 if direct or name=="contracts" else 4
        check(row["copied"]==expected and (("key" not in row) if direct else
              row.get("key")==witness["profiles"][opt]),"unverified provenance or profile")
        validate_decision(name,expected,row["compiled"])
        if name in ORDINARY:
            check(set(row["module_bytes"])=={m.replace(".","/")+"."+ext for m in SHARED for ext in ("hi","o")}
                  and all(re.fullmatch("[a-f0-9]{64}",s) for s in row["module_bytes"].values())
                  and row["same_modules"] is (row["module_bytes"]==events["contracts-"+opt]["module_bytes"]),
                  "incomplete or inconsistent ordinary inventory")
            if expected:
                check(row["same_modules"],"bad reuse")


def validate_contract(log,report,receipt_digest):
    check(log["passed"] is True and report["exit_code"]==0 and report["complete"] is True
          and report["status"]=="pass" and report["suite"]=="shared-host-adapter" and not report["missing_ids"],
          "framework or producer failure")
    check(report["adapter_receipt"]["sha256"]==receipt_digest,"wrong receipt")
    ids=report["expected_ids"]
    check(len(ids)==len(set(ids))==72 and sig(ids)==LABEL_HASH and ids==["shared-host/"+k for k in log["selected_cases"]]
          and ids==[v["id"] for v in report["results"]] and all(v["status"]=="pass" for v in report["results"]),
          "inventory changed")
    rows=log["steps"]
    check(len(rows)==len({r["name"] for r in rows})==103 and all(r["passed"] is True for r in rows),"incomplete steps")
    aggregate=[r for r in rows if "argv" not in r]
    check(aggregate==[{"name":"array-types-are-distinct","checks":["CrossArrayRead-build","CrossArrayWrite-build"],
                      "passed":True}],"cross-array negatives")
    commands=[r for r in rows if "argv" in r]
    check(len(commands)==102 and sum(r["returncode"]!=0 for r in commands)==15 and
          all(r["returncode"]==r["expected_returncode"] for r in commands),"exit vector")
    expected_bad={"CrossArrayRead-build","CrossArrayWrite-build","native-canonical-invalid"}
    expected_bad.update(k for k in log["selected_cases"] if k.startswith(("panic-","native-environment-")))
    check(expected_bad=={r["name"] for r in commands if r["returncode"]!=0}
          and all(r["returncode"] in (0,1) and r["argv"] and r["log"]==r["name"]+".log" and
                  ("stderr_log" not in r or r["stderr_log"]==r["name"]+".stderr") for r in commands),
          "negative inventory or missing command")
    by_name={r["name"]:r for r in rows}
    check([v["evidence"] for v in report["results"]]==[by_name[n] for n in log["selected_cases"]],
          "receipt-to-report mismatch")
    return ids,rows,commands


def inspect(box,arm,index,witness):
    output=box/OUT
    report=load(box/".mlf-build/host-report.json")
    log=load(output/"receipt.json")
    event=load(output.parent/"handoff-evidence/events.json")
    ids,rows,commands=validate_contract(log,report,sha(output/"receipt.json"))
    check(event["passed"] is True,"missing probe completion")
    check(all(sha(box/p)==h for p,h in log["sources"].items()) and sha(box/SCRIPT)==OVERLAY and
          sha((box/SCRIPT).with_name("_pilot.py"))==HELPER,"input drift")
    events={row["name"]+"-"+row["opt"]:row for row in event["events"]}
    builds={x+"-"+o for x in ORDINARY+CUSTOM for o in LEVELS}
    check(set(events)==builds and len(event["events"])==24,"request map")
    verify_profile(events,witness,arm)
    raw_logs,outputs={},{}
    for row in commands:
        for key in ("log","stderr_log"):
            if key not in row:
                continue
            name=row[key]
            path=output/name
            check(path.parent==output and regular(path),"bad stream path")
            raw_logs[name]=sha(path)
            if key=="log" and row["name"].endswith("-build") and row["name"][:-6] in events:
                req=events[row["name"][:-6]]
                raw=path.read_bytes()
                check(compiled(raw.decode("utf-8","replace"))==req["compiled"],"compile log mismatch")
                outputs[name]=hashlib.sha256(normalize_build(raw)).hexdigest()
            else:
                outputs[name]=raw_logs[name]
    products={}
    for name in sorted(builds):
        sub=output/name
        check(regular(sub/"probe"),"missing linked probe")
        for path in sorted(sub.rglob("*")):
            check(not path.is_symlink(),"unexpected product link")
            if path.is_file():
                check(regular(path),"invalid staged product")
                products[str(path.relative_to(output))]=sha(path)
        expected={Path(*m.split(".")).with_suffix("."+ext)
                  for m in (set(events[name]["compiled"])|set(SHARED) if events[name]["copied"]
                            else set(events[name]["compiled"])) for ext in ("hi","o")}
        check(all(regular(sub/p) for p in expected),"missing requested object pair")
    for name in ("ownership","native-oracle","native-environment-clang","native-environment-gcc"):
        check(regular(output/name),"missing native oracle")
        products[name]=sha(output/name)
    # A cold arm must agree across ordinary builds before any handoff is credited.
    ordinary=[e for e in events.values() if e["name"] in ORDINARY]
    check(len(ordinary)==20,"ordinary coverage")
    counts=[len(ordinary),sum(e["copied"] for e in events.values()),
            sum(len(e["compiled"]) for e in events.values())]
    times={opt:round(sum(e["ghc_seconds"] for e in events.values() if e["opt"]==opt),6) for opt in LEVELS}
    profiled={opt:round(sum(e["ghc_seconds"]+e["setup_seconds"]+e["output_check_seconds"]
                            for e in events.values() if e["opt"]==opt),6) for opt in LEVELS}
    incompatible=[k for k,v in events.items() if v.get("same_modules") is False]
    # Plain case labels, expected exits and independent command digests allow a
    # second check without exposing raw command arguments or the environment.
    ledger=[[q["name"],q["returncode"],q["expected_returncode"],sig(q["argv"]),sig(q),
             "stderr_log" in q,q["passed"]] for q in commands]
    det={"ids":sig(ids),"argv_exits":sig(rows),"sources":sig(log["sources"]),"raw_logs":raw_logs,
         "case_ids":ids,"commands":ledger,"source_hashes":log["sources"],
         "aggregate":next(r for r in rows if "argv" not in r),
         "observations":outputs,"artifacts":products,"events":event["events"],"incompatible":incompatible,
         "toolchain":witness,"overhead_s":event["overhead"],"breakdown_s":event["inside"],
         "framework":sha(box/".mlf-build/host-report.json"),"receipt":sha(output/"receipt.json")}
    detail=RECEIPTS/(str(index)+arm+".json")
    detail.write_text(json.dumps(det,sort_keys=True,indent=2)+"\n")
    return {"detail":sha(detail),"incompatible":incompatible,"counts":counts,"ghc_s":times,"build_s":profiled,
            "overhead_s":event["overhead"],"breakdown_s":event["inside"],"toolchain":sig(witness),
            "ids":det["ids"],"transcript":det["argv_exits"],
            "inputs":det["sources"],"observations":sig(outputs),"products":sig(products),
            "n_output":len(outputs),"n_products":len(products),"n_commands":len(commands)}


def arm_run(index,arm):
    item={"arm":arm,"pair":index,"finished":False}
    RECORD["arms"].append(item)
    box=prepare(arm)
    tools=[shutil.which(k) for k in ("ghc","gcc","clang","cc")]
    check(all(tools),"toolchain")
    argv=["python3","-B","tools/testing/run.py","shared-host-adapter","--report",
          ".mlf-build/host-report.json","--",tools[0],"--native-oracles","--output",str(OUT)]
    t0=time.monotonic()
    witness=anchor(box,tools,"before")
    item["preflight_s"]=time.monotonic()-t0
    check(time.time()-STARTED < LIMIT-75,"insufficient time after toolchain preflight")
    began=time.monotonic()
    usage=resource.getrusage(resource.RUSAGE_CHILDREN)
    with subprocess.Popen(argv,cwd=box) as ret:
        try:
            ret.wait(timeout=min(180,max(1,LIMIT+STARTED-time.time()-20)))
        except subprocess.TimeoutExpired:
            ret.terminate()
            try:
                ret.wait(timeout=9)
            except subprocess.TimeoutExpired:
                ret.kill()
            raise
    elapsed=time.monotonic()-began
    done=resource.getrusage(resource.RUSAGE_CHILDREN)
    item.update(exit=ret.returncode, wall=elapsed,cpu=done.ru_utime+done.ru_stime-usage.ru_utime-usage.ru_stime)
    publish()
    if ret.returncode:
        # A failed adapter still identifies where the probe stopped. Never upload raw
        # process environments, unfiltered exception strings, source, or command lines.
        partial={}
        evidence=box/OUT.parent/"handoff-evidence/hold.json"
        if evidence.exists() and regular(evidence) and evidence.stat().st_size<16384:
            partial["hold"]=load(evidence)
        receipt=box/OUT/"receipt.json"
        if receipt.exists() and regular(receipt) and receipt.stat().st_size<1048576:
            logged=load(receipt)
            partial.update(receipt=sha(receipt),n_steps=len(logged["steps"]),
                           commands=sig(logged["steps"]),n_passed=sum(e["passed"] is True for e in logged["steps"]))
        item.update(partial=partial,toolchain=sig(witness))
        publish()
        check(False,"adapter failed")
    t0=time.monotonic()
    check(witness==anchor(box,tools,"after"),"toolchain or input drift")
    item["postflight_s"]=time.monotonic()-t0
    item.update(inspect(box,arm,index,witness))
    publish()
    check(not item["incompatible"],"ordinary baseline or handed-off object bytes inconsistent")
    subprocess.run(["git","worktree","move",str(box),str(WORKDIR/("case-"+str(index)+arm))],timeout=25,check=True)
    item["finished"]=True
    publish()
    return item


def main():
    check(git("rev-parse","HEAD^")==BASE and git("rev-parse",BASE+"^{tree}")==TREE and
          git("rev-parse","HEAD")==RECORD["git"] and RECORD["attempt"]=="1","unexpected tree, parent or attempt")
    baseline=None
    for index,order in enumerate(ORDER,1):
        check(time.time()-STARTED < LIMIT-2*115,"insufficient budget for complete next pair")
        pair={}
        for arm in order:
            check(time.time()-STARTED < LIMIT-105,"insufficient budget for next arm")
            row=arm_run(index,arm)
            identity={k:row[k] for k in ("ids","transcript","inputs","toolchain","observations","products","n_output",
                                         "n_products","n_commands")}
            if baseline is None:
                baseline=identity
            row["different"]=[k for k in baseline if identity[k]!=baseline[k]]
            publish()
            check(not row["different"],"reference or observation or byte mismatch")
            pair[arm]=row
        a,b=pair["A"],pair["B"]
        check(a["counts"]==[20,0,120] and b["counts"]==[20,72,48],
              "wrong physical compilation counts")
        RECORD["pairs"].append({"index":index,"order":order,"delta":a["wall"]-b["wall"],
                                "cpu_delta":a["cpu"]-b["cpu"]})
        publish()
    RECORD["complete"]=True


if __name__=="__main__":
    RECEIPTS.mkdir(parents=True,exist_ok=False)
    try:
        main()
    except Exception as e:
        RECORD["exception"]=type(e).__name__
        if isinstance(e,ValueError) and str(e).startswith("host handoff: "):
            RECORD["reason"]=str(e)
        raise
    finally:
        RECORD["total_s"]=time.time()-STARTED
        publish()
        print("host diagnostic",RECORD["run"],RECORD["complete"],sha(RECEIPTS/"summary.json"))
