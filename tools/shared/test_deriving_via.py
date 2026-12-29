"""Run the deriving-via runtime witnesses with an authenticated compiler."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

from test_direct import authenticate_build

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tools/testing"))
from receipt_selection import identity, select

PREFIX = "deriving-via/"
STAGES = ("interpreter", "llvm")
CHECK = ROOT / "tests/fixtures/deriving-via/check.sh"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-receipt", type=Path, required=True)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    record = {"complete": False, "commands": []}

    def save():
        if args.output is not None:
            args.output.mkdir(parents=True, exist_ok=True)
            temp = args.output / "receipt.json.tmp"
            temp.write_text(json.dumps(record, indent=2, sort_keys=True) + "\n")
            temp.replace(args.output / "receipt.json")

    save()
    try:
        selected = select(PREFIX, STAGES)
        if selected:
            record.update(scope="focused", selected_ids=[identity(PREFIX, selected)])
        receipt = args.build_receipt.resolve(strict=True)
        tools = receipt.parent / "bin"
        producer = authenticate_build(receipt, tools, ROOT)
        record.update(
            kind="deriving-via",
            producer_receipt_sha256=hashlib.sha256(receipt.read_bytes()).hexdigest(),
            compiler=producer["outputs"]["emlf"],
        )
        for stage in (selected,) if selected else STAGES:
            row = {"label": stage, "complete": False}
            record["commands"].append(row)
            save()
            subprocess.run(
                [CHECK, "--exact", stage],
                cwd=ROOT,
                env={**os.environ, "EMLF": str(tools / "emlf")},
                check=True,
                timeout=300,
            )
            row["complete"] = True
        record["complete"] = True
        save()
    except BaseException as error:
        record["complete"] = False
        record["error"] = f"{type(error).__name__}: {error}"
        save()
        raise


if __name__ == "__main__":
    main()
