#!/usr/bin/env python3
"""Check both user backends against an independently sealed Message installation.

Build each installation with tools/shared/build_prepared.py --library-manifest
examples/packages/message/mlf-package.json --module Message --native-config CONFIG
--output FRESH. Omit backend from CONFIG for LLVM or set it to mlf-ncg for Darwin.
"""

import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile


def digest(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def exercise(compiler, provider_backend, work):
    def run(*command):
        result = subprocess.run(command, cwd=work, capture_output=True, timeout=300)
        require(result.returncode == 0, (command, result.stderr))
        return result.stdout

    installation = json.loads(run(compiler, "--native-install-info"))
    require(installation.get("backend", "llvm") == provider_backend, "unexpected installed producer")
    runtime = installation["runtime"]
    providers = [p for p in installation["providers"] if p["contract"]["status"] == "eligible"]
    require(len(providers) == 1, "expected one sealed Message provider")
    provider = providers[0]
    if provider_backend == "mlf-ncg":
        require("llvm" not in provider and installation["codegen"]["backend"] == provider_backend,
                "direct installation advertised an LLVM provider")
    source = work / "Main.emlf"
    source.write_text('module Main where\nimport qualified Message as M\n'
                      'main = putStrLn (M.render (M.Message "from sealed Message"))\n')
    for backend in ("llvm", "mlf-ncg"):
        stage, output = work / (backend + "-build"), work / backend
        receipt = stage / "receipt.json"
        result = run(compiler, "build", "--backend=" + backend, source, "-o", output, "--build-dir", stage)
        require(result.strip() == bytes(receipt), "receipt path")
        require(run(output) == b"from sealed Message\n", "wrong installed program output")
        report = json.loads(receipt.read_text())
        require(report["complete"] and report["format"] == "MLF-NATIVE-PROGRAM-BUILD-3"
                and report["output_sha256"] == digest(output)
                and report["user_object_sha256"] == digest(stage / "program.o"), "wrong build receipt")
        require(report["runtime_reused"] and len(report["native_providers"]) == 1,
                "compiler bypassed an installed provider")
        link = next(cmd["command"] for cmd in report["commands"] if cmd["phase"] == "link")
        for record in [runtime, provider["object"]]:
            require(record in report["link_objects"] and record["path"] in link
                    and digest(record["path"]) == record["sha256"], "wrong installed link input")
        if backend == "mlf-ncg":
            require(report["backend"] == backend and report["producer"]["sha256"] == digest(compiler)
                    and report["llvm_jobs"] == 0 and report["object_jobs"] == 1
                    and not list(stage.glob("*.ll")) and not list(stage.glob("llvm.*")),
                    "direct producer or artifact mismatch")
            require([cmd["phase"] for cmd in report["commands"]] == ["target", "link"],
                    "unexpected external tool phase")
        else:
            require(report["llvm_jobs"] == 1 and digest(stage / "program.ll") == report["llvm_sha256"],
                    "LLVM control missing")
        print(f"PASS {provider_backend} provider with {backend} user program")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path, required=True)
    parser.add_argument("--provider-backend", choices=("llvm", "mlf-ncg"), required=True)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="mlf-direct-install-") as directory:
        exercise(args.compiler.resolve(strict=True), args.provider_backend, Path(directory).resolve())
