"""Fetch an exact GitHub upload and verify the final Windows SDK before running it."""
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import zipfile


def require(ok, message):
    if not ok:
        raise ValueError(message)


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def unpack(outer, sdk, destination, source, outer_hash, sdk_hash):
    require(sha(outer) == outer_hash, "GitHub ZIP digest mismatch")
    with zipfile.ZipFile(outer) as archive:
        require(archive.namelist() == [sdk.name], "unexpected GitHub ZIP inventory")
        with archive.open(sdk.name) as src, sdk.open("xb") as dst:
            shutil.copyfileobj(src, dst)
    require(sha(sdk) == sdk_hash, "SDK ZIP digest mismatch")
    # The SDK checksum is supplied by the independent reader of the producer upload.
    with zipfile.ZipFile(sdk) as archive:
        archive.extractall(destination)
    package = destination / sdk.stem
    release = json.loads((package / "release.json").read_bytes())
    require(release["commit"] == source and release["platform"] == "windows-x64", "SDK identity mismatch")
    sums = {}
    for line in (package / "CHECKSUMS").read_text(encoding="utf-8").splitlines():
        digest, name = line.split("  ", 1)
        require(name not in sums, "duplicate SDK checksum")
        sums[name] = digest
    actual = {p.relative_to(package).as_posix(): sha(p) for p in package.rglob("*")
              if p.is_file() and p != package / "CHECKSUMS"}
    require(actual == sums, "extracted SDK inventory mismatch")
    require(all(actual["bin/" + name + ".exe"] == release[key] for name, key in (
        ("emlf", "compiler_sha256"), ("mlfpkg", "manager_sha256"),
        ("mlf-build-runner", "build_runner_sha256"))), "SDK tool digest mismatch")
    return package


def main():
    repo = os.environ["GITHUB_REPOSITORY"]
    run = os.environ["QUALIFICATION_RUN"]
    source = os.environ["SOURCE_COMMIT"]
    binding = json.loads(os.environ["WINDOWS_SDK"])
    aid, job, attempt = (binding[k] for k in ("artifact_id", "producer_job", "producer_attempt"))
    require(all(re.fullmatch("[1-9][0-9]*", str(x)) for x in (run, aid, job, attempt)), "invalid producer identifiers")
    require(re.fullmatch("[0-9a-f]{40}", source) and all(re.fullmatch("[0-9a-f]{64}", binding[k])
            for k in ("artifact_sha256", "sdk_sha256")), "invalid source or digest")
    checkout = Path("qualified")
    require(subprocess.check_output(["git", "-C", checkout, "rev-parse", "HEAD"], text=True).strip() == source,
            "wrong qualification checkout")
    version = (checkout / "VERSION").read_text().strip()
    require(re.fullmatch(r"[0-9]+\.[0-9]+\.[0-9]+", version), "unexpected SDK version")
    out = Path("received")
    out.mkdir(exist_ok=False)
    api = ["gh", "api"]
    root = f"repos/{repo}/actions/"
    def receipt(endpoint, name):
        data = subprocess.check_output([*api, root + endpoint])
        (out / name).write_bytes(data)
        return json.loads(data)
    producer = receipt(f"jobs/{job}", "producer.json")
    artifact = receipt(f"artifacts/{aid}", "artifact.json")
    require(str(producer["run_id"]) == run and producer["head_sha"] == source
            and producer["run_attempt"] == int(attempt) and producer["conclusion"] == "success"
            and producer["name"].split(" / ")[-1] == "windows", "wrong producer job")
    require(artifact["id"] == int(aid) and artifact["name"] == "release-windows-x64" and not artifact["expired"]
            and str(artifact["workflow_run"]["id"]) == run and artifact["workflow_run"]["head_sha"] == source
            and artifact["digest"] == "sha256:" + binding["artifact_sha256"], "wrong artifact")
    outer = out / "github-upload.zip"
    flags = ["--allow-escape-sequences"] if "--allow-escape-sequences" in subprocess.check_output(
        [*api, "--help"], text=True) else []
    upload_log = subprocess.check_output([*api, root + f"jobs/{job}/logs", *flags]).decode("utf-8", "replace")
    lines = upload_log.splitlines()
    uploads = [i for i, line in enumerate(lines)
               if f"Artifact release-windows-x64.zip successfully finalized. Artifact ID {aid}" in line
               and re.search(rf"Artifact ID {aid}\b", line)]
    require(len(uploads) == 1, "expected one matching SDK upload in producer log")
    upload = uploads[0]
    excerpt = "\n".join(lines[max(0, upload - 12):upload + 1])
    require("SHA256 digest of uploaded artifact zip is " + binding["artifact_sha256"] in excerpt,
            "upload digest missing in the producer job log")
    (out / "upload.log").write_text(excerpt, encoding="utf-8")
    with outer.open("xb") as stream:
        subprocess.run([*api, root + f"artifacts/{aid}/zip", *flags], stdout=stream, check=True)
    sdk = out / f"mlf-{version}-windows-x64.zip"
    package = unpack(outer, sdk, Path(os.environ["RUNNER_TEMP"]) / "received SDK", source,
                     binding["artifact_sha256"], binding["sdk_sha256"])
    (out / "binding.json").write_text(json.dumps(dict(binding, source=source, run=run,
        receiver_run=os.environ["GITHUB_RUN_ID"], receiver_source=os.environ["GITHUB_SHA"],
        package=str(package), original_sdk=sdk.name), indent=2))
    with open(os.environ["GITHUB_ENV"], "a", encoding="utf-8") as env:
        print("RECEIVED_SDK=" + str(package), file=env)


if __name__ == "__main__":
    main()
