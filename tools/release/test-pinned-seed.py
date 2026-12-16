#!/usr/bin/env python3
"""Check the supported release path offline, including the terminal failure cases."""

import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import tarfile
import tempfile
import unittest


FETCH = Path(__file__).resolve().with_name("fetch-seed.sh")
PACKAGE = "mlf-0.0.1-linux-x64"
ARCHIVE = PACKAGE + ".tar.gz"
SOURCE = "a1" * 20
CONTENTS = {
    "COMMIT": (SOURCE + "\n").encode(),
    "libexec/emlf": b"compiler fixture\n",
    "libexec/mlfpkg": b"manager fixture\n",
}
# This mock copies inert files only; no API endpoint or tool from the tarball is run.
MOCK_GH = r"""#!/usr/bin/env python3
import json, os, pathlib, shutil, sys
root = pathlib.Path(os.environ["FIXTURES"])
args = sys.argv[1:]
with (root / "calls").open("a") as f:
    f.write(json.dumps(args) + "\n")
if os.environ["DOWNLOAD"] != "ok":
    sys.exit(23)
if args[:2] != ["release", "download"] or args[-2] != "--dir":
    sys.exit(24)
for name in (os.environ["ARCHIVE"], "SHA256SUMS"):
    shutil.copyfile(root / name, pathlib.Path(args[-1]) / name)
"""


def sha(data):
    return hashlib.sha256(data).hexdigest()


class ReleasePins(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="mlf-pinned-release-")
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.mock = self.root / "gh"
        self.mock.write_text(MOCK_GH)
        self.mock.chmod(0o755)
        self.count = 0

    def check_fetch(self, *, transport="release", contents=None, sums="ok",
                    unavailable=False, invalid_pin=None, tool_pins_only=False, expected="accept"):
        # Give each invocation a fresh archive, export file and extraction root.
        self.count += 1
        base = self.root / str(self.count)
        base.mkdir()
        output = base / "out"
        package = output / PACKAGE
        exports = base / "env"
        prior = "UNRELATED=preserved\n"
        exports.write_text(prior)
        archive = base / ARCHIVE
        with tarfile.open(archive, "w:gz") as f:
            for name, data in (CONTENTS if contents is None else contents).items():
                item = tarfile.TarInfo(f"{PACKAGE}/{name}")
                item.size = len(data)
                item.mode = 0o644
                f.addfile(item, io.BytesIO(data))
        # Re-pin the outer archive even when a member is wrong or absent. The
        # release checksum or archive pin must not mask a broken inner check.
        digest = sha(archive.read_bytes())
        line = f"{digest}  {ARCHIVE}\n"
        selected = {"ok": line, "absent": "", "duplicate": line * 2,
                    "wrong": f"{'0' * 64}  {ARCHIVE}\n"}[sums]
        (base / "SHA256SUMS").write_text(f"{'1' * 64}  extra.tar.gz\n" + selected)
        pins = {"VERSION": "0.0.1", "PLATFORM": "linux-x64", "SOURCE_COMMIT": SOURCE,
                "ARCHIVE_SHA256": digest, "COMPILER_SHA256": sha(CONTENTS["libexec/emlf"]),
                "MANAGER_SHA256": sha(CONTENTS["libexec/mlfpkg"])}
        if tool_pins_only:
            del pins["SOURCE_COMMIT"], pins["ARCHIVE_SHA256"]
        if invalid_pin is not None:
            name, value = invalid_pin
            if value is None:
                del pins[name]
            else:
                pins[name] = value
        if transport is not None:
            pins["TRANSPORT"] = transport
        config = base / "pins.env"
        config.write_text("".join(f"MLF_SEED_{key}={value}\n" for key, value in pins.items()))
        env = {"GITHUB_ENV": str(exports), "PATH": f"{self.root}:{os.environ['PATH']}",
               "FIXTURES": str(base), "ARCHIVE": ARCHIVE,
               "DOWNLOAD": "unavailable" if unavailable else "ok"}
        proc = subprocess.run(["bash", str(FETCH), str(output), str(config)], env=env,
                              cwd=base, capture_output=True, text=True, timeout=10)
        calls = base / "calls"
        if expected == "reject-transport":
            self.assertEqual(proc.returncode, 2)
            self.assertIn(f"Unsupported seed transport: {transport}", proc.stderr)
            self.assertFalse(calls.exists())
        elif expected == "reject-pin":
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("MLF_SEED_" + invalid_pin[0], proc.stderr)
            self.assertFalse(calls.exists())
        else:
            self.assertEqual([json.loads(line) for line in calls.read_text().splitlines()],
                             [["release", "download", "v0.0.1", "--repo", "mlf-lang/mlf",
                               "--pattern", ARCHIVE, "--pattern", "SHA256SUMS",
                               "--dir", str(output)]])
        if expected == "accept":
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.splitlines()[-1], str(package))
            self.assertEqual(exports.read_text(), prior + f"MLF_COMPILER={package}/libexec/emlf\n"
                             + f"MLF_PACKAGE_MANAGER={package}/libexec/mlfpkg\n")
            for name, data in CONTENTS.items():
                self.assertEqual((package / name).read_bytes(), data)
        else:
            self.assertNotEqual(proc.returncode, 0)
            self.assertEqual(exports.read_text(), prior)
            self.assertNotIn(str(package), proc.stdout.splitlines())
            if expected == "reject-member":
                self.assertTrue(package.is_dir(), "must reach the independent inner checks")
            else:
                self.assertFalse(package.exists(), "must reject before extraction")
        if unavailable:
            self.assertEqual(proc.returncode, 23)

    def test_release_selection_ignores_supplementary_checksums(self):
        for transport in (None, "release"):
            with self.subTest(transport=transport):
                self.check_fetch(transport=transport)

    def test_tool_pins_alone_still_require_the_release_checksum(self):
        self.check_fetch(tool_pins_only=True)
        self.check_fetch(tool_pins_only=True, sums="wrong", expected="reject-sums")

    def test_unavailable_release_does_not_fall_back(self):
        for transport in (None, "release"):
            with self.subTest(transport=transport):
                self.check_fetch(transport=transport, unavailable=True, expected="reject-release")

    def test_retired_and_unknown_transports_do_not_download(self):
        for transport in ("github-actions-artifact", "unknown"):
            with self.subTest(transport=transport):
                self.check_fetch(transport=transport, expected="reject-transport")

    def test_both_executable_pins_required(self):
        for key in ("COMPILER_SHA256", "MANAGER_SHA256"):
            for value in ("", None):
                with self.subTest(pin=key, value=value):
                    self.check_fetch(invalid_pin=(key, value), expected="reject-pin")

    def test_unique_matching_archive_checksum_required(self):
        for sums in ("absent", "duplicate", "wrong"):
            with self.subTest(sums=sums):
                self.check_fetch(sums=sums, expected="reject-sums")

    def test_inner_pins_survive_archive_repacking(self):
        for name in CONTENTS:
            for mutation in ("missing", "changed"):
                with self.subTest(member=name, mutation=mutation):
                    members = CONTENTS.copy()
                    if mutation == "missing":
                        del members[name]
                    else:
                        members[name] += b"changed"
                    self.check_fetch(contents=members, expected="reject-member")


if __name__ == "__main__":
    unittest.main()
