"""Check the native wire probe's acceptance and rejection output."""

import hashlib
from types import SimpleNamespace
import unittest

from run import check_codec_output
from artifact_binary_reference import explicit_document


class CodecOutputTests(unittest.TestCase):
    def setUp(self):
        self.case = SimpleNamespace(name="wire-case", data=b"wire bytes")

    def test_accepts_one_rejection_with_reason(self):
        check_codec_output(self.case, b"E invalid magic\n")

    def test_rejects_missing_or_malformed_rejection(self):
        for output in (
            b"", b"garbage\n", b"OK\n", b"E invalid magic", b"E\n", b"E \n", b"E \t\n",
            b"E invalid magic\r\n", b"E invalid magic\ngarbage\n", b"E invalid magic\n\n",
        ):
            with self.subTest(output=output), self.assertRaisesRegex(ValueError, "one rejection line"):
                check_codec_output(self.case, output)

    def test_acceptance_requires_exact_graph_and_sha(self):
        # One UTF-8 text node referenced twice by one root tests physical and
        # expanded accounting separately, including the encoded byte length.
        data = explicit_document(["λ"], [(2, 0), (3, (42, (0, 0)))], [1])
        case = SimpleNamespace(name="shared-text", data=data)
        digest = hashlib.sha256(data).hexdigest().encode() + b"\n"
        graph = f"2\n1\n1\n1\n2\nλ\n2\n3\n42\n2\n0\n0\n{len(data)}\n2\n2\n1\n2\n2\n2\n3\n4\n7\n".encode()
        check_codec_output(case, b"OK\n" + graph + digest)
        with self.assertRaisesRegex(ValueError, "acceptance differs"):
            check_codec_output(case, b"E invalid magic\n" + digest)
        with self.assertRaisesRegex(ValueError, "roundtrip exactly"):
            check_codec_output(case, b"OK\n" + graph + b"0" * 64 + b"\n")
        fields = graph.splitlines(keepends=True)
        for i in range(len(fields)):
            with self.subTest(field=i), self.assertRaisesRegex(ValueError, "graph differs"):
                changed = b"".join(fields[:i] + [b"99999\n"] + fields[i + 1:])
                check_codec_output(case, b"OK\n" + changed + digest)
        for changed in (b"", b"garbage\n", graph + b"extra\n"):
            with self.subTest(changed=changed), self.assertRaisesRegex(ValueError, "graph differs"):
                check_codec_output(case, b"OK\n" + changed + digest)


if __name__ == "__main__":
    unittest.main()
