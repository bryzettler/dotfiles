"""Run the review coverage audit the way triage does and check each verdict.

Each case is one coverage line. All lines go into one return file, the audit runs
once on it, and each line's verdict is read from the output: REJECT, WARN, or no
line at all. The expected verdicts come from "Coverage line format" in
skills/review/return-rule.md and the false rejects recorded in skills/review/RATIONALE.md.
"""
import os
import re
import subprocess
import sys
import tempfile
import unittest

AUDIT = os.path.join(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "skills", "review", "tools", "audit-coverage.py"
)
LENSES = "lenses: Reorder → one check only"

# (coverage line, verdict, text the verdict line must hold)
CASES = [
    # a cleared line that earned its clearance
    (f"- src/a.ts:10 parseArgs — checked, nothing; sig: unchanged; {LENSES}", "PASS", ""),
    (f"- src/a.ts:11 newHelper — checked, nothing; sig: new; {LENSES}", "PASS", ""),
    # the lenses field is the check, in a list item or in prose
    ("- src/a.ts:12 parseArgs — checked, nothing; sig: unchanged", "REJECT", "no lenses: field"),
    ("Follow-up on the retry path: checked, nothing.", "REJECT", "no lenses: field"),
    # a reason that cites something other than the code
    (f"- src/a.ts:13 parseArgs — checked, nothing, rename only; sig: unchanged; {LENSES}", "REJECT", "forbidden reason"),
    (f"- src/a.ts:14 parseArgs — checked, nothing, same as develop; sig: unchanged; {LENSES}", "REJECT", "forbidden reason"),
    (f"- src/a.ts:15 parseArgs — checked, nothing, the changeset documents it; sig: unchanged; {LENSES}", "REJECT", "forbidden reason"),
    # a changeset item is not a changeset reason, and sig: may name the changeset tier
    (f"- .changeset/brave-cats.md:1 release note — checked, nothing; {LENSES}", "PASS", ""),
    (f"- src/a.ts:16 open — checked, nothing; sig: (a: string) → (a: string, b?: number), minor changeset; {LENSES}", "PASS", ""),
    # a changed signature names its tier
    (f"- src/a.ts:17 open — checked, nothing; sig: (a: string) → (a: number); {LENSES}", "REJECT", "no breaking-tier changeset"),
    (f"- src/a.ts:18 close — checked, nothing; sig: removed; {LENSES}", "REJECT", "no breaking-tier changeset"),
    (f"- src/a.ts:19 close — checked, nothing; sig: removed, major changeset; {LENSES}", "PASS", ""),
    # free text in sig: hides a change on code, and is only a format fault elsewhere
    (f"- src/a.ts:20 open — checked, nothing; sig: about the same shape; {LENSES}", "REJECT", "sig not in"),
    (f"- .github/workflows/ci.yml:3 build job — checked, nothing; sig: no exports here; {LENSES}", "WARN", "sig not in"),
    (f"- src/a.ts:21 localHelper — checked, nothing; sig: not exported; {LENSES}", "WARN", "sig not in"),
    # an amount item shows its arms and one worked example per arm
    (f"- src/fees.ts:12 computeFee — checked, nothing; sig: unchanged; {LENSES}", "REJECT", "amount item without"),
    (f"- src/fees.ts:13 computeFee — checked, nothing; sig: unchanged; arms: 2; examples: 10 units at 0 bps gives 0; 10 units at 100 bps gives 1; {LENSES}", "PASS", ""),
    (f"- src/fees.ts:14 computeFee — checked, nothing; sig: unchanged; arms: 2; examples: (1) below the cap 5 gives 5 (2) above the cap 9 gives 7; {LENSES}", "PASS", ""),
    (f"- src/fees.ts:15 computeFee — checked, nothing; sig: unchanged; arms: 3; examples: 5 gives 5; 9 gives 7; {LENSES}", "REJECT", "examples 2 < arms 3"),
    # a test file holds no amount expression of the product and no signature
    (f"- tests/fund.test.ts:20 fundWallet helper — checked, nothing; {LENSES}", "PASS", ""),
    (f"- packages/sdk/src/__tests__/rent.ts:8 rent fixture — checked, nothing; {LENSES}", "PASS", ""),
    # a probe names what it admits; several admitted types is a hit
    (f"- src/a.ts:22 load — checked, nothing; sig: unchanged; probe: cfg.url is always set; {LENSES}", "WARN", "probe names no admitted types"),
    (f"- src/a.ts:23 load — checked, nothing; sig: unchanged; probe: cfg.url admits a string, undefined; {LENSES}", "REJECT", "probe admits several types"),
    (f"- src/a.ts:24 load — checked, nothing; sig: unchanged; probe: cfg.url admits only a string, the schema requires it; {LENSES}", "PASS", ""),
    (f"- src/a.ts:25 load — checked, nothing; sig: unchanged; arms: 2; examples: 3 gives 3; undefined gives 0; probe: cfg.n admits a number, undefined; {LENSES}", "PASS", ""),
    # an early read or fallback that runs before the gate is a hit, on a cleared line or a hit line
    (f"- src/a.ts:26 send — checked, nothing; sig: unchanged; order: env override > signer check > send; {LENSES}", "REJECT", "runs before"),
    (f"- src/a.ts:27 send — checked, nothing; sig: unchanged; order: signer check > env override > send; {LENSES}", "PASS", ""),
    ("- src/a.ts:28 send — H2; sig: new; order: rpc fetch > owner check; lenses: Reorder → see H2", "REJECT", "runs before"),
    # parity: a differing cell, or a sibling with no guard
    (f"- src/a.ts:29 burn — checked, nothing; sig: unchanged; parity: checks owner | checks owner | same; {LENSES}", "PASS", ""),
    (f"- src/a.ts:30 burn — checked, nothing; sig: unchanged; parity: differs: mint skips the owner check; {LENSES}", "REJECT", "parity"),
    (f"- src/a.ts:31 burn — checked, nothing; sig: unchanged; parity: checks owner | none | checks owner; {LENSES}", "REJECT", "parity cell none"),
]
# prose that names a field is not a coverage line
NOT_COVERAGE = ["Every item carries lenses: and the field its class requires.", "## Coverage", ""]


def run_audit(lines):
    with tempfile.TemporaryDirectory() as tmp:
        path = os.path.join(tmp, "return-defects.md")
        with open(path, "w", encoding="utf8") as f:
            f.write("\n".join(lines) + "\n")
        out = subprocess.run([sys.executable, "-I", AUDIT, path], capture_output=True, text=True, check=True).stdout
    verdicts = {}
    for row in out.splitlines()[:-1]:
        m = re.match(r"(REJECT|WARN) \S+:(\d+) (.*?) \| ", row)
        verdicts[int(m.group(2))] = (m.group(1), m.group(3))
    return verdicts, out.splitlines()[-1]


class AuditCoverage(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.verdicts, cls.summary = run_audit([line for line, _, _ in CASES] + NOT_COVERAGE)

    def test_each_line_gets_its_verdict(self):
        for n, (line, verdict, text) in enumerate(CASES, 1):
            with self.subTest(line=line):
                got, reasons = self.verdicts.get(n, ("PASS", ""))
                self.assertEqual(got, verdict, reasons)
                self.assertIn(text, reasons)

    def test_summary_counts_only_coverage_lines(self):
        rejected = sum(1 for _, verdict, _ in CASES if verdict == "REJECT")
        warned = sum(1 for _, verdict, _ in CASES if verdict == "WARN")
        self.assertEqual(
            self.summary, f"AUDIT {len(CASES)} coverage lines, {rejected} rejected, {warned} format warnings"
        )

    def test_unreadable_return_is_reported(self):
        out = subprocess.run(
            [sys.executable, "-I", AUDIT, "/nonexistent/return-value.md"], capture_output=True, text=True, check=True
        ).stdout
        self.assertIn("UNREADABLE /nonexistent/return-value.md", out)


if __name__ == "__main__":
    unittest.main()
