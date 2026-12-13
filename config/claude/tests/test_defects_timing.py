"""Run skills/review/tools/defects-timing.py over made-up subagent transcripts and read its table."""
import json
import os
import subprocess
import sys
import tempfile
import unittest

TOOL = os.path.join(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "skills", "review", "tools", "defects-timing.py"
)


def turn(kind, second, **message):
    return {"type": kind, "timestamp": f"2026-11-10T00:00:{second:02d}Z", "message": message}


COMPLETE = [
    turn("user", 0, content="go"),
    turn("assistant", 5, id="a1", model="model-one", content=[{"type": "tool_use"}]),
    turn("user", 6, content="result"),
    turn("assistant", 9, id="a2", model="model-one", content=[]),
]
# the harness ends a run with a message of its own when a spend or rate limit stops it
CUT_SHORT = COMPLETE[:3] + [turn("assistant", 7, id="a3", model="<synthetic>", content=[])]


class Table(unittest.TestCase):
    def table(self, **runs):
        with tempfile.TemporaryDirectory() as home:
            folder = os.path.join(home, ".claude", "projects", "proj", "session", "subagents")
            os.makedirs(folder)
            for name, lines in runs.items():
                with open(os.path.join(folder, f"{name}.meta.json"), "w") as f:
                    json.dump({"agentType": "tracer", "description": "Defects lens"}, f)
                with open(os.path.join(folder, f"{name}.jsonl"), "w") as f:
                    f.write("".join(json.dumps(line) + "\n" for line in lines))
            done = subprocess.run(
                [sys.executable, "-I", TOOL], env={**os.environ, "HOME": home}, capture_output=True, text=True, check=True
            )
            return done.stdout

    def test_a_run_is_counted_under_its_model(self):
        rows = self.table(one=COMPLETE).splitlines()
        self.assertEqual(rows[1].split(), ["model-one", "1", "1", "4.0", "5.0", "0.1"])

    def test_a_run_the_harness_cut_short_is_left_out_and_reported(self):
        out = self.table(one=COMPLETE, two=CUT_SHORT)
        self.assertNotIn("<synthetic>", out)
        self.assertEqual(out.splitlines()[1].split()[:2], ["model-one", "1"])
        self.assertIn("1 run cut short", out)


if __name__ == "__main__":
    unittest.main()
