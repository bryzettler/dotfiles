"""Run the address-review collect script against a fake `gh` and a throwaway repo.

The fake `gh` answers from a JSON fixture, so no call leaves the machine. The
expected open and skipped threads come from "Delta" in skills/address-review/briefs.md.
"""
import json
import os
import subprocess
import sys
import tempfile
import unittest

COLLECT = os.path.join(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "skills", "address-review", "tools", "collect.py"
)
FAKE_GH = """#!/usr/bin/env python3
import json, os, sys
data = json.load(open(os.environ["FAKE_GH_FIXTURE"]))
args = sys.argv[1:]
if args[:2] == ["pr", "view"]:
    print(json.dumps(data["pr"]))
elif args[:2] == ["api", "graphql"]:
    query = next(a for a in args if a.startswith("query="))
    field = next(f for f in ("reviewThreads", "reviews", "comments") if "pullRequest(number:$n){" + f in query)
    page = {"nodes": data[field], "pageInfo": {"hasNextPage": False, "endCursor": None}}
    print(json.dumps({"data": {"repository": {"pullRequest": {field: page}}}}))
else:
    sys.exit("fake gh: unexpected call " + " ".join(args))
"""
AUTHOR = {"login": "author", "__typename": "User"}
HUMAN = {"login": "rev", "__typename": "User"}
BOT = {"login": "rabbit", "__typename": "Bot"}


def comment(k, author, body, review=None):
    return {
        "databaseId": k, "author": author, "body": body, "createdAt": "2026-01-01T00:00:00Z",
        "pullRequestReview": {"databaseId": review} if review else None,
    }


def thread(node, path, comments, resolved=False, outdated=False, line=7):
    return {
        "id": node, "isResolved": resolved, "isOutdated": outdated, "path": path,
        "line": line, "originalLine": 3, "comments": {"nodes": comments},
    }


THREADS = [
    # open: the newest comment is the reviewer's
    thread("T_open", "src/a.ts", [
        comment(11, HUMAN, "Guard the empty list.\n```suggestion\nif (!xs.length) return;\n```"),
        comment(12, AUTHOR, "Will do.\nMore detail later."),
        comment(13, HUMAN, "Thanks."),
    ]),
    # resolved, and no earlier run answered it
    thread("T_resolved", "src/b.ts", [comment(21, HUMAN, "Rename this.")], resolved=True),
    # an earlier run answered it, and nobody spoke after
    thread("T_answered", "src/c.ts", [
        comment(31, HUMAN, "Why not reuse the helper?"),
        comment(32, AUTHOR, "<!-- address-review -->\nFixed in abc123."),
    ], resolved=True),
    # an earlier run answered and resolved it, and the reviewer came back
    thread("T_reopened", "src/d.ts", [
        comment(41, BOT, "This leaks the handle."),
        comment(42, AUTHOR, "<!-- address-review -->\nFixed in abc123."),
        comment(43, BOT, "Still leaks on the error path."),
    ], resolved=True, outdated=True, line=None),
    # the author spoke last
    thread("T_author_last", "src/e.ts", [comment(51, HUMAN, "Typo."), comment(52, AUTHOR, "Fixed.")]),
    # the review skill posting as the author is a finding
    thread("T_self_review", "src/f.ts", [comment(61, AUTHOR, "<!-- review -->\nOff by one at the boundary.", review=900)]),
]
REVIEWS = [
    {"databaseId": 900, "author": AUTHOR, "state": "COMMENTED", "body": "", "submittedAt": "", "commit": {"oid": "c0ffee"}},
    {"databaseId": 901, "author": BOT, "state": "CHANGES_REQUESTED", "body": "1. Add a test.\n2. Drop the flag.", "submittedAt": "", "commit": {"oid": "beef"}},
    {"databaseId": 902, "author": HUMAN, "state": "APPROVED", "body": "", "submittedAt": "", "commit": {"oid": "beef"}},
]
COMMENTS = [
    comment(71, AUTHOR, "<!-- address-review -->\n<!-- items: 901#1 -->\nAnswered one item."),
    comment(72, None, "What about the docs?"),
]


def git(repo, *args):
    done = subprocess.run(
        ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false", *args],
        cwd=repo, check=True, capture_output=True, text=True,
    )
    return done.stdout.strip()


class Collect(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        root = self.tmp.name
        self.origin, self.repo, self.scratch = (os.path.join(root, d) for d in ("origin.git", "repo", "scratch"))
        git(root, "init", "-q", "--bare", "-b", "main", self.origin)
        git(root, "clone", "-q", self.origin, self.repo)
        with open(os.path.join(self.repo, "a.txt"), "w") as f:
            f.write("one\n")
        git(self.repo, "add", "a.txt")
        git(self.repo, "commit", "-q", "-m", "chore: base")
        git(self.repo, "checkout", "-q", "-b", "feat/x")
        git(self.repo, "push", "-q", "origin", "HEAD:refs/heads/feat/x")
        self.head = git(self.repo, "rev-parse", "HEAD")
        bin_dir = os.path.join(root, "bin")
        os.makedirs(bin_dir)
        with open(os.path.join(bin_dir, "gh"), "w") as f:
            f.write(FAKE_GH)
        os.chmod(os.path.join(bin_dir, "gh"), 0o755)
        self.fixture = os.path.join(root, "fixture.json")
        # HOME is the throwaway root, so the script reads no real review state and no real git config
        identity = {f"GIT_{role}_{field}": value for role in ("AUTHOR", "COMMITTER") for field, value in (("NAME", "t"), ("EMAIL", "t@example.com"))}
        self.env = dict(os.environ, PATH=bin_dir + os.pathsep + os.environ["PATH"], FAKE_GH_FIXTURE=self.fixture, HOME=root, **identity)
        self.returns = os.path.join(root, ".claude", "review-state", "acme__widgets__5.returns")

    def keep(self, sha, *names):
        os.makedirs(os.path.join(self.returns, sha))
        for name in names:
            with open(os.path.join(self.returns, sha, name), "w") as f:
                f.write("kept\n")

    def collect(self, head=None, threads=THREADS):
        pr = {
            "number": 5, "url": "https://github.com/acme/widgets/pull/5", "author": {"login": "author"},
            "headRefName": "feat/x", "headRefOid": head or self.head, "baseRefName": "main", "body": "The PR body.",
        }
        with open(self.fixture, "w") as f:
            json.dump({"pr": pr, "reviewThreads": threads, "reviews": REVIEWS, "comments": COMMENTS}, f)
        done = subprocess.run(
            [sys.executable, "-I", COLLECT, self.scratch, "5"], cwd=self.repo, env=self.env, capture_output=True, text=True
        )
        return done

    def read(self, name):
        with open(os.path.join(self.scratch, name)) as f:
            return f.read()

    def test_open_threads_become_findings_and_the_rest_are_counted(self):
        self.assertEqual(self.collect().returncode, 0)
        findings, manifest = self.read("findings.md"), self.read("collect.md")
        self.assertEqual(
            [line for line in findings.splitlines() if line.startswith("Source:")],
            ["Source: thread 11 T_open", "Source: thread 41 T_reopened", "Source: thread 61 T_self_review"],
        )
        self.assertIn("threads skipped: 1 resolved, 1 answered, 1 author spoke last", manifest)
        self.assertIn("findings.md (3 thread findings)", manifest)

    def test_a_finding_entry_carries_the_fields_the_brief_names(self):
        self.collect()
        first, second = self.read("findings.md").split("## F2")[0], self.read("findings.md").split("## F2")[1].split("## F3")[0]
        self.assertIn("Reviewer: rev (human)", first)
        self.assertIn("Anchor: src/a.ts:7 (outdated: no)", first)
        self.assertIn("Suggestion: ```suggestion\nif (!xs.length) return;\n```", first)
        self.assertIn("Thread: author: Will do.\nrev: Thanks.", first)
        # a bot, an outdated thread with no current line, and a reply that starts with a marker
        self.assertIn("Reviewer: rabbit (bot)", second)
        self.assertIn("Anchor: src/d.ts:3 (outdated: yes)", second)
        self.assertIn("Suggestion: none", second)
        self.assertIn("Thread: author: Fixed in abc123.\nrabbit: Still leaks on the error path.", second)

    def test_bodies_review_rounds_and_answered_keys(self):
        self.collect()
        bodies, manifest = self.read("bodies.md"), self.read("collect.md")
        self.assertIn("## review 901 CHANGES_REQUESTED\n\nReviewer: rabbit (bot)\n\n1. Add a test.", bodies)
        self.assertIn("## comment 72\n\nReviewer: ghost (human)\n\nWhat about the docs?", bodies)
        # an empty body and the earlier run's summary are not sources
        self.assertNotIn("review 902", bodies)
        self.assertNotIn("Answered one item", bodies)
        self.assertIn("bodies.md (2 sources to split into items)", manifest)
        self.assertIn("review rounds: c0ffee (review 900)", manifest)
        self.assertIn("answered item keys: 901#1", manifest)
        self.assertEqual(self.read("pr-body-original.md"), "The PR body.\n")

    def test_a_full_round_that_posted_nothing_is_listed_from_its_kept_returns(self):
        # a `review` round on an own PR posts no marker: its returns folder is the only mark it leaves
        self.keep("a" * 40, "return-spec.md", "return-defects.md", "revert-check.txt")
        self.keep("d" * 40, "return-standards.md", "return-value.md")
        # a fix round's Delta review keeps Defects and Value alone: it saw only the fix diff
        self.keep("b" * 40, "return-defects.md", "return-value.md", "revert-check.txt")
        # the posted round also kept its returns, under a short sha: one entry, not two
        self.keep("c0ff", "return-spec.md")
        self.collect()
        rounds = [line for line in self.read("collect.md").splitlines() if line.startswith("review rounds:")]
        kept = " (kept returns, nothing posted)"
        self.assertEqual(rounds, ["review rounds: c0ffee (review 900); " + "a" * 40 + kept + "; " + "d" * 40 + kept])

    def test_no_full_round_is_none(self):
        with_no_marker = [t for t in THREADS if t["id"] != "T_self_review"]
        self.keep("b" * 40, "return-defects.md", "return-value.md", "revert-check.txt")
        self.collect(threads=with_no_marker)
        self.assertIn("\nreview rounds: none\n", self.read("collect.md"))

    def test_tracked_changes_are_parked_on_a_wip_branch(self):
        git(self.repo, "checkout", "-q", "main")
        with open(os.path.join(self.repo, "a.txt"), "w") as f:
            f.write("edited\n")
        self.assertEqual(self.collect().returncode, 0)
        manifest = self.read("collect.md")
        self.assertIn("started on: main", manifest)
        self.assertIn("parked changes: wip/address-review-5-", manifest)
        self.assertEqual(git(self.repo, "rev-parse", "--abbrev-ref", "HEAD"), "feat/x")
        self.assertEqual(git(self.repo, "status", "--porcelain"), "")
        self.assertEqual(git(self.repo, "log", "--format=%s", "main").splitlines(), ["chore: base"])

    def test_a_pr_head_that_is_not_in_the_checkout_fails(self):
        done = self.collect(head="1" * 40)
        self.assertEqual(done.returncode, 1)
        self.assertIn("FAIL the PR head", done.stderr)


if __name__ == "__main__":
    unittest.main()
