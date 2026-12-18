"""Run the Bash guardrail hook the way Claude Code does and check each verdict.

Each case feeds one Bash command to hooks/block-destructive-git.sh on stdin, from
inside a throwaway repo, and reads the exit status: 2 blocks, 0 allows.
"""
import json
import os
import subprocess
import tempfile
import unittest

HOOK = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "hooks", "block-destructive-git.sh")

BLOCK = [
    # push to a protected branch, however git is spelled
    "git push origin main",
    "git push origin develop",
    "/usr/bin/git push origin main",
    "(git push origin main)",
    "git -c core.x=y push origin main",
    "rtk git push origin main",
    "git push -o ci.skip origin main",
    "git push origin main 2>&1 | tail -5",
    "git push origin HEAD:refs/heads/main",
    "git push origin feat/x:main",
    # every push in a compound command is judged
    "git push origin main && git push origin feat/x",
    "git push origin feat/x && git push origin main",
    # the branch is read where the push runs
    "git -C ../on-main push",
    "git -C ../on-main push origin HEAD",
    "cd ../on-main && git push",
    # the remote's default branch is protected under any name
    "git -C ../on-trunk push origin trunk",
    # force, delete, and all-branch pushes
    "git push --force-with-lease origin feat/x",
    "git push --force origin feat/x",
    "git push -fu origin feat/x",
    "git push origin +feat/x",
    "git push origin :feat/x",
    "git push origin --delete feat/x",
    "git push --all origin",
    "git push --mirror origin",
    # discard working tree changes
    "git reset --hard HEAD~1",
    "git clean -fd",
    "git clean -df",
    "git clean -xf",
    "git checkout .",
    "git checkout -- src/a.ts",
    "git checkout HEAD -- .",
    "git checkout src/a.ts",
    "git checkout HEAD~1 src/a.ts",
    "git checkout -f other",
    "git restore src/a.ts",
    "git restore .",
    "git restore --staged --worktree src/a.ts",
    "git switch --discard-changes main",
    "git switch -f main",
    # move or delete a branch, a stash, or history
    "git checkout -B main origin/feat",
    "git switch -C main origin/feat",
    "git branch -D feat/y",
    "git branch -f main HEAD~3",
    "git branch --merged | xargs git branch -D",
    "git update-ref -d refs/heads/feat",
    "git worktree remove --force ../wt",
    "git stash drop",
    "git stash clear",
    "git reflog expire --expire=now --all",
    "git gc --prune=now",
    # a command inside another command still runs
    'bash -c "git reset --hard"',
    'x="$(git stash drop)"',
    "git status\ngit reset --hard",
    "git status # check first\ngit reset --hard",
    "bash <<'EOF'\ngit reset --hard\nEOF",
    # a command the guard cannot parse is read without its quotes
    'echo "unterminated && git reset --hard',
    # gh
    "gh repo delete o/r --yes",
    "gh api -X DELETE repos/o/r/git/refs/heads/feat",
    "gh api --method DELETE repos/o/r/git/refs/heads/feat",
    "gh pr merge 12 --squash --delete-branch",
    "gh -R o/r pr merge 12",
    "gh api -X PUT repos/o/r/pulls/12/merge",
    "gh api repos/o/r/pulls/12/merge --method=PUT -f merge_method=squash",
    "gh api repos/o/r/pulls/12/merge -f merge_method=squash",
    "gh api graphql -f query='mutation { mergePullRequest(input: {pullRequestId: \"x\"}) { clientMutationId } }'",
    # a .env file read, however the reader is spelled
    "cat .env",
    "/bin/cat .env",
    "RTK_DISABLED=1 cat .env.local",
    "command head -3 apps/web/.env",
    "/usr/bin/grep -n KEY apps/web/.env",
    "grep -e KEY .env",
    "/usr/bin/sed -n 1,5p .env.production",
    "git diff .env",
    "sort < .env",
    'bash -c "/bin/cat .env"',
    # rm with recursive and force, however it is spelled
    "rm -rf build",
    "/bin/rm -rf build",
    "rm -fr build",
    "rm -vrf build",
    "rm -R -f build",
    "rm -r --force build",
    "rm --recursive --force build",
    "sudo rm -rf build",
    "find . -name dist | xargs rm -rf",
    "cd build && command rm -rf .",
]

ALLOW = [
    "git push",
    "git push origin feat/x",
    "git push -u origin feat/x",
    "git push origin HEAD",
    "git push origin HEAD:feat/x",
    "git push https://github.com/o/r.git HEAD:feat/x",
    "git -C ../on-main status",
    "git push origin feat/x # main comes later",
    "git push origin feat/x 2>&1 | tail -5",
    # text in a quoted argument is not a command
    'git commit -m "docs: explain why we never run reset --hard"',
    'git commit -m "never run git push origin main by hand"',
    'echo "git clean -f is blocked"',
    'rg "git reset --hard" docs/',
    "grep -rn 'git push origin main' .",
    # nor is the body of a here-document that feeds no shell
    "git commit -F - <<'EOF'\nfix: undo\n\ngit reset --hard was wrong here\nEOF",
    "gh pr create --body \"$(cat <<'EOF'\nDon't run this by hand:\ngit push origin main\nEOF\n)\"",
    "git restore --staged src/a.ts",
    "git clean -n",
    "git clean -nfd",
    "git checkout feat/y",
    "git checkout docs",
    "git checkout -b new origin/main",
    "git checkout main --",
    "git switch main",
    "git switch -c new",
    "git branch -d merged",
    "git branch -m old new",
    "git stash",
    "git stash pop",
    "git worktree remove ../wt",
    "git rebase --onto main feat~3 feat",
    "git reset --soft HEAD~1",
    "git reset HEAD src/a.ts",
    "git gc",
    "gh pr view 12",
    "gh api repos/o/r/pulls/12/comments",
    "gh api repos/o/r/pulls/12/merge",
    "gh api graphql -f query='query { repository(owner: \"o\", name: \"r\") { pullRequest(number: 12) { merged } } }'",
    "gh pr create --title x --body y",
    "ls -la",
    # a .env name that no reader opens
    "cp .env.example .env",
    "touch .env",
    "ls -la .env",
    "git add .env.example",
    "find . -name '.env*'",
    'echo "cat .env is blocked"',
    # the first word after grep, sed, or awk is the pattern, not a file
    "ls -la | grep .env",
    "grep -rn .env src/",
    "cat src/env.ts",
    "cat docs/dotenv.md",
    # rm without both flags, and another tool's rm subcommand
    "rm -r build",
    "rm -f src/a.ts",
    "rm src/a.ts",
    "git rm -rf --cached vendor",
    "docker rm -f web",
    'git commit -m "chore: stop using rm -rf in scripts"',
]


def git(cwd, *args):
    subprocess.run(
        ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false", *args],
        cwd=cwd, check=True, capture_output=True,
    )


def make_repo(root, name, branch):
    path = os.path.join(root, name)
    os.makedirs(os.path.join(path, "src"))
    os.makedirs(os.path.join(path, "docs"))
    for rel in ("src/a.ts", "docs/readme.md"):
        with open(os.path.join(path, rel), "w") as f:
            f.write("x\n")
    git(path, "init", "-q", "-b", branch)
    git(path, "add", ".")
    git(path, "commit", "-q", "-m", "init")
    return path


class Verdicts(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        cls.cwd = make_repo(cls.tmp.name, "on-feat", "feat/x")
        # a branch that shares its name with a folder
        git(cls.cwd, "branch", "docs")
        make_repo(cls.tmp.name, "on-main", "main")
        trunk = make_repo(cls.tmp.name, "on-trunk", "work")
        git(trunk, "update-ref", "refs/remotes/origin/trunk", "HEAD")
        git(trunk, "symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/trunk")

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def verdict(self, command):
        done = subprocess.run(
            ["bash", HOOK],
            input=json.dumps({"tool_name": "Bash", "tool_input": {"command": command}, "cwd": self.cwd}),
            cwd=self.cwd, capture_output=True, text=True,
        )
        self.assertIn(done.returncode, (0, 2), f"hook failed on {command!r}: {done.stderr}")
        return "block" if done.returncode == 2 else "allow"

    def test_blocks(self):
        for command in BLOCK:
            with self.subTest(command=command):
                self.assertEqual(self.verdict(command), "block")

    def test_allows(self):
        for command in ALLOW:
            with self.subTest(command=command):
                self.assertEqual(self.verdict(command), "allow")

    def test_block_names_the_reason_on_stderr(self):
        done = subprocess.run(
            ["bash", HOOK], input=json.dumps({"tool_input": {"command": "git push origin main"}, "cwd": self.cwd}),
            cwd=self.cwd, capture_output=True, text=True,
        )
        self.assertIn("protected branch 'main'", done.stderr)

    def test_a_failed_parse_blocks_only_a_command_the_guard_covers(self):
        # an unreadable cwd value makes the path join fail inside the guard
        for command, verdict in (("cd x && git push", 2), ("cd x && cat .env", 2), ("cd x && rm -rf y", 2), ("cd x && ls", 0)):
            done = subprocess.run(
                ["bash", HOOK], input=json.dumps({"tool_input": {"command": command}, "cwd": 7}),
                cwd=self.cwd, capture_output=True, text=True,
            )
            self.assertEqual(done.returncode, verdict, command)


if __name__ == "__main__":
    unittest.main()
