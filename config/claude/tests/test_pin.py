"""Run the review pin script in branch mode on a throwaway repo and check pin.md.

The expected domains come from the Domain table in skills/review/scout.md.
"""
import os
import subprocess
import sys
import tempfile
import unittest

PIN = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "skills", "review", "tools", "pin.py")

BASE = {
    "programs/vault/Cargo.toml": '[package]\nname = "vault"\n[dependencies]\nanchor-lang = "0.31"\n',
    "crates/cli/Cargo.toml": '[package]\nname = "cli"\n[dependencies]\nclap = "4"\n',
    ".github/workflows/ci.yml": "on: push\njobs:\n  build:\n    steps:\n      - run: bash scripts/deploy.sh\n",
}
# changed file -> (content, domains)
CHANGED = {
    # Rust in a program crate is solana; a client import there adds the client domain
    "programs/vault/src/lib.rs": ("pub fn deposit() {}\n", "solana"),
    "programs/vault/src/cpi.rs": ("use solana_client::rpc_client::RpcClient;\n", "solana, solana-client"),
    # Rust outside a program crate
    "crates/cli/src/main.rs": ("use anchor_client::Client;\nfn main() {}\n", "solana-client"),
    "crates/cli/src/util.rs": ("pub fn pad(s: &str) -> String { s.to_string() }\n", "web"),
    # client code that talks to a chain is web plus the chain's client domain
    "app/src/tx.ts": ('import { Transaction } from "@solana/web3.js";\nexport const t = Transaction;\n', "solana-client, web"),
    "app/src/pay.ts": ('import { createWalletClient } from "viem";\nexport const c = createWalletClient;\n', "evm, web"),
    "target/idl/vault.json": ('{"address": "x"}\n', "solana-client, web"),
    "contracts/Token.sol": ("contract Token {}\n", "evm"),
    # no chain or CI signal
    "app/src/page.tsx": ("export const Page = () => null;\n", "web"),
    "docs/notes.md": ("We call @solana/web3.js from the app.\n", "web"),
    # ci is additive: a workflow file, and a script a workflow step runs
    ".github/workflows/ci.yml": (BASE[".github/workflows/ci.yml"] + "      - run: echo done\n", "web, ci"),
    "scripts/deploy.sh": ("echo deploy\n", "web, ci"),
    # database is additive: a .sql file, and code that imports a query builder
    "db/migrations/0001_init.sql": ("create table users (id int primary key);\n", "web, database"),
    "app/src/db.ts": ('import { drizzle } from "drizzle-orm";\nexport const db = drizzle;\n', "web, database"),
}
DOMAINS = ["solana", "solana-client", "evm", "web", "ci", "database"]


def git(repo, *args):
    subprocess.run(
        ["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false", *args],
        cwd=repo, check=True, capture_output=True,
    )


def put(repo, files):
    for path, text in files.items():
        full = os.path.join(repo, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w") as f:
            f.write(text)
    git(repo, "add", "-A")


class PinBranchMode(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        repo, cls.scratch = os.path.join(cls.tmp.name, "repo"), os.path.join(cls.tmp.name, "scratch")
        os.makedirs(repo)
        git(repo, "init", "-q", "-b", "main")
        put(repo, BASE)
        git(repo, "commit", "-q", "-m", "chore: base")
        git(repo, "checkout", "-q", "-b", "feat/x")
        put(repo, {path: text for path, (text, _) in CHANGED.items()})
        git(repo, "commit", "-q", "-m", "feat: add everything")
        done = subprocess.run(
            [sys.executable, "-I", PIN, cls.scratch, "branch", "main"], cwd=repo, capture_output=True, text=True
        )
        assert done.returncode == 0, done.stderr
        with open(os.path.join(cls.scratch, "pin.md")) as f:
            cls.pin = f.read()

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def test_each_changed_file_gets_its_domains(self):
        files = self.pin.split("## Files\n", 1)[1].split("\n\n", 1)[0].splitlines()
        got = dict(line[2:].split(": ", 1) for line in files)
        self.assertEqual(got, {path: found for path, (_, found) in CHANGED.items()})

    def test_every_domain_grep_ran(self):
        for domain in DOMAINS:
            with self.subTest(domain=domain):
                self.assertIn(f"- {self.scratch}/grep-{domain}.txt", self.pin)

    def test_a_step_that_cannot_run_is_a_fail_line_and_the_rest_runs(self):
        # the throwaway repo has no typescript package, so ts-signatures.mjs cannot run
        fails = [line for line in self.pin.splitlines() if line.startswith("FAIL")]
        self.assertEqual(len(fails), 1, fails)
        self.assertTrue(fails[0].startswith("FAIL ts-signatures.mjs:"), fails[0])

    def test_spec_draft_holds_the_commits(self):
        with open(os.path.join(self.scratch, "spec.md")) as f:
            self.assertIn("feat: add everything", f.read())


if __name__ == "__main__":
    unittest.main()
