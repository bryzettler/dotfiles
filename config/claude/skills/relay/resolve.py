#!/usr/bin/env python3
"""Resolve a session alias to live Claude terminals in herdr-core (`hc`).

Usage: resolve.py <alias|all|self>
Prints one tab-separated line per match: terminal address, status, alias, cwd.
Exit 0 on a single match (or any matches for `all`), 2 on no match, 3 when ambiguous.
"""
import json
import os
import subprocess
import sys

# alias -> repo directory basename. A worktree such as wallet-app-215-preview
# matches its repo by prefix.
ALIASES = {
    "hpl": "helium-program-library",
    "wallet": "wallet-app",
    "world": "world-explorer",
    "vote": "helium-vote",
    "k8s": "helium-foundation-k8s",
    "tuktuk": "tuktuk",
    "hotspot": "hotspot-app",
    "dotfiles": "dotfiles",
}


def hc(*args):
    out = subprocess.run(["hc", *args, "--json"], capture_output=True, text=True)
    if out.returncode != 0:
        raise RuntimeError(out.stderr.strip() or f"hc {' '.join(args)} failed")
    return json.loads(out.stdout)


def alias_of(title, cwd):
    title = (title or "").strip().lower()
    if title in ALIASES:
        return title
    base = os.path.basename(cwd or "")
    # Longest repo name first, so helium-program-library never matches a shorter prefix.
    for alias, repo in sorted(ALIASES.items(), key=lambda kv: -len(kv[1])):
        if base == repo or base.startswith(repo + "-"):
            return alias
    return title or base


def main():
    if len(sys.argv) != 2:
        print(__doc__.strip(), file=sys.stderr)
        return 2
    want = sys.argv[1].lower()
    try:
        terminals = hc("ls")["terminals"]
        rows = []
        for t in terminals:
            if t.get("agent") != "claude-code":
                continue
            # `ls` gives the launch folder; `get` gives the title and the folder
            # the agent runs in now.
            info = hc("get", t["address"])
            cwd = (info.get("foreground") or {}).get("cwd") or t.get("cwd", "")
            status = t.get("status") or (info.get("status") or {}).get("state", "unknown")
            rows.append((t["address"], status, alias_of(info.get("title"), cwd), cwd))
    except (RuntimeError, json.JSONDecodeError, KeyError) as e:
        print(e, file=sys.stderr)
        return 2
    me = os.environ.get("HC_TERMINAL_ID")

    if want == "self":
        hits = [r for r in rows if r[0] == me]
    elif want == "all":
        hits = [r for r in rows if r[0] != me]
    else:
        hits = [r for r in rows if r[2] == want and r[0] != me]

    for r in hits:
        print("\t".join(r))
    if not hits:
        print(f"no live claude session matches '{want}'", file=sys.stderr)
        for r in rows:
            print("\t".join(r), file=sys.stderr)
        return 2
    if want != "all" and len(hits) > 1:
        print("ambiguous: name the terminal address", file=sys.stderr)
        return 3
    return 0


if __name__ == "__main__":
    sys.exit(main())
