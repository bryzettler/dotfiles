#!/usr/bin/env python3
"""Block Bash commands that destroy work or print a .env file. Run by block-destructive-git.sh.

It covers git, gh, `rm` with recursive and force, and the commands that print a file.
The permission rules `Read(.env*)` and `Bash(rm -rf *)` match one spelling each: a
path (`/bin/cat`), a prefix (`sudo`, `RTK_DISABLED=1`), or another flag order gets past them.

Reads the PreToolUse input of the Bash tool on stdin. Exit 2 with the reason on
stderr blocks the call; exit 0 allows it.

The command is split the way the shell splits it, so text in a quoted argument
(a commit message, an echo) is not a command, and a git call behind a path, a
subshell, `-C <dir>`, `cd <dir> &&`, or `bash -c` still is.
Tests: config/claude/tests/test_block_destructive_git.py.
"""
import json
import os
import re
import shlex
import subprocess
import sys

OPERATORS = "();<>|&\n"
HEREDOC = re.compile(r"(?<!<)<<-?\s*(['\"]?)([A-Za-z_]\w*)\1")
SHELL = re.compile(r"(^|[\s;&|(/])(bash|sh|zsh)\s")
# a quoted argument of one of these is itself a command line
RUNS_ITS_ARGUMENT = {"bash", "sh", "zsh", "eval", "ssh", "watch"}
PROTECTED = re.compile(r"^(main|master|develop|development)$", re.I)
# git options that take their value as the next word
GIT_VALUE_OPTIONS = {"-C", "-c", "--git-dir", "--work-tree", "--namespace", "--config-env", "--exec-path"}
PUSH_VALUE_OPTIONS = {"-o", "--push-option", "--repo", "--receive-pack", "--exec"}
# commands that print the files they are given
READERS = {
    "cat", "head", "tail", "less", "more", "bat", "nl", "tac", "sort", "uniq", "cut", "strings", "xxd", "od",
    "hexdump", "base64", "diff", "grep", "egrep", "fgrep", "rg", "ag", "sed", "awk", "jq", "yq",
}
# their first plain word is a pattern or a script, unless one of these options gives it
PATTERN_FIRST = {"grep", "egrep", "fgrep", "rg", "ag", "sed", "awk", "jq", "yq"}
PATTERN_OPTIONS = ("-e", "-f", "--regexp", "--expression", "--file", "--from-file")
# words that run the command after them
PREFIXES = {"sudo", "command", "env", "exec", "time", "nice", "nohup", "builtin", "rtk", "xargs"}


class Blocked(Exception):
    pass


def strip_heredocs(text):
    """Drop each here-document body, unless it feeds a shell and so is commands."""
    kept, waiting, keep_body = [], [], False
    for line in text.split("\n"):
        if waiting:
            if line.strip() == waiting[0]:
                waiting.pop(0)
            elif keep_body:
                kept.append(line)
            continue
        waiting = [m.group(2) for m in HEREDOC.finditer(line)]
        keep_body = bool(waiting and SHELL.search(line[: HEREDOC.search(line).start()] + " "))
        kept.append(HEREDOC.sub("", line))
    return "\n".join(kept)


def tokens(text):
    lex = shlex.shlex(text, posix=True, punctuation_chars=OPERATORS)
    lex.whitespace = " \t\r"
    lex.whitespace_split = True
    lex.commenters = ""
    try:
        return list(lex)
    except ValueError:
        # unbalanced quotes: read every word as code
        return re.findall(r"[();<>|&\n]+|[^\s();<>|&]+", text.replace('"', " ").replace("'", " "))


def segments(text):
    """The words of each simple command, in order."""
    words, comment, skip = [], False, False
    for tok in tokens(strip_heredocs(text)):
        operator = all(c in OPERATORS for c in tok)
        if comment:
            comment = "\n" not in tok or not operator
            if comment:
                continue
        if operator and ("<" in tok or ">" in tok):
            skip = True  # the next word is the redirect's file
        elif operator:
            yield words
            words = []
        elif skip:
            skip = False
        elif tok.startswith("#"):
            comment = True
        else:
            words.append(tok)
    yield words


def short(args, letter):
    """True when a short option cluster (`-fd`) holds the letter."""
    return any(re.fullmatch(r"-[A-Za-z]+", a) and letter in a for a in args)


def has(args, *names):
    return any(a.split("=")[0] in names for a in args)


def git_out(repo, *args):
    done = subprocess.run(["git", "-C", repo, *args], capture_output=True, text=True)
    return done.stdout.strip() if done.returncode == 0 else ""


def is_protected(branch, repo):
    branch = branch.removeprefix("refs/heads/")
    default = git_out(repo, "symbolic-ref", "--short", "refs/remotes/origin/HEAD").removeprefix("origin/")
    return branch == default or bool(PROTECTED.match(branch))


def current_branch(repo):
    branch = git_out(repo, "branch", "--show-current")
    if not branch:
        raise Blocked("pushes from an unknown or detached branch")
    return branch


def check_push(args, repo):
    refs, it = [], iter(args)
    for arg in it:
        if arg in PUSH_VALUE_OPTIONS:
            next(it, None)
        elif arg.startswith("-"):
            if has([arg], "--force", "--force-with-lease", "--force-if-includes") or short([arg], "f"):
                raise Blocked("is a force push")
            if has([arg], "--all", "--mirror", "--branches"):
                raise Blocked("pushes every branch")
            if has([arg], "--delete", "--prune") or short([arg], "d"):
                raise Blocked("deletes remote branches")
        elif arg.startswith("+"):
            raise Blocked("is a force push")
        elif arg.startswith(":"):
            raise Blocked("deletes a remote branch")
        else:
            refs.append(arg)
    # the first word is the remote; with no refspec the target is the current branch
    for ref in refs[1:] or ["HEAD"]:
        target = ref.split(":", 1)[-1]
        if target == "HEAD":
            target = current_branch(repo)
        if is_protected(target, repo):
            raise Blocked(f"pushes protected branch '{target}'")


def check_checkout(args, repo):
    if has(args, "--force") or short(args, "f"):
        raise Blocked("discards working tree changes")
    if short(args, "B"):
        raise Blocked("resets a branch that exists")
    paths = args[args.index("--") + 1:] if "--" in args else []
    before = args[: args.index("--")] if "--" in args else args
    names = [a for a in before if not a.startswith("-")]
    creates = has(args, "-b", "--orphan")
    if paths or "." in names or (len(names) > 1 and not creates):
        raise Blocked("discards working tree changes")
    # one name: a path, unless it is also a commit
    if len(names) == 1 and not creates and os.path.lexists(os.path.join(repo, names[0])):
        if not git_out(repo, "rev-parse", "--verify", "--quiet", names[0] + "^{commit}"):
            raise Blocked("discards working tree changes")


def check_git(words, cwd):
    repo, it = cwd, iter(words)
    for word in it:
        if word == "-C":
            repo = os.path.join(repo, os.path.expanduser(next(it, "")))
        elif word in GIT_VALUE_OPTIONS:
            next(it, None)
        elif not word.startswith("-"):
            break
    else:
        return
    sub, args = word, list(it)
    first = next((a for a in args if not a.startswith("-")), "")
    if sub == "push":
        check_push(args, repo)
    elif sub == "checkout":
        check_checkout(args, repo)
    elif sub == "reset" and "--hard" in args:
        raise Blocked("discards working tree changes")
    elif sub == "clean" and (has(args, "--force") or short(args, "f")):
        if not (has(args, "--dry-run") or short(args, "n")):
            raise Blocked("deletes untracked files")
    elif sub == "restore":
        staged = has(args, "--staged") or short(args, "S")
        if not staged or has(args, "--worktree") or short(args, "W"):
            raise Blocked("discards working tree changes")
    elif sub == "switch":
        if has(args, "--force", "--discard-changes") or short(args, "f"):
            raise Blocked("discards working tree changes")
        if has(args, "--force-create") or short(args, "C"):
            raise Blocked("resets a branch that exists")
    elif sub == "branch" and (has(args, "--force") or short(args, "D") or short(args, "f")):
        raise Blocked("force-deletes or force-moves a branch")
    elif sub == "stash" and first in ("drop", "clear"):
        raise Blocked("deletes stashed work")
    elif sub == "reflog" and first in ("expire", "delete"):
        raise Blocked("deletes reflog entries")
    elif sub == "gc" and has(args, "--prune"):
        raise Blocked("prunes unreachable objects")
    elif sub == "worktree" and first == "remove" and (has(args, "--force") or short(args, "f")):
        raise Blocked("removes a worktree with changes in it")
    elif sub == "update-ref" and (has(args, "--delete") or short(args, "d")):
        raise Blocked("deletes a ref")


def check_gh(words):
    it, names = iter(words), []
    for word in it:
        if word in ("-R", "--repo"):
            next(it, None)
        elif not word.startswith("-"):
            names.append(word)
    if names[:2] == ["repo", "delete"]:
        raise Blocked("deletes a repository")
    if names[:2] == ["pr", "merge"]:
        raise Blocked("merges a pull request")
    if names[:1] == ["api"] and re.search(r"(-X|--method)[ =]?DELETE\b", " ".join(words), re.I):
        raise Blocked("sends a DELETE to the GitHub API")
    if names[:1] == ["api"] and is_api_merge(words):
        raise Blocked("merges a pull request")


def is_api_merge(words):
    """True when a `gh api` call merges a pull request by REST or GraphQL."""
    text = " ".join(words)
    if re.search(r"\bmergePullRequest\b", text):
        return True
    if not any(re.search(r"(^|/)pulls/[^/\s]+/merge/?$", w) for w in words):
        return False
    method = re.search(r"(?:-X|--method)[ =]?([A-Za-z]+)", text)
    if method:
        return method.group(1).upper() != "GET"
    # gh api sends POST when the call carries fields or a body
    return any(re.match(r"(-f|-F|--field|--raw-field|--input)(=|$)", w) for w in words)


def is_env_file(word):
    return os.path.basename(word).startswith(".env")


def check_read(name, args):
    files = [a for a in args if not a.startswith("-")]
    if name in PATTERN_FIRST and not has(args, *PATTERN_OPTIONS):
        files = files[1:]
    if any(is_env_file(f) for f in files):
        raise Blocked("prints a .env file")


def check_rm(args):
    options = args[: args.index("--")] if "--" in args else args
    recursive = has(options, "--recursive") or short(options, "r") or short(options, "R")
    if recursive and (has(options, "--force") or short(options, "f")):
        raise Blocked("removes a folder tree with force (rm -r, without -f, is allowed)")


def command_name(words):
    """The command the shell runs: the first word after assignments, prefixes, and their options."""
    for i, word in enumerate(words):
        prefix = re.match(r"\w+=", word) or os.path.basename(word) in PREFIXES or (i and word.startswith("-"))
        if not prefix:
            return os.path.basename(word), words[i + 1:]
    return "", []


def check(text, cwd, depth=0):
    stream = tokens(strip_heredocs(text))
    if any(op == "<" and is_env_file(word) for op, word in zip(stream, stream[1:])):
        raise Blocked("prints a .env file")
    for words in segments(text):
        if len(words) > 1 and words[0] in ("cd", "pushd"):
            cwd = os.path.join(cwd, os.path.expanduser(words[1]))
        name, args = command_name(words)
        if name == "rm":
            check_rm(args)
        for i, word in enumerate(words):
            name = os.path.basename(word)
            if name == "git":
                check_git(words[i + 1:], cwd)
            elif name == "gh":
                check_gh(words[i + 1:])
            elif name in READERS:
                check_read(name, words[i + 1:])
        if depth > 2:
            continue
        runs = any(os.path.basename(w) in RUNS_ITS_ARGUMENT for w in words)
        for word in words:
            if "$(" in word or "`" in word:
                check(word.replace("$(", " ( ").replace("`", " ; "), cwd, depth + 1)
            elif runs and " " in word:
                check(word, cwd, depth + 1)


def main():
    data = json.load(sys.stdin)
    command = (data.get("tool_input") or {}).get("command") or ""
    try:
        check(command, data.get("cwd") or os.getcwd())
    except Blocked as reason:
        print(f"BLOCKED: '{command}' {reason}. The user has prevented you from doing this.", file=sys.stderr)
        sys.exit(2)
    except Exception as error:
        if re.search(r"\b(git|gh|rm)\b|\.env", command):
            print(f"BLOCKED: the Bash guardrail hook could not read this command ({error!r}).", file=sys.stderr)
            sys.exit(2)


if __name__ == "__main__":
    main()
