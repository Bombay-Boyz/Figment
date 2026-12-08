#!/usr/bin/env python3
"""Copy compiled code into the documents.

Every Haskell block in README.md and docs/*.md is a copy of a marked region
of a module under test/Docs, which the test suite compiles and runs; every
sample output is a file under docs/examples, which the test suite compares
with what the code prints. This script rewrites the blocks from their
sources. The test suite (Figment.Test.Docs) is the check that they match.

A block is marked by a comment on the line before its fence:

    <!-- snippet: NAME -->     region NAME of a test/Docs module
    <!-- file: PATH -->        the file PATH, relative to the repository root

In a module a region runs from `-- snippet: NAME` to `-- end snippet`;
regions with the same name are joined, and the indentation of the marker
line is removed from the region.

    python3 scripts/sync-docs.py            rewrite the documents
    python3 scripts/sync-docs.py --check    only report which blocks differ
"""
import glob
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def read(path):
    with open(os.path.join(ROOT, path), encoding="utf-8") as f:
        return f.read()


def trim(lines):
    lines = [l.rstrip() for l in lines]
    while lines and not lines[0]:
        lines.pop(0)
    while lines and not lines[-1]:
        lines.pop()
    return lines


def snippets():
    found = {}
    for path in sorted(glob.glob(os.path.join(ROOT, "test", "Docs", "*.hs"))):
        current = None
        for line in read(os.path.relpath(path, ROOT)).split("\n"):
            stripped = line.strip()
            if stripped.startswith("-- snippet: "):
                current = (stripped[len("-- snippet: "):].strip(), len(line) - len(line.lstrip(" ")))
            elif stripped == "-- end snippet":
                current = None
            elif current is not None:
                name, indent = current
                lead = len(line) - len(line.lstrip(" "))
                found.setdefault(name, []).append(line[min(indent, lead):].rstrip())
    return found


MARKER = re.compile(r"^\s*<!-- (snippet|file): (.+?) -->\s*$")


def sync(path, source, check):
    lines = source.split("\n")
    out = []
    marker = None
    i = 0
    changed = []
    while i < len(lines):
        line = lines[i]
        m = MARKER.match(line)
        if m:
            marker = (m.group(1), m.group(2).strip())
            out.append(line)
            i += 1
            continue
        if line.lstrip().startswith("```") and marker is not None:
            kind, name = marker
            marker = None
            j = i + 1
            while j < len(lines) and lines[j].strip() != "```":
                j += 1
            if kind == "snippet":
                if name not in SNIPPETS:
                    sys.exit(f"{path}:{i + 1}: unknown snippet {name!r}")
                body = trim(SNIPPETS[name])
            else:
                body = trim(read(name).split("\n"))
            if trim(lines[i + 1:j]) != body:
                changed.append(f"{path}:{i + 1}: {kind} {name}")
            out.append(line)
            out.extend(body)
            out.append(lines[j] if j < len(lines) else "```")
            i = j + 1
            continue
        if line.strip():
            marker = None
        out.append(line)
        i += 1
    return "\n".join(out), changed


SNIPPETS = snippets()


def main():
    check = "--check" in sys.argv
    files = ["README.md"] + sorted(os.path.join("docs", f) for f in os.listdir(os.path.join(ROOT, "docs")) if f.endswith(".md"))
    differing = []
    for f in files:
        old = read(f)
        new, changed = sync(f, old, check)
        differing.extend(changed)
        if new != old and not check:
            with open(os.path.join(ROOT, f), "w", encoding="utf-8") as fh:
                fh.write(new)
            print("updated", f)
    for d in differing:
        print(("differs: " if check else "rewrote: ") + d)
    if check and differing:
        sys.exit(1)


main()
