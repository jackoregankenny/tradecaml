#!/usr/bin/env python3
"""Check that every link between the Markdown files leads somewhere: the file
exists, and so does the heading after a #. Web addresses aren't visited."""
import re, subprocess, sys, unicodedata
from pathlib import Path

root = Path(__file__).resolve().parent.parent
listed = subprocess.run(["git", "ls-files", "-co", "--exclude-standard", "*.md"], cwd=root, text=True,
                        capture_output=True, check=True).stdout.split("\n")
files = [root / f for f in listed if f and not f.startswith(".oxcaml/") and (root / f).exists()]
fence = re.compile(r"^( *)(```+|~~~+).*?^\1\2", re.M | re.S)


def anchors(path):
    text = fence.sub("", path.read_text())
    found, seen = set(re.findall(r'<a (?:id|name)="([^"]+)"', text)), {}
    for heading in re.findall(r"^#{1,6} +(.+?) *#* *$", text, re.M):
        heading = re.sub(r"\[([^\]]*)\]\([^)]*\)", r"\1", heading).lower()
        slug = "".join(c for c in heading if c in " -_" or unicodedata.category(c)[0] in "LN").replace(" ", "-")
        n = seen.get(slug, 0)
        seen[slug] = n + 1
        found.add(f"{slug}-{n}" if n else slug)
    return found


broken = 0
for file in files:
    text = re.sub(r"`[^`\n]*`", lambda m: " " * len(m[0]), fence.sub(lambda m: "\n" * m[0].count("\n"), file.read_text()))
    for m in re.finditer(r'\]\(([^)\s]+)\)|(?:href|src|srcset)="([^"]+)"', text):
        link = m[1] or m[2]
        if re.match(r"[a-z]+:", link):
            continue
        target, _, anchor = link.partition("#")
        path = (file.parent / target).resolve() if target else file
        problem = None
        if not path.exists():
            problem = "no such file"
        elif anchor and path.suffix == ".md" and anchor not in anchors(path):
            problem = "no such heading"
        if problem:
            broken += 1
            print(f"{file.relative_to(root)}:{text.count(chr(10), 0, m.start()) + 1}: {link}: {problem}")
print(f"{len(files)} files, {broken} broken links")
sys.exit(broken > 0)
