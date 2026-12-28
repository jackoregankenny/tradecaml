#!/usr/bin/env python3
"""Check that the code in each guide is code we compile.

A guide names its program near the top, as in
    <!-- code: examples/first_screen/page.ml -->
Every ```ocaml block must then appear in that program, line for line. Add
more names, split by spaces, to look in several. Mark a block that is meant
to fail with ```ocaml wrong, and it is skipped.
"""
import pathlib
import re
import sys

root = pathlib.Path(__file__).resolve().parent.parent
bad = blocks = 0
guides = sorted((root / "docs" / "guides").glob("*.md"))
for guide in guides:
    text = guide.read_text()
    named = re.search(r"<!-- code: (.+?) -->", text)
    code = "\n".join((root / f).read_text() for f in named[1].split()) if named else ""
    for block in re.finditer(r"^```ocaml\n(.*?)^```", text, re.M | re.S):
        blocks += 1
        if block[1].strip("\n") not in code:
            bad += 1
            line = text.count("\n", 0, block.start()) + 1
            print(f"{guide.relative_to(root)}:{line}: this code isn't in {named[1] if named else 'any program'}")
print(f"{len(guides)} guides, {blocks} blocks of code, {bad} out of date")
sys.exit(bad > 0)
