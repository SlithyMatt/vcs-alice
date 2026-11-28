#!/usr/bin/env python3
"""Splice generated sections into a bank's source.
Usage: splice.py alice_bankN.asm generated.txt [...]

Each generated file holds sections that start with a "; ---- NAME ----"
line. In the .asm, the lines between "; >>> generated: NAME" and
"; <<< generated: NAME" are replaced by that section; everything else is
left alone. A section without markers, or markers without a section, is
an error."""
import re, sys

target = sys.argv[1]
sections = {}
for fn in sys.argv[2:]:
    name = None
    for line in open(fn).read().splitlines():
        m = re.match(r'^; ---- (\w+) ----$', line)
        if m:
            name = m[1]
            sections[name] = []
        elif name:
            sections[name].append(line)

out, used, skipping = [], set(), None
for line in open(target).read().splitlines():
    m = re.match(r'^; (>>>|<<<) generated: (\w+)$', line)
    if m and m[1] == '>>>':
        name = m[2]
        if name not in sections:
            sys.exit(f"{target}: no generated section '{name}'")
        out.append(line)
        out += sections[name]
        used.add(name)
        skipping = name
    elif m:
        if skipping != m[2]:
            sys.exit(f"{target}: unexpected end marker for '{m[2]}'")
        out.append(line)
        skipping = None
    elif not skipping:
        out.append(line)
if skipping:
    sys.exit(f"{target}: no end marker for '{skipping}'")
missing = set(sections) - used
if missing:
    sys.exit(f"{target}: no markers for {', '.join(sorted(missing))}")
open(target, 'w').write('\n'.join(out) + '\n')
print(f"{target}: replaced {', '.join(sorted(used))}")
