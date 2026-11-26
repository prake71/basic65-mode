#!/usr/bin/env python3

# Copyright (C) 2026 Peter Rake
# SPDX-License-Identifier: GPL-3.0-or-later
#
# This program is free software: you can redistribute it and/or
# modify it under the terms of the GNU General Public License
# as published by the Free Software Foundation, either version 3
# of the License, or (at your option) any later version.
#
# This program is distributed WITHOUT ANY WARRANTY.
# See the GNU General Public License for more details.
#
# See LICENSE or https://www.gnu.org/licenses/.

"""Extract PETSCII code mappings from VICE petcat source."""

import re
import sys
import ast
from pathlib import Path


# Tables in petcat lookup order for BASIC65.
TABLES = [
    ("hexcodes",   0x00, 256),
    ("ctrl1",      0x00, 32),
    ("a_ctrl1",    0x00, 32),
    ("b_ctrl1",    0x00, 32),
    ("c_ctrl1",    0x00, 32),
    ("d_ctrl1",    0x00, 32),
    ("cbmchars",   0x20, 32),
    ("a_cbmchars", 0x20, 32),
    ("ctrl2",      0x80, 32),
    ("a_ctrl2",    0x80, 32),
    ("b_ctrl2",    0x80, 32),
    ("c_ctrl2",    0x80, 32),
    ("cbmkeys",    0xA0, 64),
    ("a_cbmkeys",  0xA0, 64),
]


def extract_table(source, name, size):
    """Extract string entries from a C array."""

    pattern = (
        rf"\b{name}\s*\[[^\]]+\]\s*"
        rf"=\s*\{{(.*?)\}}\s*;"
    )

    match = re.search(pattern, source, re.DOTALL)

    if not match:
        raise ValueError(f"Table not found: {name}")

    strings = re.findall(
        r'"(?:\\.|[^"\\])*"', match.group(1)
    )

    values = [ast.literal_eval(s) for s in strings]

    if len(values) != size:
        raise ValueError(
            f"{name}: expected {size} entries, "
            f"found {len(values)}"
        )

    return values


def extract_codes(source):
    """Build PETSCII mappings using petcat lookup order."""

    codes = {}

    for name, offset, size in TABLES:
        values = extract_table(source, name, size)

        for index, value in enumerate(values):
            if not value or not value.isprintable():
                continue

            code = offset + index
            key = value.lower()

            # First matching entry wins, just like petcat.
            if key not in codes:
                codes[key] = (code, value, name)

    return codes


def main():
    if len(sys.argv) != 2:
        sys.exit(f"Usage: {sys.argv[0]} petcat.c")

    source = Path(sys.argv[1]).read_text(encoding="utf-8")
    codes = extract_codes(source)

    print(f"{'HEX':<6} {'DEC':>3}  {'NAME':<20} TABLE")
    print("-" * 50)

    for code, name, table in sorted(codes.values()):
        print(f"${code:02X}    {code:3d}  {name:<20} {table}")

    print()
    print(f"Total unique PETSCII names: {len(codes)}")


if __name__ == "__main__":
    main()
    
