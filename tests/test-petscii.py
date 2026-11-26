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
"""Validate PETSCII code mappings against VICE petcat."""

import sys
import subprocess
import importlib.util
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
GENERATOR = ROOT / "tools" / "generate-petscii.py"

PETCAT = "petcat"


def load_generator():
    """Import the PETSCII generator."""

    spec = importlib.util.spec_from_file_location(
        "generate_petscii", GENERATOR
    )

    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    return module


def tokenize(notation, directory):
    """Tokenize a minimal BASIC65 program."""

    source = directory / "test.bas"
    target = directory / "test.prg"

    source.write_text(
        f'10 print "{notation}"\n',
        encoding="ascii"
    )

    target.unlink(missing_ok=True)

    result = subprocess.run(
        [
            PETCAT,
            "-ic",
            "-w65",
            "-f",
            "-o", str(target),
            "--", str(source)
        ],
        capture_output=True,
        text=True
    )

    if result.returncode != 0:
        raise RuntimeError(result.stderr.strip())

    if not target.exists():
        raise RuntimeError("No PRG file generated")

    return target.read_bytes()


def extract_payload(data):
    """Extract the string payload from a test PRG."""

    # Skip load address, next-line pointer and line number.
    body = data[6:]

    start = body.index(b'"')

    # Find the final quotation mark.
    end = body.rindex(b'"')

    if end <= start:
        raise ValueError("Invalid BASIC string")

    return body[start + 1:end]


def test_code(notation, expected, directory):
    """Compare tokenized bytes with expected bytes."""

    try:
        data = tokenize(notation, directory)
        actual = extract_payload(data)

        if actual == expected:
            return True, actual.hex(" ").upper()

        return False, actual.hex(" ").upper()

    except (RuntimeError, ValueError) as error:
        return False, str(error)


def main():

    if len(sys.argv) != 2:
        sys.exit(f"Usage: {sys.argv[0]} petcat.c")

    generator = load_generator()

    source = Path(sys.argv[1]).read_text(
        encoding="utf-8"
    )

    codes = generator.extract_codes(source)

    passed = 0
    failed = 0
    skipped = 0

    with tempfile.TemporaryDirectory() as tmp:
        directory = Path(tmp)

        tests = []

        # Test all hexadecimal and symbolic names.
        for code, name, table in sorted(codes.values()):
            tests.append(
                ("{" + name + "}", bytes([code]))
            )

        # Test decimal notation.
        for code in range(256):
            tests.append(
                ("{" + str(code) + "}", bytes([code]))
            )

        # Test repetition syntax.
        tests.extend([
            ("{10 space}", b"\x20" * 10),
            ("{10space}", b"\x20" * 10),
            ("{space*10}", b"\x20" * 10),
            ("{CBM-A*5}", b"\xb0" * 5),
            ("{5 CBM-A}", b"\xb0" * 5),
            ("{$93*3}", b"\x93" * 3),
            ("{3 $93}", b"\x93" * 3),
        ])

        for notation, expected in tests:

            # These bytes can interfere with BASIC syntax.
            if expected in (b"\x00", b"\x22"):
                print(f"SKIP  {notation:<24}")
                skipped += 1
                continue

            success, actual = test_code(
                notation, expected, directory
            )

            expected_hex = expected.hex(" ").upper()

            if success:
                status = "PASS"
                passed += 1
            else:
                status = "FAIL"
                failed += 1

            print(
                f"{status}  {notation:<24} "
                f"expected: {expected_hex:<30} "
                f"actual: {actual}"
            )

    print()
    print("=" * 60)
    print("PETSCII compatibility test")
    print("=" * 60)
    print(f"Total:   {passed + failed + skipped}")
    print(f"Passed:  {passed}")
    print(f"Failed:  {failed}")
    print(f"Skipped: {skipped}")

    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
