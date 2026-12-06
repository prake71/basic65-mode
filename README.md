# BASIC65 Mode for Emacs

A BASIC65 cross-development environment for the MEGA65.

**Current version: 0.3**

## Motivation

As a retro computing enthusiast, I wanted to have a
cross-development environment for my MEGA65 computer.

My primary focus is BASIC65, an extended version of
Commodore's BASIC 10, using my familiar editor: Emacs.

The goal of this project is to provide a simple and
comfortable development workflow without having to leave
the editor.

BASIC65 Mode supports both the Xemu MEGA65 emulator and
a physical MEGA65 connected via Ethernet.

## Features

- BASIC65 syntax highlighting
- Support for line-numbered BASIC programs
- Automatic lowercase conversion outside string literals
- PETSCII control code insertion and completion
- PETSCII Unicode conversion
- Optional retro font using C64 Pro Mono (separate installation required)
- Automatic file association for .bas and .bas65 files
- Classic BASIC editing without automatic indentation
- Conversion of BASIC65 source code to PRG files
- Automatic removal of blank lines during tokenization
- Direct program execution in Xemu
- Direct program execution on a physical MEGA65
- Xemu process management from within Emacs
- Validation of PETSCII control codes and repetition syntax
- Conservative BASIC line length validation before tokenization
- Automatic cleanup of temporary source and PRG files
- External executable availability checks
- Improved tokenization and execution error reporting

## Development Workflow

```text
                    Emacs
                      |
                BASIC65 source
                      |
                    petcat
                      |
                   PRG file
                      |
          +-----------+-----------+
          |                       |
        Xemu                  etherload
          |                       |
   Emulated MEGA65         Physical MEGA65
```

Write your BASIC65 program in Emacs and execute it
with a single keyboard shortcut.

There is no need to manually create PRG files or
transfer them to the target machine.

## Prerequisites

### Emacs

- GNU Emacs
- [basic-mode](https://github.com/dykstrom/basic-mode)

### External Tools

| Tool | Purpose | Required |
| --- | --- | --- |
| petcat | BASIC65 tokenization | Yes |
| xmega65 | MEGA65 emulation | Optional |
| etherload | Physical MEGA65 execution | Optional |

External tools should be available in your PATH.
Alternatively, their paths can be configured individually.

### Project Links

- [GNU Emacs](https://www.gnu.org/software/emacs/)
- [VICE](https://vice-emu.sourceforge.io/)
- [Xemu](https://github.com/xemu-project/xemu)
- [MEGA65 Tools](https://github.com/MEGA65/mega65-tools)

Make sure that your version of petcat supports BASIC65
tokenization using the `-w65` option.

## Installation

Clone the repository:

```bash
cd ~/.emacs.d
git clone https://github.com/prake71/basic65-mode.git
```

Add the following lines to your Emacs initialization file:

```elisp
(add-to-list 'load-path "~/.emacs.d/basic65-mode/src/")
(require 'basic65-mode)
```

Restart Emacs or evaluate your initialization file using:

```text
M-x eval-buffer
```

BASIC65 Mode will automatically be activated when opening
files with the extensions `.bas` or `.bas65`.

## Configuration

By default, BASIC65 Mode expects the external tools to
be available in your PATH.

If necessary, configure their locations in your Emacs
initialization file:

```elisp
(setq basic65-petcat-command "/path/to/petcat")
(setq basic65-xemu-command "/path/to/xmega65")
(setq basic65-etherload-command "/path/to/etherload")
```

These settings are also available through:

```text
M-x customize-group RET basic65 RET
```

## Keyboard Shortcuts

| Shortcut | Description |
| --- | --- |
| C-c C-x | Run program in Xemu |
| C-c C-k | Terminate the running Xemu session |
| C-c m | Run program on a physical MEGA65 |
| C-c C-r | Renumber BASIC program lines |
| RET | Insert a newline without indentation |
| { | Insert PETSCII control code inside a string |

## Running Programs in Xemu

Make sure that Xemu's `xmega65` executable is installed
and available.

Open a BASIC65 source file and press:

```text
C-c C-x
```

The program will automatically be tokenized using petcat
and launched in Xemu.

If a previously started Xemu session is still running,
it will be terminated before launching the new program.

To manually terminate the Xemu session, press:

```text
C-c C-k
```

## Running Programs on a Physical MEGA65

Since version 0.3, BASIC65 Mode supports direct program
execution on a physical MEGA65 using etherload.

### Requirements

- A physical MEGA65
- An Ethernet connection to the local network
- Ethernet loading enabled on the MEGA65
- The etherload utility installed on the host computer

### Testing the Connection

Before using BASIC65 Mode, check whether etherload can
discover your MEGA65:

```bash
etherload --discover
```

You can also test the complete workflow manually:

```bash
petcat -w65 -o hello.prg -- hello.bas
etherload -r hello.prg
```

### Running from Emacs

Open your BASIC65 source file and press:

```text
C-c m
```

BASIC65 Mode will automatically:

1. Create a temporary BASIC source file.
2. Remove empty lines from the temporary source.
3. Validate the source before tokenization.
4. Convert the source code into a tokenized PRG file.
5. Transfer the program to the MEGA65 using etherload.
6. Start the program on the MEGA65.

The original source buffer remains unchanged.

## Validation and Error Handling

Before tokenization, BASIC65 Mode checks PETSCII expressions inside
strings and applies conservative limits of 2046 bytes per source line
and 250 bytes per line after PETSCII expansion. These checks are
protective preflight limits, not official BASIC65 line length limits
or a guarantee that every input can be tokenized safely.

Missing external executables and tokenization failures are reported
in Emacs. Non-zero exit codes from external execution processes are
reported, with process output available for troubleshooting.
Temporary source and PRG files are cleaned up during normal operation
and handled failure paths.

## Example Program

A simple program to test the development workflow:

```basic
100 print "enter a temperature in degrees fahrenheit:"
110 input f
120 c=(f-32)*5/9
130 print
140 print f;" degrees fahrenheit is ";c;" degrees celsius."
```

Save the program as `temperature.bas` and run it either
in Xemu or on your physical MEGA65.

Additional BASIC65 example programs can be found in
the `example` directory.

## PETSCII Reference

For a complete list of supported PETSCII codes,
symbolic names, aliases and repetition syntax,
see the [PETSCII Reference](PETSCII.md).

## What's New in Version 0.3

### New Features

- Direct execution on a physical MEGA65 via Ethernet
- Integration of etherload
- Configurable etherload executable path
- New keyboard shortcut for physical MEGA65 execution
- Comprehensive PETSCII reference documentation
- PETSCII validation and repetition syntax
- PETSCII demonstration program
- Additional BASIC65 example programs

### Improvements

- Improved automatic lowercase conversion
- Preservation of uppercase characters inside strings
- Lowercase conversion of pasted source code
- Improved RETURN key behavior
- Automatic removal of empty lines during PRG export
- Automatic cleanup of temporary source and PRG files
- Improved tokenization error handling
- Conservative BASIC line length validation before tokenization
- Improved external executable and process error handling

### Internal Changes

- Simplified lowercase conversion implementation
- Removed obsolete functions and redundant hooks
- Updated Xemu process handling
- Automated generation of PETSCII tables from VICE petcat source code
- Automated PETSCII compatibility tests
- Improved Git ignore patterns
- Changed project license from MIT to GPL-3.0-or-later
- Preserved original VICE petcat contributor credits

## Roadmap

Possible future improvements:

- Further improvements to PETSCII editing
- Review of Emacs version compatibility
- Clarification of redistribution rights for the PXLfont88665b TrueType font with Retrofan and atomcode

The PXLfont88665b font files are not included in the current release
tree pending clarification of redistribution rights. The optional
retro font functions use C64 Pro Mono, which must be installed separately.

## Resources

Before programming comes research.

The following articles by Dan Sanderson were particularly
helpful during the initial development of this project:

- [Back to Basics](https://dansanderson.com/mega65/back-to-basics/)
- [Cross-Development](https://dansanderson.com/mega65/cross-development/)

## Acknowledgements

BASIC65 Mode builds upon the work of several excellent
open-source projects and their communities:

- Johan Dykstrom and the basic-mode project
- The VICE development team
- The Xemu development team
- The MEGA65 development team
- Dan Sanderson and the MEGA65 community

## AI-Assisted Development

This project is developed by a human with the assistance of artificial
intelligence, primarily OpenAI's ChatGPT.

AI is used as a collaborative tool for:

- Software design and implementation
- Code review and refactoring
- Troubleshooting and debugging
- Technical documentation

The project's vision, design decisions and development direction
remain with the author.

The development workflow includes practical testing in the Xemu
emulator and on physical MEGA65 hardware.

AI is considered a development tool, not a replacement for human
understanding, creativity or responsibility.

The author remains responsible for the published code and
documentation.

## License

Starting with version 0.3, BASIC65 Mode is licensed under the
GNU General Public License, version 3 or any later version
(GPL-3.0-or-later).

Previous versions were released under the MIT License.
The original MIT license is preserved in `LICENSES/MIT.txt`.

The license change allows the integration of PETSCII control
code tables derived from the VICE petcat source code.

See [LICENSE](LICENSE) for the full license text.

## Author

Peter Rake

https://github.com/prake71/basic65-mode
