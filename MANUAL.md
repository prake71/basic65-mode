# BASIC65 Mode – User Manual

Version 0.3 | December 2026

## 1. Introduction

BASIC65 Mode is an Emacs minor mode for editing and running
MEGA65 BASIC65 programs.

It extends the existing
[basic-mode](https://github.com/dykstrom/basic-mode)
with MEGA65-specific functionality and provides an integrated
cross-development environment.

The main objective is to write, edit and execute BASIC65
programs without leaving Emacs.

Supported target systems:

- Xemu MEGA65 emulator
- Physical MEGA65 via Ethernet

## 2. Features

- BASIC65 syntax highlighting
- Support for line-numbered BASIC programs
- Automatic lowercase conversion outside string literals
- PETSCII control code insertion and completion
- PETSCII Unicode conversion
- Optional retro font switching using C64 Pro Mono
- BASIC65 tokenization using petcat
- Direct program execution in Xemu
- Direct program execution on a physical MEGA65
- Xemu process management
- PETSCII expression validation and repetition syntax
- Conservative source line length validation
- Automatic cleanup of temporary source and PRG files
- External executable checks and improved error reporting
- Display of existing PRG files in hexl-mode
- Unicode Private Use Area (PUA) inspection tools

## 3. Installation

### 3.1 Prerequisites

The following software is required:

- GNU Emacs
- basic-mode
- A recent version of VICE petcat with BASIC65 support

Depending on your target system, you also need:

- xmega65 for emulator-based development
- etherload for development on physical MEGA65 hardware

Project websites:

- Emacs: https://www.gnu.org/software/emacs/
- basic-mode: https://github.com/dykstrom/basic-mode
- VICE: https://vice-emu.sourceforge.io/
- Xemu: https://github.com/xemu-project/xemu
- MEGA65 Tools: https://github.com/MEGA65/mega65-tools

### 3.2 Installing basic-mode

Within Emacs, execute:

    M-x package-install RET basic-mode RET

Make sure that a package archive providing basic-mode,
such as MELPA, is configured.

### 3.3 Installing BASIC65 Mode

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

Restart Emacs or evaluate your initialization file:

    M-x eval-buffer

### 3.4 File Associations

BASIC65 Mode automatically registers the following
file extensions:

| Extension | Description |
|-----------|-------------|
| .bas      | BASIC source file |
| .bas65    | BASIC65 source file |

Opening a file with either extension activates basic-mode
with the BASIC65 extensions.

No additional configuration is required.

## 4. Configuration

### 4.1 External Tools

By default, BASIC65 Mode uses the following executable names:

```elisp
(setq basic65-petcat-command "petcat")
(setq basic65-xemu-command "xmega65")
(setq basic65-etherload-command "etherload")
```

If these tools are not available in your PATH,
specify their absolute paths instead.

For example:

```elisp
(setq basic65-petcat-command "/usr/local/bin/petcat")
(setq basic65-xemu-command "/usr/local/bin/xmega65")
(setq basic65-etherload-command "~/bin/etherload")
```

Adjust these paths according to your installation.

The customization interface can also be accessed using:

    M-x customize-group RET basic65 RET

### 4.2 Testing petcat

Verify that your version of petcat supports BASIC65:

```bash
petcat -help
```

The required tokenization option is:

    -w65

A simple manual conversion can be performed using:

```bash
petcat -w65 -o hello.prg -- hello.bas
```

## 5. Editing BASIC65 Programs

### 5.1 Creating a Program

Create a new file named `hello.bas` or `hello.bas65`.

Enter the following program:

```basic
10 print "Hello, MEGA65!"
20 goto 10
```

Save the file using:

    C-x C-s

The program can now be executed on either supported
target system.

### 5.2 Automatic Lowercase Conversion

BASIC65 Mode automatically converts uppercase ASCII
characters to lowercase outside string literals.

For example, entering:

```basic
10 PRINT "Hello World"
20 GOTO 10
```

results in:

```basic
10 print "Hello World"
20 goto 10
```

Characters inside string literals remain unchanged.

This behavior also applies to pasted source code.

### 5.3 Newline Behavior

Pressing RETURN inserts a newline and positions the
cursor at the beginning of the new line.

Automatic indentation is disabled while BASIC65 Mode
is active.

This provides a classic Commodore BASIC editing experience.

The automatic line numbering behavior of basic-mode
is not invoked when pressing RETURN.

### 5.4 Line Numbering

BASIC65 programs use explicit line numbers.

For example:

```basic
100 print "hello"
110 print "world"
120 end
```

To renumber the program, use:

    C-c C-r

This invokes the renumbering functionality inherited
from basic-mode.

### 5.5 Formatting

Formatting functionality provided by basic-mode
remains available.

To format the program:

    C-c C-f

To indent the current line manually:

    M-x indent-for-tab-command

## 6. PETSCII Support

### 6.1 Control Code Insertion

Typing an opening curly brace `{` inside a string
opens a selection prompt for PETSCII control codes.

Select the desired code and confirm with RETURN.

Examples of PETSCII control codes:

| Code    | Description |
|---------|-------------|
| {clr}   | Clear screen |
| {home}  | Move cursor to home position |
| {down}  | Move cursor down |
| {up}    | Move cursor up |
| {left}  | Move cursor left |
| {rght}  | Move cursor right |
| {red}   | Select red |
| {grn}   | Select green |
| {blu}   | Select blue |
| {wht}   | Select white |
| {rvon}  | Reverse video on |
| {rvof}  | Reverse video off |

The PETSCII insertion command can also be invoked
manually:

    M-x basic65-petscii-insert-code

For a complete reference of all 256 PETSCII byte values,
including symbolic names and aliases, see
[PETSCII Reference](PETSCII.md).

### 6.2 Example

```basic
10 print "{clr}"
20 print "{red}hello, mega65!"
30 print "{wht}"
40 end
```

During tokenization, petcat converts the textual
control codes into the corresponding PETSCII bytes.

### 6.3 Validation and Repetition

PETSCII expressions inside strings are validated before tokenization.
Symbolic names are case-insensitive. Hexadecimal byte values (`{$ff}`)
and decimal byte values (`{255}`) are supported in the range 0–255.

Examples of supported repetition syntax:

| Expression | Meaning |
|------------|---------|
| `{10 space}` | Ten spaces |
| `{10space}` | Ten spaces |
| `{space*10}` | Ten spaces |

Repetition counts must be between 1 and 255. Repetition of decimal
byte expressions and mixed prefix/suffix repetition are not supported.
This is a deliberately conservative subset of petcat syntax.
See [PETSCII Reference](PETSCII.md) for the complete reference and
compatibility notes.

### 6.4 Unicode Tools

The following commands are available for inspecting
Unicode characters and Private Use Area mappings.

#### Inspect Character at Point

    M-x basic65-char-info-at-point

Displays information about the character at the
current cursor position, including:

- Character
- Unicode code point
- Unicode character name
- General category

#### Display PUA Characters

    M-x basic65-show-unicode-pua-range

Displays a range of Unicode Private Use Area
characters in a separate buffer.

This is particularly useful when working with
retro fonts and PETSCII character mappings.



## 7. Running Programs in Xemu

### 7.1 Requirements

The Xemu MEGA65 emulator executable `xmega65`
must be installed and accessible from Emacs.

The executable location is configured using:

```elisp
(setq basic65-xemu-command "xmega65")
```

### 7.2 Running a Program

Open a BASIC65 source file and press:

    C-c C-x

Alternatively:

    M-x basic65-run-in-xemu

BASIC65 Mode creates a temporary PRG file using
petcat and launches Xemu with that program.

If an Xemu process previously started by BASIC65 Mode
is still running, it is terminated before the new
session is started.

### 7.3 Terminating Xemu

To terminate the running Xemu session:

    C-c C-k

Alternatively:

    M-x basic65-kill-xemu

Only the Xemu process managed by BASIC65 Mode
is affected.

## 8. Running Programs on a Physical MEGA65

Introduced in version 0.3.

BASIC65 Mode can transfer and execute BASIC65
programs directly on a physical MEGA65 using
the etherload utility.

### 8.1 Requirements

- Physical MEGA65
- Ethernet connection to the local network
- Ethernet loading enabled on the MEGA65
- etherload installed on the development computer
- Network configuration allowing IPv6 communication

The development computer does not necessarily require
a wired Ethernet connection.

A wireless connection can also work if both devices
can communicate on the same local network.

### 8.2 Network Setup

A typical network configuration:

```text
+----------------------+
| Development Computer |
| Emacs                |
| petcat               |
| etherload            |
+----------+-----------+
           |
          WiFi
           |
+----------+-----------+
| Router / Switch      |
+----------+-----------+
           |
        Ethernet
           |
+----------+-----------+
| Physical MEGA65      |
+----------------------+
```

This configuration has been successfully tested
during the development of BASIC65 Mode.

### 8.3 Discovering the MEGA65

Before using BASIC65 Mode, verify that etherload
can discover your MEGA65:

```bash
etherload --discover
```

The command should report a discovered MEGA65
and its IPv6 address.

If no MEGA65 is discovered, check:

- Ethernet connection
- Ethernet loading configuration
- Local network connectivity
- IPv6 configuration
- Firewall settings
- Wireless client isolation

### 8.4 Manual Transfer Test

Before using the Emacs integration, it is recommended
to test the workflow from a terminal.

Create a file named `hello.bas`:

```basic
10 print "hello from emacs"
20 end
```

Convert the source code:

```bash
petcat -w65 -o hello.prg -- hello.bas
```

Transfer and execute the program:

```bash
etherload -r hello.prg
```

The program should now execute on the MEGA65.

### 8.5 Running from Emacs

Open a BASIC65 source file and press:

    C-c m

Alternatively:

    M-x basic65-run-on-mega65

BASIC65 Mode automatically performs the following steps:

1. Creates a temporary BASIC source file.
2. Removes empty and whitespace-only lines.
3. Validates the source before tokenization.
4. Tokenizes the source using petcat into a temporary PRG file.
5. Transfers the PRG file using etherload.
6. Starts the program on the MEGA65.

If validation or tokenization fails, the transfer is not started.
Missing executables and non-zero process exit codes are reported in Emacs.

### 8.6 Inspecting etherload Output

The output of etherload is available in the
following Emacs buffer:

    *basic65-etherload*

Switch to this buffer using:

    C-x b RET *basic65-etherload* RET

This is useful for diagnosing connection or
transfer problems.

## 9. PRG Export and Tokenization

### 9.1 Development Workflow

```text
BASIC65 source buffer
          |
          v
Temporary BASIC source file
          |
          v
Remove empty lines
          |
          v
Validate source
          |
          v
Tokenization using petcat
          |
          v
Temporary PRG file
          |
          +-------------------+
          |                   |
          v                   v
        Xemu              etherload
          |                   |
          v                   v
  Emulated MEGA65      Physical MEGA65
```

Both target systems use the same tokenization
function.

### 9.2 Empty Lines

Empty lines can be used freely to structure
BASIC65 source code.

For example:

```basic
10 rem initialization
20 print "{clr}"

100 rem main program
110 print "hello"

200 end
```

Empty and whitespace-only lines are removed from
the temporary source before tokenization.

This prevents petcat from generating unwanted
empty numbered BASIC lines.

The original source buffer remains unchanged.

### 9.3 Temporary Files

Temporary BASIC source files are automatically
deleted after tokenization, including when an
error occurs.

Temporary PRG files are removed after the managed execution process
terminates, and during handled tokenization failure paths. They may
remain after an abrupt Emacs or system shutdown.

### 9.4 Inspecting petcat Output

The output of petcat is available in:

    *petcat-output*

Switch to this buffer using:

    C-x b RET *petcat-output* RET

The buffer may contain useful information about
tokenization errors and invalid BASIC source code.

### 9.5 Viewing Existing PRG Files

An existing PRG file can be inspected using:

    M-x basic65-view-prg

The command opens a PRG file with the same base
name as the current source file in hexl-mode.

For example:

    hello.bas -> hello.prg

The PRG file must already exist in the source
file's directory.

This command does not create a new PRG file
and does not automatically open the temporary
PRG files created during program execution.

### 9.6 Source Validation

Before tokenization, BASIC65 Mode checks PETSCII expressions inside
strings and applies the following conservative preflight limits:

- 2046 bytes per source line before expansion.
- 250 bytes per line after PETSCII expansion.

These are protective limits, not official BASIC65 line length limits
or a guarantee that every input can be tokenized safely. The check
is not a complete BASIC65 syntax validator. Invalid expressions or
lines exceeding these limits prevent tokenization.

## 10. Retro Font Support

BASIC65 Mode supports optional retro font switching.

The intended font is:

    C64 Pro Mono

The font must be installed separately on the development
computer. The PXLfont88665b files are not included in the current
release tree pending clarification of redistribution rights with
Retrofan and atomcode. They are not required by the retro font commands.

To toggle between the retro font and the original
buffer font:

    M-x basic65-toggle-buffer-font

The font setting applies to the current buffer.

This feature is optional and does not affect
program execution or tokenization.

## 11. Features Inherited from basic-mode

BASIC65 Mode extends basic-mode rather than
replacing it.

Many editing and formatting functions provided
by basic-mode remain available.

### 11.1 Editing Commands

| Command | Description |
|---------|-------------|
| indent-for-tab-command | Indent BASIC code |
| basic-format-code | Format BASIC source |
| basic-renumber | Renumber BASIC lines |

`M-.` can be used for identifier lookup as
provided by basic-mode.

### 11.2 Customization Variables

| Variable | Description |
|----------|-------------|
| basic-indent-offset | Indentation of code blocks |
| basic-delete-trailing-whitespace | Remove trailing whitespace |
| delete-trailing-lines | Remove trailing empty lines |
| basic-line-number-cols | Columns reserved for line numbers |
| basic-auto-number | Automatic line numbering in basic-mode |
| basic-renumber-increment | Line number increment |
| basic-renumber-unnumbered-lines | Include unnumbered lines |
| basic-syntax-highlighting-require-separator | Require keyword separators |

Note that BASIC65 Mode overrides the default
RETURN binding of basic-mode.

Consequently, `basic-auto-number` does not control
the behavior of RETURN while BASIC65 Mode is active.

## 12. Keyboard Shortcut Reference

| Shortcut | Description |
|----------|-------------|
| C-c C-x | Run program in Xemu |
| C-c C-k | Terminate managed Xemu session |
| C-c m | Run program on physical MEGA65 |
| C-c C-r | Renumber BASIC lines |
| C-c C-f | Format BASIC source code |
| RET | Insert newline without indentation |
| : | Electric colon inherited from basic-mode |
| { | PETSCII insertion inside a string |
| M-. | Identifier lookup |
| C-x C-s | Save source file |

## 13. Command Reference

| Command | Description |
|---------|-------------|
| basic65-setup | Activate BASIC65 editing |
| basic65-mode | Toggle BASIC65 minor mode |
| basic65-run-in-xemu | Execute program in Xemu |
| basic65-kill-xemu | Terminate managed Xemu session |
| basic65-run-on-mega65 | Execute program on physical MEGA65 |
| basic65-view-prg | Inspect existing PRG file |
| basic65-petscii-insert-code | Insert PETSCII control code |
| basic65-toggle-buffer-font | Toggle retro font |
| basic65-buffer-font-retro | Activate retro font |
| basic65-char-info-at-point | Inspect Unicode character |
| basic65-show-unicode-pua-range | Display PUA characters |

## 14. Troubleshooting

### 14.1 petcat Not Found

Verify the installation:

```bash
which petcat
```

If necessary, configure its absolute path:

```elisp
(setq basic65-petcat-command "/path/to/petcat")
```

### 14.2 Xemu Does Not Start

Verify that the emulator is available:

```bash
which xmega65
```

Check the Emacs process output buffer:

    *basic65-xemu*

Also check:

    *petcat-output*

### 14.3 etherload Not Found

Verify the installation:

```bash
which etherload
```

Configure its location if necessary:

```elisp
(setq basic65-etherload-command "/path/to/etherload")
```

### 14.4 MEGA65 Cannot Be Discovered

Execute:

```bash
etherload --discover
```

Check the Ethernet connection, Ethernet loading
configuration, IPv6 connectivity and firewall settings.

Verify that the development computer and MEGA65
can communicate on the local network.

### 14.5 Program Does Not Run on the MEGA65

Inspect the following Emacs buffers:

    *petcat-output*
    *basic65-etherload*

Test the tokenization and transfer manually:

```bash
petcat -w65 -o hello.prg -- hello.bas
etherload -r hello.prg
```

This helps determine whether the problem is related
to tokenization, network communication or Emacs
integration.

### 14.6 Unexpected Uppercase or Lowercase Characters

Automatic lowercase conversion applies to newly
inserted text outside string literals.

Existing source code is not automatically converted
in its entirety when opening a file.

String literals preserve their original case.

### 14.7 Retro Font Is Not Displayed

Make sure that C64 Pro Mono is installed and
available to Emacs.

Retro font support is independent of BASIC65
tokenization and program execution.

### 14.8 Source Validation or Execution Errors

If Emacs reports an invalid PETSCII expression, check the expression
against [PETSCII Reference](PETSCII.md). If a line exceeds a preflight
limit, shorten it or split it into valid BASIC lines where possible.

An `Executable not found` message indicates that the configured tool
could not be located by Emacs. Check the executable path in section 4.1.

For non-zero execution exit codes, inspect the relevant process buffer
and `*Messages*`. Tokenization diagnostics are available in
`*petcat-output*`.

## 15. Known Limitations

- Source validation uses conservative preflight limits and does not
  guarantee successful or safe tokenization of every possible input.
- PETSCII repetition support is a subset of petcat syntax.
- Temporary files may remain after an abrupt shutdown.
- Redistribution rights for PXLfont88665b remain to be clarified.
- Automatic line numbering on RETURN is disabled.
- The minimum supported Emacs version requires
  further verification.

## 16. Version History

### Version 0.3 – December 2026

- Added physical MEGA65 support using etherload.
- Added configurable etherload executable path.
- Added direct hardware execution using C-c m.
- Improved automatic lowercase conversion.
- Improved handling of pasted source code.
- Preserved character case inside string literals.
- Disabled automatic indentation on RETURN.
- Removed obsolete lowercase functions.
- Removed redundant editing hooks.
- Removed empty lines before tokenization.
- Added automatic cleanup of temporary BASIC files.
- Improved tokenization error handling for both target systems.
- Added automatic cleanup of temporary PRG files.
- Added external executable availability checks and process error reporting.
- Added PETSCII validation, repetition syntax and completion improvements.
- Added conservative expanded line length validation.
- Added generated PETSCII tables, reference documentation and compatibility tests.
- Added a PETSCII demonstration program and additional BASIC65 examples.
- Changed the project license to GPL-3.0-or-later and preserved VICE contributor credits.
- Excluded PXLfont88665b files pending clarification of redistribution rights.
- Updated README and user manual.

## 17. Resources

- MEGA65: https://mega65.org/
- BASIC65 Mode: https://github.com/prake71/basic65-mode
- BASIC Mode: https://github.com/dykstrom/basic-mode
- Xemu: https://github.com/xemu-project/xemu
- VICE: https://vice-emu.sourceforge.io/
- MEGA65 Tools: https://github.com/MEGA65/mega65-tools

Recommended articles by Dan Sanderson:

- https://dansanderson.com/mega65/back-to-basics/
- https://dansanderson.com/mega65/cross-development/

## 18. AI-Assisted Development

This project is developed by a human with the
assistance of artificial intelligence, primarily
OpenAI's ChatGPT.

AI is used for software development, code review,
refactoring, troubleshooting and documentation.

The project's vision, design decisions and development
direction remain with the author.

The development workflow includes practical testing
in Xemu and on physical MEGA65 hardware.

The author remains responsible for the published
code and documentation.

## License

Starting with version 0.3, BASIC65 Mode is licensed under the
GNU General Public License, version 3 or any later version
(GPL-3.0-or-later).

Previous versions were released under the MIT License.
The original MIT license is preserved in `LICENSES/MIT.txt`.

The license change allows the integration of PETSCII control
code tables derived from the VICE petcat source code.

See [LICENSE](LICENSE) for the full license text.

## 19. Author

Peter Rake

https://github.com/prake71/basic65-mode
