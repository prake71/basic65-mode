;;; basic65-mode.el --- BASIC65 cross-development for MEGA65 -*- lexical-binding: t; -*-

;; Author: Peter Rake <prake71@gmail.com>
;; Version: 0.3
;; Keywords: languages, basic, mega65
;; Package-Requires: ((emacs "25.1") (basic-mode "1.0"))
;; URL: https://github.com/prake71/basic65-mode

;;
;; Copyright (C) 2025-2026 Peter Rake
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License
;; as published by the Free Software Foundation, either version 3
;; of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
;; See the GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.
;; If not, see <https://www.gnu.org/licenses/>.
;;
;; Previous versions were released under the MIT License.
;; The original license is preserved in LICENSES/MIT.txt.

;;; Commentary:

;; BASIC65-mode is an Emacs minor mode extending `basic-mode`
;; into a cross-development environment for MEGA65 BASIC65.
;;
;; It allows BASIC65 programs to be edited, tokenized and executed
;; directly from Emacs, using either the Xemu emulator or a
;; physical MEGA65 connected via Ethernet.
;;
;; Features:
;;
;; - Extended BASIC65 syntax highlighting
;; - Automatic lowercase conversion outside string literals
;; - PETSCII control code insertion and completion
;; - PETSCII Unicode conversion
;; - Optional retro font using C64 Pro Mono
;; - BASIC65 tokenization using VICE petcat
;; - Automatic removal of blank lines during PRG export
;; - Automatic cleanup of temporary BASIC source files
;; - Direct execution in the Xemu MEGA65 emulator
;; - Direct execution on a physical MEGA65 using etherload
;; - Classic BASIC editing without automatic indentation
;; - Automatic mode activation for .bas and .bas65 files
;;
;; Key bindings:
;;
;;   C-c C-x   Run program in Xemu
;;   C-c C-k   Terminate the running Xemu session
;;   C-c m     Run program on a physical MEGA65
;;   RET       Insert a newline without indentation
;;   {         Insert PETSCII control code inside a string
;;
;; External tools:
;;
;; - petcat    BASIC65 tokenization
;; - xmega65   MEGA65 emulation (optional)
;; - etherload Ethernet transfer to physical MEGA65 (optional)
;;
;; The paths to these tools can be configured using the
;; corresponding customization variables.
;;
;; Based on basic-mode by Johann Dykstrom:
;; https://github.com/dykstrom/basic-mode


;;; History:

;; 2025-09-14
;; - Initial development based on basic-mode.
;; - Added BASIC65-specific keywords and syntax highlighting.
;; - Implemented automatic lowercase editing.
;; - Integrated petcat for BASIC65 tokenization.
;; - Integrated Xemu for program execution.
;;
;; 2025-09-16
;; - Added detection of running Xemu processes.
;; - Added termination of Xemu sessions from within Emacs.
;;
;; Subsequent development:
;; - Added PETSCII control code insertion and completion.
;; - Added PETSCII Unicode conversion.
;; - Added optional retro font switching.
;; - Added BASIC65 example programs.
;; - Created initial user documentation.
;;
;; 2026-11-26 - Version 0.3
;; - Added Ethernet transfer to physical MEGA65 using etherload.
;; - Added customizable etherload executable path.
;; - Added keyboard shortcut for execution on physical hardware.
;; - Added tokenization error handling for hardware execution.
;; - Improved classic BASIC editing behavior.
;; - Disabled automatic indentation when pressing RET.
;; - Fixed automatic lowercase conversion.
;; - Preserved uppercase characters inside string literals.
;; - Added lowercase conversion for pasted text.
;; - Consolidated lowercase handling into a single function.
;; - Removed obsolete lowercase functions and redundant hooks.
;; - Removed blank lines before BASIC65 tokenization.
;; - Added automatic cleanup of temporary BASIC source files.
;; - Replaced when-let with when-let* in Xemu process handling.
;; - Added BASIC65 sound example.
;; - Corrected Git ignore patterns for temporary Emacs files.
;; - Changed project license from MIT to GPL-3.0-or-later

;;; TODO:

;; - Improve petcat output and status reporting.
;; - Improve error handling for Xemu execution.
;; - Clean up temporary PRG files after execution.
;; - Review compatibility with different Emacs versions.


;;; Code:
(require 'basic-mode)
(require 'basic65-petscii)

;; ------------------------------
;; defcustom
;; ------------------------------
(defcustom basic65-petcat-command "petcat"
  "Path to the petcat utility."
  :type 'string
  :group 'basic65)

(defcustom basic65-xemu-command "xmega65"
  "Path to the xemu MEGA65 executable."
  :type 'string
  :group 'basic65)

(defcustom basic65-etherload-command "etherload"
  "Path to the MEGA65 Ethernet loading tool."
  :type 'string
  :group 'basic65)

;; ------------------------------
;; defvar
;; ------------------------------
(defvar-local retro-font-active nil
  "Flag variable for retro font active or not (nil).")

(defvar-local basic65-in-string nil
  "non-nil if point is currently inside a string.")

(defun basic65-update-in-string-flag ()
  "update `basic65-in-string` based on current syntax state."
  (setq basic65-in-string (nth 3 (syntax-ppss))))


;; ------------------------------
;; Lowercase enforcement
;; ------------------------------
(defun basic65-downcase-region-unless-in-string (beg end _len)
  "Downcase inserted text outside string literals."
  (save-excursion
    (goto-char beg)
    (while (< (point) end)
      (unless (nth 3 (syntax-ppss))
        (let ((c (char-after)))
          (when (and c (>= c ?A) (<= c ?Z))
            (downcase-region (point) (1+ (point))))))
      (forward-char 1))))


;; ------------------------------
;; Keywords
;; ------------------------------

(defconst basic65-extra-keywords
  '("end" "for" "next" "data" "input#" "input" "dim" "read" "let" "goto"
    "run" "if" "restore" "gosub" "return" "rem" "stop" "on" "wait" "load"
    "save" "verify" "def" "poke" "print#" "print" "cont" "list" "clr"
    "cmd" "sys" "open" "close" "get" "new" "tab(" "to" "fn" "spc(" "then"
    "not" "step" "+" "-" "*" "/" "^" "and" "or" ">" "=<" "sgn" "int" "abs"
    "usr" "fre" "pos" "sqr" "rnd" "log" "exp" "cos" "sin" "tan" "atn"
    "peek" "len" "str$" "val" "asc" "chr$" "left$" "right$" "mid$" "go"
    "rgraphic" "rcolor" "joy" "rpen" "dec" "hex$" "err$" "instr" "else"
    "resume" "trap" "tron" "troff" "sound" "vol" "auto" "pudef" "graphic"
    "paint" "char" "box" "circle" "paste" "cut" "line" "merge" "color"
    "scnclr" "xor" "help" "do" "loop" "exit" "dir" "dsave" "dload"
    "header" "scratch" "collect" "copy" "rename" "backup" "delete"
    "renumberkey" "monitor" "using" "until" "while" "~" "pot" "bump"
    "lpen" "rsppos" "rsprite" "rspcolor" "log10" "rwindow" "pointer" "mod"
    "pixel" "rpalette" "rspeed" "rplay" "wpeek" "bank" "filter" "play"
    "tempo" "movspr" "sprite" "sprcolor" "rreg" "envelope" "sleep"
    "catalog" "dopen" "append" "dclose" "bsave" "bload" "record" "concat"
    "dverify" "dclear" "sprsav" "collision" "begin" "bend" "window" "boot"
    "fread#" "wpoke" "fwrite#" "dma" "edma" "mem" "off" "fast" "speed"
    "type" "bverify" "ectory" "erase" "find" "change" "set" "screen"
    "polygon" "ellipse" "viewport" "gcopy" "pen" "palette" "dmode" "dpat"
    "format" "genlock" "foreground" "background" "border" "highlight"
    "mouse" "rmouse" "disk" "cursor" "rcursor" "loadiff" "saveiff" "edit"
    "font" "fgoto" "fgosub" "mount" "freezer" "chdir" "dot" "info" "bit"
    "unlock" "lock" "mkdir" "<<" ">>" "vsync")
  "Additional BASIC65 keywords not present in C64 BASIC V2.")

(defconst basic65-extra-font-lock-keywords
  `((,(regexp-opt basic65-extra-keywords 'words) . font-lock-keyword-face)))

(defun petscii-replace-unicode-region (beg end)
  "Interaktiv: Ersetze bekannte PETSCII-Unicode-Zeichen im markierten Bereich
oder im gesamten Buffer durch ihre {tags}.

Wenn eine Region aktiv ist, wird nur diese konvertiert.
Sonst wird der gesamte Buffer verarbeitet."
  (interactive "r")
  (let ((petscii-map
         '(("\U0000EFD0" . "{up}")
           ("\U0000EFD1" . "{down}")
           ("\U0000EFD2" . "{left}")
           ("\U0000EFD3" . "{right}")
           ("\U0000EFD4" . "{home}")
           ("\U0000EFD5" . "{clr}")
           ("\U0000EFD6" . "{inst}")
           ("\U0000EFD7" . "{del}")
           ("\U0000EFD8" . "{return}")
           ("\U0000EFD9" . "{stop}")
           ("\U0000EFDA" . "{runstop}")
           ("\U0000EFDB" . "{restore}")
           ("\U0000EFDC" . "{esc}")
           ("\U0000EFDD" . "{f1}")
           ("\U0000EFDE" . "{f3}")
           ("\U0000EFDF" . "{f5}")
           ("\U0000EFE0" . "{f7}")
           ("\U0000EFE1" . "{f2}")
           ("\U0000EFE2" . "{f4}")
           ("\U0000EFE3" . "{f6}")
           ("\U0000EFE4" . "{f8}")
           ("\U0000EFE5" . "{shift}")
           ("\U0000EFE6" . "{ctrl}")
           ("\U0000EFE7" . "{commodore}")
           ("\U0000EFE8" . "{run}")
           ("\U0000EFE9" . "{crsr-up}")
           ("\U0000EFEA" . "{crsr-down}")
           ("\U0000EFEB" . "{crsr-left}")
           ("\U0000EFEC" . "{crsr-right}")
           ("\U0000EFED" . "{help}")
           ("\U0000EFEE" . "{no-scroll}")
           ("\U0000EFEF" . "{graph}")
           ("\U0000EFF0" . "{rvs-on}")
           ("\U0000EFF1" . "{rvs-off}")
           ("\U0000EFF2" . "{black}")
           ("\U0000EFF3" . "{white}")
           ("\U0000EFF4" . "{red}")
           ("\U0000EFF5" . "{cyan}")
           ("\U0000EFF6" . "{purple}")
           ("\U0000EFF7" . "{green}")
           ("\U0000EFF8" . "{blue}")
           ("\U0000EFF9" . "{yellow}")
           ("\U0000EFFA" . "{orange}")
           ("\U0000EFFB" . "{brown}")
           ("\U0000EFFC" . "{pink}")
           ("\U0000EFFD" . "{dark-gray}")
           ("\U0000EFFE" . "{gray}")
           ("\U0000EFFF" . "{light-green}")
	   ("\U0000EF92" . "{rvof}")
	   ("\U0000EF85" . "{wht}")
	   ("\U0000EF60" . "{$a0}")
	   )))
    (save-excursion
      (save-restriction
        (if (use-region-p)
            (narrow-to-region beg end)
          (widen))
        (goto-char (point-min))
        (dolist (entry petscii-map)
          (goto-char (point-min))
          (while (search-forward (car entry) nil t)
            (replace-match (cdr entry) t t)))))))


;; ------------------------------
;; PETSCII completion
;; ------------------------------
(defvar basic65-petcat-table
  (let (entries)
    (dolist (entry basic65-petscii-data)
      (let* ((code (car entry))
             (names (cadr entry))
             (hex (format "$%02x" code))
             (decimal (number-to-string code)))
        (dolist (name (append names (list hex decimal)))
          (push (cons name (format "{%s}" name))
                entries))))
    (nreverse entries))
  "Mapping of PETSCII names to petcat control codes.")


(defun basic65-complete-petcat ()
  "Completion for PETSCII control codes inside {...}."
  (let* ((bounds (bounds-of-thing-at-point 'symbol))
         (start (car bounds))
         (end   (cdr bounds)))
    (when (and bounds
               (save-excursion
                 (goto-char start)
                 (looking-back "{\\([^}]*\\)" (line-beginning-position))))
      (list start end
            (mapcar #'cdr basic65-petcat-table)
            :exclusive 'no))))


;; ------------------------------
;; Run in xemu
;; ------------------------------
(defun basic65--require-executable (command)
  "Return the executable path for COMMAND or signal an error."
  (or (executable-find command)
      (user-error "Executable not found: %s" command)))

(defun basic65--buffer-to-prg (output-file)
  "Convert current buffer to a PRG file using petcat.
Signal an error if tokenization fails."
  (let ((petcat (basic65--require-executable basic65-petcat-command))
      (tmp-src (make-temp-file "basic65-" nil ".bas"))
        (source (buffer-substring-no-properties
                 (point-min) point-max)))
        (output-buffer (get-buffer-create "*petcat-output*")))
    (unwind-protect
        (progn
          (with-current-buffer output-buffer
            (let ((inhibit-read-only t))
              (erase-buffer)))

	  (with-temp-buffer
	    (insert source)
	    (goto-char (point-min))
	    (flush-lines "^[ \t\r]*$")
	    (basic65--validate-source)
	    (let ((coding-system-for-write 'utf-8-unix))
	      (write-region (point-min) (point-max) tmp-src)))

          (let ((status
		 (call-process petcat
                               nil output-buffer nil
                               "-v" "-ic" "-w65"
                               "-o" output-file "--" tmp-src)))
            (unless (eq status 0)
              (display-buffer output-buffer)
              (user-error "PETCAT tokenization failed: %s" status))
            status))
      (delete-file tmp-src))))

(defun basic65--delete-temp-prg (prg-file)
  "Delete a temporary PRG file if it exists."
  (when (and prg-file (file-exists-p prg-file))
    (delete-file prg-file)))

(defun basic65--process-sentinel (process event)
  "Clean up temporary PRG files and report process errors."
  (when (memq (process-status process) '(exit signal failed))
    (basic65--delete-temp-prg
     (process-get process 'basic65-prg-file)))

  (internal-default-process-sentinel process event)

  (when (and (eq (process-status process) 'exit)
             (/= (process-exit-status process) 0))
    (when-let* ((buffer (process-buffer process)))
      (display-buffer buffer))
    (message "%s failed (exit code %d)"
             (process-name process)
             (process-exit-status process))))

(defun basic65-run-in-xemu ()
  "Export the current buffer to a PRG and run it in Xemu."
  (interactive)
  (let ((xemu (basic65--require-executable basic65-xemu-command))
	(prg-file (make-temp-file "basic65-" nil ".prg"))
	(process nil))
    (unwind-protect
        (progn
          (basic65--buffer-to-prg prg-file)

          (when-let* ((old (get-process "basic65-xemu")))
            (delete-process old))

          (message "Running %s in Xemu..." prg-file)

          (setq process
                (start-process "basic65-xemu"
                               "*basic65-xemu*"
                               xemu-command
                               "-prg" prg-file))

          (process-put process 'basic65-prg-file prg-file)
          (set-process-sentinel
           process #'basic65--process-sentinel))

      (unless process
        (basic65--delete-temp-prg prg-file)))))

(defun basic65-run-on-mega65 ()
  "Export the current buffer to a PRG and run it on a physical MEGA65."
  (interactive)
(let ((etherload (basic65--require-executable basic65-etherload-command))
      (prg-file (make-temp-file "basic65-" nil ".prg"))
      (process nil))

    (unwind-protect
        (progn
          (basic65--buffer-to-prg prg-file)

          (message "Running %s on MEGA65..." prg-file)

          (setq process
                (start-process "basic65-etherload"
                               "*basic65-etherload*"
                               etherload
                               "-r" prg-file))

          (process-put process 'basic65-prg-file prg-file)
          (set-process-sentinel
           process #'basic65--process-sentinel))

      (unless process
        (basic65--delete-temp-prg prg-file)))))


(defun basic65-view-prg ()
  "Öffnet die PRG-Datei des aktuellen BASIC65-Programms im hexl-mode, ohne sie neu zu erzeugen."
  (interactive)
  (let ((prg-file (concat (file-name-sans-extension (buffer-file-name)) ".prg")))
    (if (file-exists-p prg-file)
        (progn
          (find-file-other-window prg-file)
          (hexl-mode))
      (message "PRG-Datei nicht gefunden: %s" prg-file))))



(defun basic65-kill-xemu ()
  "Kill the running xemu process started by `basic65-run-in-xemu`."
  (interactive)
  (let ((proc (get-process "basic65-xemu")))
    (if proc
        (progn
          (delete-process proc)
          (message "Killed xemu process."))
      (message "No xemu process running."))))


;; ------------------------------
;; Minor mode definition
;; ------------------------------
(defvar basic65-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-x") #'basic65-run-in-xemu)  ;; Run in xemu
    (define-key map (kbd "C-c C-k") #'basic65-kill-xemu)    ;; Kill xemu
    (define-key map (kbd "C-c m") #'basic65-run-on-mega65) ;; Run on real Mega65
    (define-key map (kbd "RET") #'newline)
    map)
  "Keymap for `basic65-mode`.")


(define-minor-mode basic65-mode
  "Minor mode for editing MEGA65 BASIC code on top of `basic-mode`."
  :lighter " BASIC65"
  :keymap basic65-mode-map
  (if basic65-mode
      (progn
        (electric-indent-local-mode -1)
        (add-hook 'after-change-functions
                  #'basic65-downcase-region-unless-in-string nil t)
        (font-lock-add-keywords nil basic65-extra-font-lock-keywords)
        (add-hook 'completion-at-point-functions
                  #'basic65-complete-petcat nil t)
        (message "BASIC65 mode enabled"))
    (remove-hook 'after-change-functions
                 #'basic65-downcase-region-unless-in-string t)
    (electric-indent-local-mode 0)
    (font-lock-remove-keywords nil basic65-extra-font-lock-keywords)
    (remove-hook 'completion-at-point-functions
                 #'basic65-complete-petcat t)
    (message "BASIC65 mode disabled")))

;; ==============================
;; Corfu Setup (Inline Completion)
;; ==============================
(use-package corfu
  :ensure t
  :init
  (global-corfu-mode))

;; ------------------------------
;; Helper command
;; ------------------------------

(defun basic65-setup ()
  "Start a buffer in BASIC mode with BASIC65 extensions."
  (interactive)
  (basic-mode)
  (basic65-mode 1)
  (font-lock-fontify-buffer))  ;; refresh highlighting

(defun basic65-buffer-font-retro ()
  "Set C64 Mono font for current buffer."
  (interactive)
  (face-remap-add-relative 'default :family "C64 Pro Mono" :height 120))

(defun basic65-toggle-buffer-font ()
  "Schaltet zwischen Retro-Font und ursprünglichem Font im aktuellen Buffer um."
  (interactive)
  (if retro-font-active
      ;; Font zurücksetzen
      (progn
        (face-remap-remove-relative retro-font-active)
        (setq retro-font-active nil)
        (when buffer-font-original
          (face-remap-add-relative 'default
                                   :family (plist-get buffer-font-original :family)
                                   :height (plist-get buffer-font-original :height)))
        (message "Ursprünglicher Font wiederhergestellt."))
    ;; Font setzen und Original speichern
    (setq buffer-font-original
          (list :family (face-attribute 'default :family)
                :height (face-attribute 'default :height)))
    (setq retro-font-active
          (face-remap-add-relative 'default :family "C64 Pro Mono" :height 90))
    (message "Retro-Font aktiviert.")))

;; (defun basic65-petscii-insert-code ()
;;   "Zeigt eine Auswahl von PETSCII-Codes und fügt das entsprechende Zeichen ein."
;;   (interactive)
;;   (let* ((choice (completing-read "PETSCII: " (mapcar #'car basic65-petcat-table)))
;;          (code (cdr (assoc choice basic65-petcat-table))))
;;     (insert code)))

(defun basic65-petscii-valid-p (input)
  "Return non-nil if INPUT is a valid PETSCII expression."
  (let* ((case-fold-search t)
         (names (mapcar #'car basic65-petcat-table))
         (code input))

    ;; Remove optional surrounding braces.
    (when (string-match "\\`{\\(.*\\)}\\'" code)
      (setq code (match-string 1 code)))

    (cond
     ;; Single PETSCII code.
     ((member-ignore-case code names)
      t)

     ;; Repetition prefix: 10 space or 10space.
     ((string-match "\\`\\([0-9]+\\) ?\\([^0-9].*\\)\\'" code)
      (let ((count (string-to-number (match-string 1 code)))
            (name (match-string 2 code)))
        (and (<= 1 count 255)
             (member-ignore-case name names)
             t)))

     ;; Repetition suffix: space*10.
     ((string-match "\\`\\([^0-9].*\\)\\*\\([0-9]+\\)\\'" code)
      (let ((name (match-string 1 code))
            (count (string-to-number (match-string 2 code))))
        (and (<= 1 count 255)
             (member-ignore-case name names)
             t)))
     (t nil))))

(defun basic65-petscii-expanded-length (input)
  "Return the expanded byte length of a valid PETSCII expression."
  (let ((code input))

    (when (string-match "\\`{\\(.*\\)}\\'" code)
      (setq code (match-string 1 code)))

    (unless (basic65-petscii-valid-p code)
      (user-error "Invalid PETSCII expression: %s" input))

    (cond
     ;; Single PETSCII code, including decimal notation.
     ((assoc-string code basic65-petcat-table t)
      1)

     ;; Repetition prefix.
     ((string-match "\\`\\([0-9]+\\) ?[^0-9].*\\'" code)
      (string-to-number (match-string 1 code)))

     ;; Repetition suffix.
     ((string-match "\\*\\([0-9]+\\)\\'" code)
      (string-to-number (match-string 1 code)))

     (t
      (user-error "Invalid PETSCII expression: %s" input)))))

(defun basic65--expanded-line-length (line)
  "Estimate an upper bound for the tokenized length of LINE."
  (let ((pos 0)
        (length-bytes 0)
        (in-string nil))

    (while (< pos (length line))
      (let ((char (aref line pos)))
        (cond
         ;; Track BASIC string boundaries.
         ((eq char ?\")
          (setq in-string (not in-string))
          (cl-incf length-bytes)
          (cl-incf pos))

         ;; Expand PETSCII expressions inside strings.
         ((and in-string (eq char ?{))
          (let ((end (string-match "}" line (1+ pos))))
            (unless end
              (user-error "Unclosed PETSCII expression"))
            (cl-incf
             length-bytes
             (basic65-petscii-expanded-length
              (substring line (1+ pos) end)))
            (setq pos (1+ end))))

         ;; Count ordinary source bytes.
         (t
          (cl-incf length-bytes
                   (string-bytes (char-to-string char)))
          (cl-incf pos)))))

    length-bytes))


(defun basic65--validate-source ()
  "Check BASIC source lines before tokenization."
  (save-excursion
    (goto-char (point-min))

    (while (not (eobp))
      (let* ((line (buffer-substring-no-properties
                    (line-beginning-position)
                    (line-end-position)))
             (line-number
              (if (string-match "\\`[ \t]*\\([0-9]+\\)" line)
                  (match-string 1 line)
                (number-to-string
                 (line-number-at-pos))))
             (expanded-length
              (basic65--expanded-line-length line)))

        (when (> (string-bytes line) 2046)
          (user-error
           "BASIC line %s: source line exceeds 2046 bytes"
           line-number))

        (when (> expanded-length 250)
          (user-error
           "BASIC line %s: expanded length %d exceeds 250 bytes"
           line-number expanded-length)))
      (forward-line 1)))
  t)

(defun basic65-petscii-completion-table (input)
  "Return PETSCII candidates supporting repetition syntax."
  (let ((names (mapcar #'car basic65-petcat-table)))
    (cond
     ;; Repetition suffix: space*10.
     ((string-match "\\`[^*]+\\(\\*[0-9]*\\)\\'" input)
      (let ((suffix (match-string 1 input)))
        (mapcar
         (lambda (name)
           (concat name suffix))
         names)))

     ;; Repetition prefix: 10 space or 10space.
     ((string-match "\\`\\([0-9]+ ?\\)" input)
      (let ((prefix (match-string 1 input)))
        (append names
                (mapcar
                 (lambda (name)
                   (concat prefix name))
                 names))))

     ;; Single PETSCII code.
     (t names))))

(defun basic65-petscii-insert-code ()
  "Insert a validated PETSCII code with optional repetition."
  (interactive)
  (let* ((completion-ignore-case t)
         (input (completing-read
                 "PETSCII: "
                 (completion-table-dynamic
                  #'basic65-petscii-completion-table)
                 nil nil nil nil "clr")))
    (cond
     ((string-empty-p input)
      nil)
     ((basic65-petscii-valid-p input)
      (insert
       (if (string-match-p "\\`{.*}\\'" input)
           input
         (format "{%s}" input))))
     (t
      (user-error "Invalid PETSCII code: %s" input)))))


(defun basic65-petscii-trigger ()
  "Fügt '{' ein und zeigt ggf. PETSCII-Auswahl, wenn innerhalb eines Strings."
  (interactive)
  (insert "{")
  (when (nth 3 (syntax-ppss)) ;; Prüft, ob Cursor innerhalb eines Strings ist
    (delete-char -1) ;; '{' wieder löschen
    (basic65-petscii-insert-code)))


(defun basic65-char-info-at-point ()
  "show unicode info for character at point."
  (interactive)
  (let* ((char (char-after))
         (name (get-char-code-property char 'name))
         (category (get-char-code-property char 'general-category)))
    (message "char: %s, name: %s, category: %s"
             (char-to-string char) name category)))

(defun basic65-show-unicode-pua-range ()
  "zeige unicode-zeichen von u+efa0 bis u+efde im aktuellen buffer."
  (interactive)
  (let ((start #xefa0)
        (end   #xefde))
    (with-current-buffer (get-buffer-create "*unicode pua range*")
      (erase-buffer)
      (dotimes (i (- end start))
        (let ((code (+ start i)))
          (insert (format "u+%04x: %c\n" code code))))
      (goto-char (point-min))
      (display-buffer (current-buffer)))))


;; (defun basic65-petscii-trigger ()
;;   "Prüft, ob '{' innerhalb eines Strings eingegeben wurde, und zeigt Auswahl."
;;   (interactive)
;;   (if (and (eq (char-before) ?\")
;;            (eq (char-after) ?{))
;;       (progn
;;         (delete-char 1) ;; '{' entfernen
;;         (basic65-petscii-insert-code))
;;     (insert "{")))

(define-key basic65-mode-map (kbd "{") #'basic65-petscii-trigger)



;;;###autoload
(add-to-list 'auto-mode-alist '("\\.bas65\\'" . basic65-setup))
(add-to-list 'auto-mode-alist '("\\.bas\\'"   . basic65-setup))




(provide 'basic65-mode)

;;; basic65-mode.el ends here
