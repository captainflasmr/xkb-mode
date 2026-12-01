;;; xkb-mode.el --- Major mode for editing X Keyboard Extension (XKB) files  -*- lexical-binding: t; -*-
;;
;; Author: James Dyer <captainflasmr@gmail.com>
;; Version: 0.3.0
;; Package-Requires: ((emacs "25.1"))
;; Keywords: convenience
;; URL: https://github.com/captainflasmr/xkb-mode
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
;;
;;; Commentary:
;; xkb-mode provides syntax highlighting and other editing features
;; for working with XKB files.
;;

;;; Code:

(require 'regexp-opt)

(defgroup xkb nil
  "Major mode for editing XKB files."
  :group 'languages
  :prefix "xkb-")

(defcustom xkb-indent-offset 4
  "Number of spaces per indentation level in `xkb-mode'."
  :type 'integer
  :safe #'natnump
  :group 'xkb)

(defvar xkb-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?# "< b" table)
    (modify-syntax-entry ?/ ". 12b" table)
    (modify-syntax-entry ?\n "> b" table)
    table)
  "Syntax table for `xkb-mode'.")

(defun xkb-indent-line ()
  "Indent current line as XKB code."
  (interactive)
  (let* ((closing (save-excursion
                    (beginning-of-line)
                    (looking-at "[ \t]*[]})]")))
         (depth (save-excursion
                  (beginning-of-line)
                  (car (syntax-ppss))))
         (indent (* xkb-indent-offset
                    (max 0 (if closing (1- depth) depth)))))
    (save-excursion
      (indent-line-to indent))
    (when (< (current-column) indent)
      (back-to-indentation))))

;;;###autoload
(define-derived-mode xkb-mode prog-mode "XKB"
  "Major mode for editing XKB keyboard layout files."
  ;; Syntax highlighting
  (setq-local font-lock-defaults
    `((
        ;; Comments
        ("\\(\\(#\\|//\\).*\\)" . font-lock-comment-face)
        ;; Keywords and Sections
        (,(regexp-opt '("xkb_keycodes" "xkb_keymap" "xkb_types" "xkb_compatibility" "xkb_symbols" "xkb_geometry"
                         "useModMapMods" "virtual_modifiers" "type" "interpret" "action" "include" "name" "group"
                         "indicator" "modifiers" "map" "level_name" "alias" "key" "modifier_map"
                         "virtualModifier" "preserve" "repeat" "symbols" "virtual" "section")
            'words)
          . font-lock-keyword-face)
        ;; Function names and important identifiers
        (,(regexp-opt '("AnyOf" "AllOf" "NoneOf" "AnyOfOrNone" "LatchMods" "LockMods" "SetMods"
                         "LatchGroup" "LockGroup" "SetGroup" "MovePtr" "PtrBtn" "LockPtrBtn"
                         "SetPtrDflt" "ISO_Lock" "ISO_Level2_Latch" "ISO_Level3_Shift" "ISO_Level3_Latch"
                         "ISO_Level3_Lock" "ISO_Level5_Shift" "ISO_Level5_Latch" "ISO_Level5_Lock"
                         "SetControls" "LockControls" "ActionMessage" "RedirectKey" "DeviceBtn" "LockDeviceBtn"
                         "AccessX" "Terminate" "SwitchScreen" "SetModMap" "SetExplicit" "ModMap" "VirtualMods"
                         "Interpret" "SymInterp" "vmods" "type" "key" "overlay1" "overlay2"
                         "outline" "solid" "text" "row" "keys" "keyType")
            'words)
          . font-lock-function-name-face)
        ;; Pattern to match type declarations like 'type= "FOUR_LEVEL"'
        ("\\<type\\s-*=\\s-*\"\\([^\"]*\\)\"" 1 font-lock-type-face)
        ;; Pattern to highlight the symbols specification, capturing the property name and its list value
        ("\\<symbols\\[Group[[:digit:]]+\\]\\s-*=\\s-*\\[\\(\\s-*[[:alnum:][:space:],_]+\\s-*\\)\\]" 1 font-lock-constant-face)
        ;; Modifiers and constants
        (,(concat
            "\\<\\("
            "Group[[:digit:]]*\\|"
            "ISO_\\w+*\\|"
            "KP_\\w+*\\|"
            "Hyper_\\w*\\|"
            "Control_\\w*\\|"
            "XF86[_[a-zA-Z0-9]*\\|"
            "Meta_\\w*\\|"
            "[0-9]+\\|"
            "Alt_\\w*\\|"
            "Shift_\\w*\\|"
            "Super_\\w*\\"
            ")\\>"
            "\\|"
            (regexp-opt '("Shift" "Lock" "Control" "Mod1" "Mod2" "Mod3" "Mod4" "Mod5"
                           "plusminus" "Pause" "Break" "Menu" "Cancel" "Multi_key"
                           "baseColor" "labelColor" "xfont " "description" "xfont"
                           "width" "height" "shape" "top" "left" "priority" "onColor" "offColor" "XFont"
                           "Redo" "SunProps" "Undo" "SunFront" "Find" "Help"
                           "parenright" "parenleft" "NoSymbol"
                           "Print" "Sys_Req" "Linefeed" "Home" "Up" "Prior"
                           "Left" "Right" "End" "Down" "Next" "Insert" "Delete"
                           "NumLock" "CapsLock" "ScrollLock" "ShiftLock"
                           "Num_Lock" "Caps_Lock" "Scroll_Lock" "space")
              'words))
          . font-lock-constant-face)
        ;; Special strings and constants
        ("\\(\"[^\"]+\"\\)" . font-lock-string-face)
        ;; Key names (e.g., <ESC>, <AE01>, etc.), potentially a large range so kept broad
        (,(concat
            "\\<\\("
            "\\<[<>A-Za-z0-9]+\\>\\|"
            "symbols\\|"
            "type\\"
            ")\\>")
          . font-lock-variable-name-face))))
  ;; Comments
  (setq-local comment-start "//")
  (setq-local comment-start-skip "\\(?://+\\|#+\\)[ \t]*")
  (setq-local comment-end "")
  ;; Indentation
  (setq-local indent-tabs-mode nil)
  (setq-local indent-line-function #'xkb-indent-line)
  ;; Key bindings
  ;; Here we could add key bindings specific to XKB editing if necessary
  )

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.xkb\\'" . xkb-mode))

;; Most XKB files on a system (for example /usr/share/X11/xkb/symbols/*)
;; do not have a .xkb extension, so detect them from their contents too.
;;;###autoload
(add-to-list 'magic-mode-alist
             (cons (concat "\\`\\(?:"
                           "[ \t]*\\(?:#\\|//\\).*\n\\|"
                           "[ \t]*\n\\|"
                           "[ \t]*\\(?:default\\|partial\\|hidden\\)[^\n]*\n"
                           "\\)*[ \t]*xkb_"
                           "\\(?:keycodes\\|keymap\\|types\\|compatibility\\|symbols\\|geometry\\)\\_>")
                   #'xkb-mode))

(provide 'xkb-mode)

;;; xkb-mode.el ends here
