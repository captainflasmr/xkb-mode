;;; xkb-mode-tests.el --- Tests for xkb-mode  -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for xkb-mode.

;;; Code:

(require 'ert)
(require 'xkb-mode)

(defun xkb-test--face-at (needle)
  "Return the face at the first occurrence of NEEDLE."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward needle nil t)
      (get-text-property (match-beginning 0) 'face))))

(defmacro xkb-test--with-font-lock (contents &rest body)
  "Insert CONTENTS, enable `xkb-mode', fontify, and evaluate BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,contents)
     (xkb-mode)
     (font-lock-set-defaults)
     (font-lock-fontify-region (point-min) (point-max))
     ,@body))

(ert-deftest xkb-mode-initializes-correctly ()
  "The mode should initialize as `xkb-mode', not `fundamental-mode'."
  (with-temp-buffer
    (xkb-mode)
    (should (eq major-mode 'xkb-mode))
    (should (equal mode-name "XKB"))
    (should (current-local-map))
    (should (eq (char-syntax ?#) ?<))
    (should (eq (char-syntax ?/) ?.))
    (should (local-variable-p 'comment-start))
    (should (local-variable-p 'comment-end))
    (should (equal comment-start "//"))
    (should (string-match-p comment-start-skip "# comment"))
    (should (string-match-p comment-start-skip "// comment"))))

(ert-deftest xkb-mode-detects-extensionless-files ()
  "Extensionless XKB files should be detected from their contents."
  (let ((file (make-temp-file "xkb-mode-test")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "// Test file\n"
                    "default partial alphanumeric_keys\n"
                    "xkb_symbols \"basic\" {\n"
                    "};\n"))
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (should (eq major-mode 'xkb-mode))
              (kill-buffer))))
      (delete-file file))))

(ert-deftest xkb-mode-detects-dot-xkb-files ()
  "Files with a .xkb suffix should open in `xkb-mode'."
  (let ((file (make-temp-file "xkb-mode-test" nil ".xkb")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "xkb_symbols \"basic\" {\n"
                    "};\n"))
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (should (eq major-mode 'xkb-mode))
              (kill-buffer))))
      (delete-file file))))

(ert-deftest xkb-mode-highlights-key-names ()
  "Angle-bracket key names should be highlighted."
  (xkb-test--with-font-lock
      "key <TLDE> { [ grave, asciitilde ] };\n"
    (should (eq (xkb-test--face-at "<TLDE>") 'font-lock-variable-name-face))
    (should (eq (xkb-test--face-at "grave") 'font-lock-variable-name-face))))

(ert-deftest xkb-mode-highlights-type-values ()
  "Type values should use the type face, including type[GroupN]."
  (xkb-test--with-font-lock
      "key <AD01> { type[Group1] = \"FOUR_LEVEL\" };\n"
    (should (eq (xkb-test--face-at "FOUR_LEVEL") 'font-lock-type-face))
    (should (eq (xkb-test--face-at "type[Group1]") 'font-lock-keyword-face))))

(ert-deftest xkb-mode-highlights-keysyms ()
  "Keysym names with underscores should use the constant face."
  (xkb-test--with-font-lock
      "ISO_Level3_Shift\nXF86AudioMute\nKP_Add\nShift_L\n"
    (dolist (keysym '("ISO_Level3_Shift" "XF86AudioMute" "KP_Add" "Shift_L"))
      (should (eq (xkb-test--face-at keysym) 'font-lock-constant-face)))))

(ert-deftest xkb-mode-highlights-symbols-list ()
  "Keysyms in a symbols list should use the constant face."
  (xkb-test--with-font-lock
      "key <AD01> { symbols[Group1] = [ q, Q ] };\n"
    (should (eq (xkb-test--face-at "Group1") 'font-lock-constant-face))
    (should (eq (xkb-test--face-at "q, Q") 'font-lock-constant-face))))

(ert-deftest xkb-mode-handles-comments-and-strings ()
  "Comments and strings should remain distinct, even with quotes in comments."
  (xkb-test--with-font-lock
      (concat "// key <A> type= \"FOUR_LEVEL\"\n"
              "# hash comment\n"
              "name[Group1] = \"My // Layout\";\n"
              "name[Group2] = \"\";\n")
    (should (eq (xkb-test--face-at "key") 'font-lock-comment-face))
    (should (eq (xkb-test--face-at "hash") 'font-lock-comment-face))
    (should (eq (xkb-test--face-at "My // Layout") 'font-lock-string-face))
    (should (eq (xkb-test--face-at "\"\"") 'font-lock-string-face))))

(ert-deftest xkb-mode-indents-with-offset ()
  "Indentation should use `xkb-indent-offset' and ignore comment braces."
  (with-temp-buffer
    (insert "xkb_symbols \"basic\" {\n"
            "// comment with } brace\n"
            "name[Group1] = \"English (US)\";\n"
            "key <TLDE> {\n"
            "[ grave, asciitilde ]\n"
            "};\n"
            "key <AD01> { type[Group1] = \"FOUR_LEVEL\",\n"
            "symbols[Group1] = [\n"
            "q, Q\n"
            "]\n"
            "};\n"
            "};\n")
    (xkb-mode)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "xkb_symbols \"basic\" {\n"
                           "    // comment with } brace\n"
                           "    name[Group1] = \"English (US)\";\n"
                           "    key <TLDE> {\n"
                           "        [ grave, asciitilde ]\n"
                           "    };\n"
                           "    key <AD01> { type[Group1] = \"FOUR_LEVEL\",\n"
                           "        symbols[Group1] = [\n"
                           "            q, Q\n"
                           "        ]\n"
                           "    };\n"
                           "};\n")))))

(ert-deftest xkb-mode-indent-preserves-point ()
  "Indenting from end-of-line should not move point to the line start."
  (with-temp-buffer
    (insert "xkb_symbols \"basic\" {\n"
            "key <A> { [ a ] };\n"
            "};\n")
    (xkb-mode)
    (indent-region (point-min) (point-max))
    (goto-char (point-max))
    (forward-line -1)
    (end-of-line)
    (let ((before (point)))
      (xkb-indent-line)
      (should (= (point) before)))))

(ert-deftest xkb-mode-indent-offset-is-customizable ()
  "Changing `xkb-indent-offset' should change the indentation width."
  (with-temp-buffer
    (insert "xkb_symbols \"basic\" {\n"
            "key <A> { [ a ] };\n"
            "};\n")
    (xkb-mode)
    (setq-local xkb-indent-offset 2)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "xkb_symbols \"basic\" {\n"
                           "  key <A> { [ a ] };\n"
                           "};\n")))))

(provide 'xkb-mode-tests)

;;; xkb-mode-tests.el ends here
