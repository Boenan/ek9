;;; ek9-certificate.el --- Readable certificates for ek9 -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Fabian Waxin

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file shows the certificates of a view buffer as readable text.
;; The view buffer can be a decoded secret or the YAML of a config map.
;; ek9 finds each "BEGIN CERTIFICATE" block in the buffer and gives it
;; to "openssl x509".  ek9 does not give other blocks to openssl, for
;; example private keys.

;;; Code:

(require 'seq)
(require 'subr-x)

(defcustom ek9-openssl-executable "openssl"
  "Name or path of the openssl executable.
ek9 uses it only to show certificates as readable text."
  :type 'string
  :group 'ek9)

(defconst ek9-certificate--begin-regexp
  "^[ \t]*-----BEGIN CERTIFICATE-----[ \t]*$"
  "Regexp that matches the first line of a certificate.")

(defconst ek9-certificate--key-regexp
  "[ \t]*\\(?:- +\\)?\"?\\([^ \t\n\":]+\\)\"?: [|>][-+0-9]*[ \t]*$"
  "Regexp that matches a YAML key with a text block as its value.")

(defun ek9-certificate--key (position)
  "Return the YAML key whose value contains the line at POSITION, or nil.
A config map value can contain YAML with its own keys.  Thus, return
the outermost key that has a text block as its value."
  (save-excursion
    (goto-char position)
    (let ((indent (current-indentation))
          key)
      (while (and (> indent 0) (zerop (forward-line -1)))
        (when (and (< (current-indentation) indent)
                   (not (looking-at-p "[ \t]*$")))
          (setq indent (current-indentation))
          (when (looking-at ek9-certificate--key-regexp)
            (setq key (match-string-no-properties 1)))))
      key)))

(defun ek9-certificate--find ()
  "Return (START END PEM KEY) for each certificate in the buffer.
KEY is the key of the secret or the config map, or nil.  PEM is the
certificate without the indent of the YAML.  A certificate without an
end line stops before the next line that starts with \"-----\", so
that PEM never contains a private key."
  (save-excursion
    (goto-char (point-min))
    (let (certificates)
      (while (re-search-forward ek9-certificate--begin-regexp nil t)
        (let* ((start (match-beginning 0))
               (end (cond ((not (re-search-forward "^[ \t]*-----" nil 'move))
                           (point-max))
                          ((looking-at-p "END CERTIFICATE-----")
                           (line-end-position))
                          (t (line-beginning-position)))))
          (goto-char end)
          (push (list start end
                      (concat (mapconcat
                               #'string-trim
                               (split-string
                                (buffer-substring-no-properties start end) "\n")
                               "\n")
                              "\n")
                      (ek9-certificate--key start))
                certificates)))
      (nreverse certificates))))

(defun ek9-certificate--text (pem)
  "Return the certificate PEM as readable text.
If openssl cannot read the certificate, return its error text."
  (with-temp-buffer
    (insert pem)
    (let* ((coding-system-for-read 'utf-8)
           (coding-system-for-write 'utf-8)
           (status (call-process-region nil nil ek9-openssl-executable t t nil
                                        "x509" "-noout" "-text")))
      (if (eql status 0)
          (buffer-string)
        (format "ek9: openssl cannot read this certificate:\n%s"
                (buffer-string))))))

(defvar ek9-certificate-font-lock-keywords
  '(("^#.*" 0 'font-lock-comment-face)
    ;; The space or the line end after the colon excludes the lines of
    ;; hexadecimal bytes, for example "c4:4f:30:".
    ("^\\s-*\\([A-Za-z][A-Za-z0-9 ./()-]*\\):\\(?: \\|$\\)"
     1 'font-lock-keyword-face))
  "Font lock keywords for `ek9-certificate-mode'.")

(define-derived-mode ek9-certificate-mode special-mode "ek9-certificate"
  "Major mode for certificates as readable text."
  (setq-local font-lock-defaults '(ek9-certificate-font-lock-keywords t)))

(defun ek9-certificate-show ()
  "Show the certificates of the view buffer as readable text.
Put point on the certificate that is at point in the view buffer."
  (interactive)
  (let ((certificates (ek9-certificate--find))
        (origin (point))
        (header header-line-format)
        (name (concat "*ek9 certificates of "
                      (string-remove-prefix "*ek9 " (buffer-name))))
        (target nil))
    (unless certificates
      (user-error "ek9: No certificate in this buffer"))
    (unless (executable-find ek9-openssl-executable)
      (user-error "ek9: Cannot find openssl (%s).  Install openssl, or set `ek9-openssl-executable'"
                  ek9-openssl-executable))
    (let ((buffer (get-buffer-create name)))
      (with-current-buffer buffer
        (ek9-certificate-mode)
        (setq-local header-line-format header)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (seq-do-indexed
           (pcase-lambda (`(,start ,end ,pem ,key) index)
             (unless (bobp)
               (insert "\n"))
             (when (<= start origin end)
               (setq target (point)))
             (insert (if key (format "# %s (certificate" key) "# (certificate")
                     (format " %d of %d)\n" (1+ index) (length certificates))
                     (ek9-certificate--text pem)))
           certificates))
        (set-buffer-modified-p nil))
      (pop-to-buffer buffer)
      (goto-char (or target (point-min)))
      buffer)))

(provide 'ek9-certificate)

;;; ek9-certificate.el ends here
