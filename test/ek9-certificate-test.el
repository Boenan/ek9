;;; ek9-certificate-test.el --- Tests for ek9-certificate -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit tests for the readable certificates.  The tests use the fake
;; kubectl script and the real openssl.  They do not need a cluster.

;;; Code:

(require 'ert)
(require 'ek9)
(require 'ek9-test-helper
         (expand-file-name "ek9-test-helper.el"
                           (file-name-directory
                            (macroexp-file-name))))

(defun ek9-test--certificates ()
  "Return the two certificates of the web-tls fixture as one string."
  (base64-decode-string
   (alist-get 'tls.crt (alist-get 'data (ek9-test--read-fixture
                                         "secrets-web-tls.json")))))

(defun ek9-test--config-map-yaml (value)
  "Return the YAML of a config map with the text VALUE, as kubectl prints it."
  (concat "apiVersion: v1\ndata:\n  ca.crt: |\n"
          (replace-regexp-in-string "^\\(.\\)" "    \\1" value)
          "kind: ConfigMap\nmetadata:\n  name: ca\n"))

(defmacro ek9-test--with-certificates (text move &rest body)
  "Show the certificates of a view buffer with TEXT, then run BODY.
Call the function MOVE in the view buffer first.  The certificate
buffer is current in BODY."
  (declare (indent 2))
  `(save-window-excursion
     (with-temp-buffer
       (insert ,text)
       (goto-char (point-min))
       (ek9-view-mode 1)
       (funcall ,move)
       (let ((buffer (ek9-certificate-show)))
         (unwind-protect
             (with-current-buffer buffer ,@body)
           (kill-buffer buffer))))))

(ert-deftest ek9-certificate-key ()
  (should (eq (keymap-lookup ek9-view-mode-map "x") #'ek9-certificate-show)))

(ert-deftest ek9-certificate-from-decoded-secret ()
  (skip-unless (executable-find ek9-openssl-executable))
  (save-window-excursion
    (ek9-test--with-clean-context
      (setq ek9-context--current "dev")
      (let ((view (ek9-secret-decode (ek9-resource-get 'secrets)
                                     '((metadata (name . "web-tls")
                                                 (namespace . "default")))))
            certificates)
        (unwind-protect
            (with-current-buffer view
              (ek9-test--wait-until (lambda () (> (buffer-size) 0)))
              (setq certificates (ek9-certificate-show))
              (with-current-buffer certificates
                (should (equal (buffer-name)
                               "*ek9 certificates of decode secrets default/web-tls*"))
                (should (eq major-mode 'ek9-certificate-mode))
                (should buffer-read-only)
                (should (string-match-p "Context: dev" header-line-format))
                (should (string-match-p "^# tls.crt (certificate 2 of 2)$"
                                        (buffer-string)))
                (should (string-match-p "Subject: CN *= *ek9-test-leaf"
                                        (buffer-string)))
                (should (string-match-p "Subject: CN *= *ek9-test-ca"
                                        (buffer-string)))
                (should-not (string-match-p "not a real key" (buffer-string)))))
          (kill-buffer view)
          (when certificates
            (kill-buffer certificates)))))))

(ert-deftest ek9-certificate-from-config-map-yaml ()
  (skip-unless (executable-find ek9-openssl-executable))
  (ek9-test--with-certificates
      (ek9-test--config-map-yaml (ek9-test--certificates)) #'ignore
    (should (= (point) (point-min)))
    (should (string-match-p "\\`# ca.crt (certificate 1 of 2)\nCertificate:\n"
                            (buffer-string)))
    (should (string-match-p "^# ca.crt (certificate 2 of 2)\nCertificate:\n"
                            (buffer-string)))))

(ert-deftest ek9-certificate-goes-to-certificate-at-point ()
  (skip-unless (executable-find ek9-openssl-executable))
  (ek9-test--with-certificates
      (ek9-test--config-map-yaml (ek9-test--certificates))
      (lambda ()
        (search-forward "BEGIN CERTIFICATE" nil nil 2)
        (forward-line 2))
    (should (looking-at-p "# ca.crt (certificate 2 of 2)$"))))

(ert-deftest ek9-certificate-shows-damaged-certificate ()
  (skip-unless (executable-find ek9-openssl-executable))
  (ek9-test--with-certificates
      (concat "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"
              (ek9-test--certificates))
      #'ignore
    (should (string-match-p "\\`# (certificate 1 of 3)\nek9: openssl cannot read"
                            (buffer-string)))
    (should (string-match-p "Subject: CN *= *ek9-test-ca" (buffer-string)))))

(ert-deftest ek9-certificate-find-excludes-other-blocks ()
  (with-temp-buffer
    (insert "  -----BEGIN CERTIFICATE-----\n  AAAA\n"
            "  -----BEGIN PRIVATE KEY-----\n  BBBB\n  -----END PRIVATE KEY-----\n"
            "  -----BEGIN CERTIFICATE-----\n  CCCC\n  -----END CERTIFICATE-----\n")
    (should (equal (mapcar (lambda (certificate) (nth 2 certificate))
                           (ek9-certificate--find))
                   '("-----BEGIN CERTIFICATE-----\nAAAA\n\n"
                     "-----BEGIN CERTIFICATE-----\nCCCC\n-----END CERTIFICATE-----\n")))))

;; The secret istio-ca-secret of Istio has this layout.
(ert-deftest ek9-certificate-keys-with-empty-values-between ()
  (with-temp-buffer
    (insert "# Decoded data of secret istio-system/istio-ca-secret\n"
            "ca-cert.pem: |\n"
            "  -----BEGIN CERTIFICATE-----\n  AAAA\n  -----END CERTIFICATE-----\n"
            "ca-key.pem: |\n"
            "  -----BEGIN RSA PRIVATE KEY-----\n  BBBB\n  -----END RSA PRIVATE KEY-----\n"
            "cert-chain.pem: \nkey.pem: \n"
            "root-cert.pem: |\n"
            "  -----BEGIN CERTIFICATE-----\n  AAAA\n  -----END CERTIFICATE-----\n")
    (should (equal (mapcar (lambda (certificate) (nth 3 certificate))
                           (ek9-certificate--find))
                   '("ca-cert.pem" "root-cert.pem")))))

(ert-deftest ek9-certificate-key-is-the-outermost-key ()
  (with-temp-buffer
    (insert "data:\n  mesh.yaml: |-\n    caCertificates:\n    - pem: |\n"
            "        -----BEGIN CERTIFICATE-----\n        AAAA\n"
            "        -----END CERTIFICATE-----\n")
    (should (equal (nth 3 (car (ek9-certificate--find))) "mesh.yaml"))))

(ert-deftest ek9-certificate-without-certificate ()
  (with-temp-buffer
    (insert "kind: ConfigMap\ndata:\n  mode: blue\n")
    (should-error (ek9-certificate-show) :type 'user-error)))

(ert-deftest ek9-certificate-without-openssl ()
  (with-temp-buffer
    (insert (ek9-test--certificates))
    (let ((ek9-openssl-executable "ek9-no-such-openssl"))
      (should-error (ek9-certificate-show) :type 'user-error))))

(provide 'ek9-certificate-test)

;;; ek9-certificate-test.el ends here
