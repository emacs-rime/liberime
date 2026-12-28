;;; liberime-download-test.el --- Unit tests for liberime module download -*- lexical-binding: t; -*-

;; Unit tests for the pre-built module download helpers in liberime.el.
;; These tests run without the compiled C module and without external
;; extraction tools (no tar, unzip, or python3 at extraction time):
;; fixtures are built with python3 where noted, while the code under
;; test uses Emacs builtins exclusively.
;;
;; Run with:
;;   emacs --batch -Q -L . -l ert -l test/liberime-download-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lisp-mnt)
(require 'url)
(eval-and-compile
  (defvar liberime-load-on-require)
  (let ((liberime-load-on-require nil))
    (require 'liberime)))

(defun liberime-download-test--read-bytes (file)
  "Read FILE literally as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun liberime-download-test--make-tar-gz (file entries &optional format-name)
  "Write a tar.gz archive to FILE from ENTRIES using python3.
ENTRIES is a list of (NAME . CONTENT) pairs where CONTENT is a
unibyte or ASCII string.  Optional FORMAT-NAME is a `tarfile'
format attribute name such as \"USTAR_FORMAT\"."
  (unless (executable-find "python3")
    (ert-skip "python3 not available"))
  (let* ((script
          (concat
           "import sys, tarfile, io, json, base64\n"
           "out, fmt_name, spec = sys.argv[1], sys.argv[2], json.loads(sys.argv[3])\n"
           "fmt = getattr(tarfile, fmt_name) if fmt_name else tarfile.DEFAULT_FORMAT\n"
           "with tarfile.open(out, 'w:gz', format=fmt) as t:\n"
           "    for name, b64 in spec:\n"
           "        b = base64.b64decode(b64)\n"
           "        info = tarfile.TarInfo(name)\n"
           "        info.size = len(b)\n"
           "        t.addfile(info, io.BytesIO(b))\n"))
         (json-spec
          (concat "["
                  (mapconcat
                   (lambda (e)
                     (format "[%S, %S]"
                             (car e)
                             (base64-encode-string (cdr e) t)))
                   entries
                   ",")
                  "]")))
    (should (zerop (process-file "python3" nil nil nil
                                 "-c" script file (or format-name "") json-spec))))
  file)

(defun liberime-download-test--make-zip (file entries &optional deflated)
  "Write a zip archive to FILE from ENTRIES using python3.
ENTRIES is a list of (NAME . CONTENT) pairs where CONTENT is a
unibyte or ASCII string.  When DEFLATED is non-nil, use
ZIP_DEFLATED (method 8); otherwise ZIP_STORED (method 0)."
  (unless (executable-find "python3")
    (ert-skip "python3 not available"))
  (let* ((script
          (concat
           "import sys, zipfile, json, base64\n"
           "out, mode, spec = sys.argv[1], sys.argv[2], json.loads(sys.argv[3])\n"
           "comp = zipfile.ZIP_DEFLATED if mode == 'deflate' else zipfile.ZIP_STORED\n"
           "with zipfile.ZipFile(out, 'w', compression=comp) as z:\n"
           "    for name, b64 in spec:\n"
           "        z.writestr(name, base64.b64decode(b64))\n"))
         (json-spec
          (concat "["
                  (mapconcat
                   (lambda (e)
                     (format "[%S, %S]"
                             (car e)
                             (base64-encode-string (cdr e) t)))
                   entries
                   ",")
                  "]")))
    (should (zerop (process-file "python3" nil nil nil
                                 "-c" script file
                                 (if deflated "deflate" "store")
                                 json-spec))))
  file)

(defun liberime-download-test--patch-zip-central-field (archive offset bytes)
  "Overwrite the central directory field at OFFSET with unibyte BYTES."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally archive)
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (should (search-forward "PK\1\2")))
    (goto-char (+ (match-beginning 0) offset))
    (delete-region (point) (+ (point) (length bytes)))
    (insert bytes)
    (let ((coding-system-for-write 'no-conversion))
      (write-region (point-min) (point-max) archive nil 'silent))))

(ert-deftest liberime-download-test-platform-linux ()
  "Linux platform identifiers map architectures onto CI archive names."
  (let ((system-type 'gnu/linux))
    (let ((system-configuration "x86_64-pc-linux-gnu"))
      (should (equal (liberime--module-platform) "linux-x86_64")))
    (let ((system-configuration "aarch64-unknown-linux-gnu"))
      (should (equal (liberime--module-platform) "linux-aarch64")))
    (let ((system-configuration "armv7l-unknown-linux-gnueabihf"))
      (should (equal (liberime--module-platform) "linux-armhf")))
    (let ((system-configuration "riscv64-unknown-linux-gnu"))
      (should (null (liberime--module-platform))))))

(ert-deftest liberime-download-test-platform-macos ()
  "macOS platform identifiers use the macos- prefix."
  (let ((system-type 'darwin))
    (let ((system-configuration "aarch64-apple-darwin23.0.0"))
      (should (equal (liberime--module-platform) "macos-arm64")))
    (let ((system-configuration "x86_64-apple-darwin23.0.0"))
      (should (equal (liberime--module-platform) "macos-x86_64")))
    (let ((system-configuration "powerpc-apple-darwin9.0.0"))
      (should (null (liberime--module-platform))))))

(ert-deftest liberime-download-test-platform-windows ()
  "Windows x86_64 uses ucrt-x86_64; aarch64 uses clang-arm64."
  (let ((system-type 'windows-nt))
    (let ((system-configuration "x86_64-w64-mingw32"))
      (should (equal (liberime--module-platform) "windows-ucrt-x86_64")))
    (let ((system-configuration "aarch64-w64-mingw32"))
      (should (equal (liberime--module-platform) "windows-clang-arm64")))
    (let ((system-configuration "i686-w64-mingw32"))
      (should (null (liberime--module-platform))))))

(ert-deftest liberime-download-test-platform-unknown ()
  "Unknown platforms produce no platform identifier."
  (let ((system-type 'berkeley-unix)
        (system-configuration "x86_64-unknown-freebsd13.0"))
    (should (null (liberime--module-platform)))))

(ert-deftest liberime-download-test-asset-name ()
  "Asset names combine the tag, platform and archive extension."
  (let ((system-type 'gnu/linux)
        (system-configuration "x86_64-pc-linux-gnu"))
    (should (equal (liberime--module-asset-name "v0.0.12")
                   "liberime-v0.0.12-linux-x86_64.tar.gz")))
  (let ((system-type 'darwin)
        (system-configuration "aarch64-apple-darwin23.0.0"))
    (should (equal (liberime--module-asset-name "v0.0.12")
                   "liberime-v0.0.12-macos-arm64.tar.gz")))
  (let ((system-type 'windows-nt)
        (system-configuration "x86_64-w64-mingw32"))
    (should (equal (liberime--module-asset-name "v0.0.12")
                   "liberime-v0.0.12-windows-ucrt-x86_64-with-deps.zip"))))

(ert-deftest liberime-download-test-download-url ()
  "Download URLs point at the tagged release asset."
  (should
   (equal (liberime--module-download-url "liberime-v0.0.12-linux-x86_64.tar.gz"
                                         "v0.0.12")
          "https://github.com/emacs-rime/liberime/releases/download/v0.0.12/liberime-v0.0.12-linux-x86_64.tar.gz")))

(ert-deftest liberime-download-test-release-tag-from-header ()
  "The default tag derives from the Version header of liberime.el."
  (cl-letf (((symbol-function 'lm-version) (lambda (&optional _file) "0.0.12")))
    (should (equal (liberime--release-tag) "v0.0.12"))))

(ert-deftest liberime-download-test-release-tag-with-elc ()
  "Version detection still reads liberime.el when liberime.elc is present."
  (let* ((dir (make-temp-file "liberime-dl-elc" t))
         (el (expand-file-name "liberime.el" dir))
         (elc (expand-file-name "liberime.elc" dir)))
    (unwind-protect
        (progn
          (with-temp-file el
            (insert ";;; liberime.el --- test -*- lexical-binding: t; -*-\n"
                    ";; Version: 0.0.99\n"
                    "(provide 'liberime)\n"))
          (with-temp-file elc
            (insert ";ELC\27\0\0\0\n(provide 'liberime)\n"))
          (let ((load-path (cons dir load-path)))
            (should (equal (liberime--release-tag) "v0.0.99"))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-release-tag-no-header ()
  "A missing Version header is an explicit user-error unless NOERROR is non-nil."
  (cl-letf (((symbol-function 'lm-version) (lambda (&optional _file) nil)))
    (should-error (liberime--release-tag) :type 'user-error)
    (should (null (liberime--release-tag t)))))

(ert-deftest liberime-download-test-resolve-download-tag ()
  "Tag resolution normalizes versions and allows prompting without a Version header."
  (should (equal (liberime--resolve-download-tag "0.0.12") "v0.0.12"))
  (should (equal (liberime--resolve-download-tag "  v0.0.12  ") "v0.0.12"))
  (should-error (liberime--resolve-download-tag "   ") :type 'user-error)
  (cl-letf (((symbol-function 'lm-version) (lambda (&optional _file) nil))
            ((symbol-function 'read-string) (lambda (&rest _) "0.0.12")))
    (should (equal (liberime--resolve-download-tag '(4)) "v0.0.12"))))

(ert-deftest liberime-download-test-download-file-success ()
  "Downloading an HTTP 200 response writes exact binary bytes."
  (let* ((dir (make-temp-file "liberime-dl-http" t))
         (dest (expand-file-name "out.bin" dir))
         (payload (apply #'unibyte-string (number-sequence 0 255))))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest _)
                     (let ((buf (generate-new-buffer " *test-http*")))
                       (with-current-buffer buf
                         (set-buffer-multibyte nil)
                         (insert "HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\n\r\n"
                                 payload))
                       buf))))
          (should (liberime--download-file "https://example.invalid/a" dest))
          (should (equal (liberime-download-test--read-bytes dest) payload))
          (should (equal (directory-files dir nil "\\.tmp\\.") nil)))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-file-http-error ()
  "Non-200 HTTP responses signal an error and leave an existing file intact."
  (let* ((dir (make-temp-file "liberime-dl-404" t))
         (dest (expand-file-name "out.bin" dir)))
    (unwind-protect
        (progn
          (with-temp-file dest (insert "keep-me"))
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (lambda (&rest _)
                       (let ((buf (generate-new-buffer " *test-404*")))
                         (with-current-buffer buf
                           (set-buffer-multibyte nil)
                           ;; Body contains a misleading "HTTP/1.1 200" line to ensure
                           ;; only the response status line is checked.
                           (insert "HTTP/1.1 404 Not Found\r\n\r\nHTTP/1.1 200\nNot found"))
                         buf))))
            (let ((err (should-error
                        (liberime--download-file "https://example.invalid/missing" dest)
                        :type 'error)))
              (should (string-match-p "404" (error-message-string err))))
            (should (equal (liberime-download-test--read-bytes dest) "keep-me"))
            (should (equal (directory-files dir nil "\\.tmp\\.") nil))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-file-nil-response ()
  "A nil response from `url-retrieve-synchronously' signals an error cleanly."
  (let* ((dir (make-temp-file "liberime-dl-nil" t))
         (dest (expand-file-name "out.bin" dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest _) nil)))
          (should-error (liberime--download-file "https://example.invalid/timeout" dest)
                        :type 'error)
          (should-not (file-exists-p dest)))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-timeout-default ()
  "`liberime-download-timeout' defaults to 300 seconds."
  (should (boundp 'liberime-download-timeout))
  (should (integerp liberime-download-timeout))
  (should (equal 300 liberime-download-timeout))
  (should (eq 'integer (get 'liberime-download-timeout 'custom-type))))

(defun liberime-download-test--http-200-buffer (payload)
  "Return a live buffer holding an HTTP 200 response with PAYLOAD."
  (let ((buf (generate-new-buffer " *test-http-200*")))
    (with-current-buffer buf
      (set-buffer-multibyte nil)
      (insert "HTTP/1.1 200 OK\r\n\r\n" payload))
    buf))

(defun liberime-download-test--download-timeout (&optional timeout)
  "Download to a temp file; return the timeout given to url-retrieve.
TIMEOUT is let-bound to `liberime-download-timeout'; nil keeps the
current default."
  (let* ((dir (make-temp-file "liberime-dl-timeout" t))
         (dest (expand-file-name "out.bin" dir))
         (seen 'unset))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (lambda (_url &optional _silent _inhibit-cookies url-timeout)
                       (setq seen url-timeout)
                       (liberime-download-test--http-200-buffer "payload"))))
            (let ((liberime-download-timeout (or timeout liberime-download-timeout)))
              (liberime--download-file "https://example.invalid/timeout" dest)))
          seen)
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-file-default-timeout ()
  "`liberime--download-file' passes the default `liberime-download-timeout'."
  (should (equal 300 (liberime-download-test--download-timeout nil))))

(ert-deftest liberime-download-test-download-file-custom-timeout ()
  "`liberime--download-file' passes a let-bound `liberime-download-timeout'."
  (should (equal 42 (liberime-download-test--download-timeout 42))))

(ert-deftest liberime-download-test-extract-tar-gz-strip-root ()
  "Extraction strips the single top-level release directory."
  (let* ((dir (make-temp-file "liberime-dl-strip" t))
         (archive (expand-file-name "release.tar.gz" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-tar-gz
           archive
           '(("liberime-v0.0.12-linux-x86_64/lib/liberime-core.so" . "fake-so")
             ("liberime-v0.0.12-linux-x86_64/share/emacs/site-lisp/liberime.el"
              . "fake-el")))
          (make-directory dest)
          (liberime--extract-archive archive dest)
          (should (file-exists-p
                   (expand-file-name "lib/liberime-core.so" dest)))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "lib/liberime-core.so" dest))
                         "fake-so"))
          (should (file-exists-p
                   (expand-file-name "share/emacs/site-lisp/liberime.el" dest)))
          (should-not (file-exists-p
                       (expand-file-name "liberime-v0.0.12-linux-x86_64" dest))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-tar-gz-ustar-prefix ()
  "USTAR tar entries longer than 100 bytes combine prefix and name."
  (let* ((dir (make-temp-file "liberime-dl-ustar" t))
         (archive (expand-file-name "ustar.tar.gz" dir))
         (dest (expand-file-name "out" dir))
         (deep (concat "liberime-v0.0.12-linux-x86_64/"
                       (make-string 85 ?a) "/"
                       (make-string 30 ?b) "/file.txt")))
    (unwind-protect
        (progn
          (liberime-download-test--make-tar-gz
           archive
           (list (cons deep "long-path-content"))
           "USTAR_FORMAT")
          (make-directory dest)
          (liberime--extract-archive archive dest)
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name
                           (concat (make-string 85 ?a) "/"
                                   (make-string 30 ?b) "/file.txt")
                           dest))
                         "long-path-content")))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-tar-gz-corrupt ()
  "Corrupted tar.gz archives signal a decompression error."
  (let* ((dir (make-temp-file "liberime-dl-badgz" t))
         (archive (expand-file-name "bad.tar.gz" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (let ((file-name-handler-alist nil)
                (coding-system-for-write 'no-conversion))
            (write-region "not a gzip stream" nil archive nil 'silent))
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-tar-gz-rejects-traversal ()
  "Tar entries attempting path traversal outside DEST are rejected."
  (let* ((dir (make-temp-file "liberime-dl-trav" t))
         (archive (expand-file-name "evil.tar.gz" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-tar-gz
           archive
           '(("root/../../escaped.txt" . "bad")))
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error)
          (should-not (file-exists-p (expand-file-name "escaped.txt" dir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-stored ()
  "Extracting a stored zip archive preserves bin/ and share/."
  (let* ((dir (make-temp-file "liberime-dl-zip-store" t))
         (archive (expand-file-name "release.zip" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           '(("bin/liberime-core.dll" . "fake-dll")
             ("share/rime-data/default.yaml" . "schema"))
           nil)
          (make-directory dest)
          (liberime--extract-archive archive dest)
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "bin/liberime-core.dll" dest))
                         "fake-dll"))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "share/rime-data/default.yaml" dest))
                         "schema")))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-stored-valid-binary ()
  "Valid stored zip members with binary data extract with CRC verified."
  (let* ((dir (make-temp-file "liberime-dl-zip-store-bin" t))
         (archive (expand-file-name "release.zip" dir))
         (dest (expand-file-name "out" dir))
         (binary (apply #'unibyte-string (number-sequence 0 255))))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           (list (cons "bin/liberime-core.dll" binary)
                 (cons "share/rime-data/default.yaml" "schema"))
           nil)
          (make-directory dest)
          (liberime--extract-archive archive dest)
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "bin/liberime-core.dll" dest))
                         binary))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "share/rime-data/default.yaml" dest))
                         "schema")))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-stored-corrupt-crc ()
  "Stored zip members with a corrupt central-directory CRC are rejected."
  (let* ((dir (make-temp-file "liberime-dl-zip-store-crc" t))
         (archive (expand-file-name "bad.zip" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           '(("share/rime-data/default.yaml" . "stored payload"))
           nil)
          (liberime-download-test--patch-zip-central-field
           archive 16 (unibyte-string 0 0 0 0))
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-stored-size-mismatch ()
  "Stored zip members whose declared usize differs from csize are rejected."
  (let* ((dir (make-temp-file "liberime-dl-zip-store-size" t))
         (archive (expand-file-name "bad.zip" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           '(("share/rime-data/default.yaml" . "stored payload"))
           nil)
          (liberime-download-test--patch-zip-central-field
           archive 24 (unibyte-string 1 0 0 0))
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-deflated ()
  "Deflated zip archives extract in pure Elisp without external tools."
  (skip-unless (fboundp 'zlib-decompress-region))
  (let* ((dir (make-temp-file "liberime-dl-zip-deflate" t))
         (archive (expand-file-name "release.zip" dir))
         (dest (expand-file-name "out" dir))
         (binary (apply #'unibyte-string (number-sequence 0 255)))
         (repeated (apply #'concat (make-list 200 "liberime-deflate-test\n"))))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           (list (cons "bin/liberime-core.dll" binary)
                 (cons "share/rime-data/opencc/t2s.json" repeated)
                 (cons "share/rime-data/empty.txt" ""))
           t)
          (make-directory dest)
          ;; Prove extraction does not invoke python3 or any external process.
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _) (error "Unexpected external call-process")))
                    ((symbol-function 'call-process-region)
                     (lambda (&rest _) (error "Unexpected external call-process-region")))
                    ((symbol-function 'process-file)
                     (lambda (&rest _) (error "Unexpected external process-file"))))
            (liberime--extract-archive archive dest))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "bin/liberime-core.dll" dest))
                         binary))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "share/rime-data/opencc/t2s.json" dest))
                         repeated))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "share/rime-data/empty.txt" dest))
                         "")))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-corrupt-crc ()
  "Corrupted deflated zip payloads are rejected via gzip CRC verification."
  (skip-unless (fboundp 'zlib-decompress-region))
  (let* ((dir (make-temp-file "liberime-dl-zip-crc" t))
         (archive (expand-file-name "bad.zip" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           '(("bin/liberime-core.dll" . "hello world hello world hello world"))
           t)
          ;; Flip a byte in the central directory CRC-32 field (offset 16 after PK\1\2).
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally archive)
            (goto-char (point-min))
            (let ((case-fold-search nil))
              (should (search-forward "PK\1\2")))
            (let ((crc-pos (+ (match-beginning 0) 16)))
              (goto-char crc-pos)
              (let ((b (char-after)))
                (delete-char 1)
                (insert (unibyte-string (logxor b #xff)))))
            (let ((coding-system-for-write 'no-conversion))
              (write-region (point-min) (point-max) archive nil 'silent)))
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-extract-zip-rejects-traversal ()
  "Zip entries attempting path traversal outside DEST are rejected."
  (let* ((dir (make-temp-file "liberime-dl-zip-trav" t))
         (archive (expand-file-name "evil.zip" dir))
         (dest (expand-file-name "out" dir)))
    (unwind-protect
        (progn
          (liberime-download-test--make-zip
           archive
           '(("../escaped.txt" . "bad"))
           nil)
          (make-directory dest)
          (should-error (liberime--extract-archive archive dest) :type 'error)
          (should-not (file-exists-p (expand-file-name "escaped.txt" dir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-install-linux ()
  "Installing a linux archive drops an executable liberime-core.so in pkgdir."
  (let* ((dir (make-temp-file "liberime-dl-inst" t))
         (tmpdir (expand-file-name "tmp" dir))
         (pkgdir (expand-file-name "pkg" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lib" tmpdir) t)
          (let ((coding-system-for-write 'no-conversion))
            (write-region "fake-so" nil
                          (expand-file-name "lib/liberime-core.so" tmpdir)
                          nil 'silent))
          (make-directory pkgdir t)
          (liberime--install-extracted tmpdir pkgdir)
          (let ((installed (expand-file-name
                            (concat "liberime-core" (or module-file-suffix ".so"))
                            pkgdir)))
            (should (file-exists-p installed))
            (should (equal (liberime-download-test--read-bytes installed) "fake-so"))
            (unless (eq system-type 'windows-nt)
              (should (= (logand (file-modes installed) #o111) #o111)))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-install-macos-renames-dylib ()
  "On macOS the .dylib is installed under `module-file-suffix' (.so)."
  (let* ((dir (make-temp-file "liberime-dl-inst-mac" t))
         (tmpdir (expand-file-name "tmp" dir))
         (pkgdir (expand-file-name "pkg" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lib" tmpdir) t)
          (let ((coding-system-for-write 'no-conversion))
            (write-region "fake-dylib" nil
                          (expand-file-name "lib/liberime-core.dylib" tmpdir)
                          nil 'silent))
          (make-directory pkgdir t)
          (let ((module-file-suffix ".so"))
            (liberime--install-extracted tmpdir pkgdir))
          (should (file-exists-p
                   (expand-file-name "liberime-core.so" pkgdir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-install-windows ()
  "Installing a windows archive installs all bin/*.dll and share/rime-data."
  (let* ((dir (make-temp-file "liberime-dl-inst-win" t))
         (tmpdir (expand-file-name "tmp" dir))
         (pkgdir (expand-file-name "pkg" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "bin" tmpdir) t)
          (make-directory (expand-file-name "share/rime-data/opencc" tmpdir) t)
          (let ((coding-system-for-write 'no-conversion))
            (write-region "core" nil
                          (expand-file-name "bin/liberime-core.dll" tmpdir)
                          nil 'silent)
            (write-region "rime" nil
                          (expand-file-name "bin/librime-1.dll" tmpdir)
                          nil 'silent)
            (write-region "capnp" nil
                          (expand-file-name "bin/libcapnp.dll" tmpdir)
                          nil 'silent)
            (write-region "lua" nil
                          (expand-file-name "bin/lua55.dll" tmpdir)
                          nil 'silent)
            (write-region "schema" nil
                          (expand-file-name "share/rime-data/default.yaml" tmpdir)
                          nil 'silent)
            (write-region "opencc" nil
                          (expand-file-name "share/rime-data/opencc/t2s.json" tmpdir)
                          nil 'silent))
          (make-directory pkgdir t)
          (liberime--install-extracted tmpdir pkgdir)
          (should (file-exists-p (expand-file-name "liberime-core.dll" pkgdir)))
          (should (file-exists-p (expand-file-name "librime-1.dll" pkgdir)))
          (should (file-exists-p (expand-file-name "libcapnp.dll" pkgdir)))
          (should (file-exists-p (expand-file-name "lua55.dll" pkgdir)))
          (should (file-exists-p (expand-file-name "rime-data/default.yaml" pkgdir)))
          (should (file-exists-p (expand-file-name "rime-data/opencc/t2s.json" pkgdir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-install-rime-data-replaces-existing ()
  "Replacing an existing rime-data keeps the new copy and removes the backup."
  (let* ((dir (make-temp-file "liberime-dl-inst-replace" t))
         (tmpdir (expand-file-name "tmp" dir))
         (pkgdir (expand-file-name "pkg" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "bin" tmpdir) t)
          (make-directory (expand-file-name "share/rime-data" tmpdir) t)
          (make-directory (expand-file-name "rime-data" pkgdir) t)
          (let ((coding-system-for-write 'no-conversion))
            (write-region "core" nil
                          (expand-file-name "bin/liberime-core.dll" tmpdir)
                          nil 'silent)
            (write-region "new" nil
                          (expand-file-name "share/rime-data/new.yaml" tmpdir)
                          nil 'silent)
            (write-region "old" nil
                          (expand-file-name "rime-data/old.yaml" pkgdir)
                          nil 'silent))
          (liberime--install-extracted tmpdir pkgdir)
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "rime-data/new.yaml" pkgdir))
                         "new"))
          (should-not (file-exists-p
                       (expand-file-name "rime-data/old.yaml" pkgdir)))
          (should-not (cl-some (lambda (f) (string-match-p "rime-data\\." f))
                               (directory-files pkgdir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-install-rime-data-restores-on-rename-failure ()
  "A failed rime-data rename restores the existing working copy."
  (let* ((dir (make-temp-file "liberime-dl-inst-fail" t))
         (tmpdir (expand-file-name "tmp" dir))
         (pkgdir (expand-file-name "pkg" dir))
         (rime-data (expand-file-name "rime-data" pkgdir))
         (orig-rename (symbol-function 'rename-file)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "bin" tmpdir) t)
          (make-directory (expand-file-name "share/rime-data/nested" tmpdir) t)
          (make-directory (expand-file-name "nested" rime-data) t)
          (let ((coding-system-for-write 'no-conversion))
            (write-region "core" nil
                          (expand-file-name "bin/liberime-core.dll" tmpdir)
                          nil 'silent)
            (write-region "new" nil
                          (expand-file-name "share/rime-data/new.yaml" tmpdir)
                          nil 'silent)
            (write-region "old" nil
                          (expand-file-name "old.yaml" rime-data)
                          nil 'silent)
            (write-region "nested" nil
                          (expand-file-name "nested/keep.yaml" rime-data)
                          nil 'silent))
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (newname oldname &optional ok-if-already-exists)
                       (when (and (string-match-p "\\.tmp\\." newname)
                                  (equal (expand-file-name oldname) rime-data))
                         (error "Simulated rename failure"))
                       (funcall orig-rename newname oldname
                                ok-if-already-exists))))
            (should-error (liberime--install-extracted tmpdir pkgdir)
                          :type 'error))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "old.yaml" rime-data))
                         "old"))
          (should (equal (liberime-download-test--read-bytes
                          (expand-file-name "nested/keep.yaml" rime-data))
                         "nested"))
          (should-not (file-exists-p (expand-file-name "new.yaml" rime-data)))
          (should-not (cl-some (lambda (f) (string-match-p "rime-data\\." f))
                               (directory-files pkgdir))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-shared-data-dir-prefers-package ()
  "A rime-data directory in the package dir shadows system guesses."
  (let ((dir (make-temp-file "liberime-dl-data" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "rime-data" dir) t)
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ;; Simulate a system guess that always returns a path.
                    ((symbol-function 'liberime-find-rime-data)
                     (lambda (&rest _) "/usr/share/rime-data")))
            (dolist (sys '(gnu/linux darwin windows-nt))
              (let ((system-type sys)
                    (liberime-shared-data-dir nil))
                (should (equal (liberime-get-shared-data-dir)
                               (expand-file-name "rime-data" dir)))))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-shared-data-dir-explicit-wins ()
  "An explicit `liberime-shared-data-dir' beats the package rime-data."
  (let ((dir (make-temp-file "liberime-dl-data2" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "rime-data" dir) t)
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir))))
            (let ((liberime-shared-data-dir "/usr/share/rime-data"))
              (should (equal (liberime-get-shared-data-dir)
                             "/usr/share/rime-data")))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-module-errors-without-platform ()
  "Downloading on an unsupported platform signals a user-error before prompting."
  (let ((dir (make-temp-file "liberime-dl-unsup" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name
                           (concat "liberime-core" (or module-file-suffix ".so"))
                           dir)
            (insert "existing"))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "Should not prompt"))))
            (let ((system-type 'berkeley-unix)
                  (system-configuration "x86_64-unknown-freebsd13.0")
                  (module-file-suffix ".so"))
              (should-error (liberime-download-module)
                            :type 'user-error))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-download-module-errors-readonly-dir ()
  "Downloading into a non-writable package directory signals a user-error."
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((dir (make-temp-file "liberime-dl-ro" t)))
    (unwind-protect
        (progn
          (set-file-modes dir #o555)
          ;; Skip if running as root where mode 0555 is still writable.
          (skip-unless (not (file-writable-p dir)))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'liberime--download-file)
                     (lambda (&rest _) (error "Should not attempt download"))))
            (let ((system-type 'gnu/linux)
                  (system-configuration "x86_64-pc-linux-gnu")
                  (module-file-suffix ".so"))
              (should-error (liberime-download-module "v0.0.12")
                            :type 'user-error))))
      (set-file-modes dir #o755)
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-ask-download ()
  "First use with `liberime-module-auto-install' set to `ask' downloads on ?d."
  (let ((dir (make-temp-file "liberime-dl-ask" t))
        (prompt-seen nil)
        (choices-seen nil)
        (downloaded nil)
        (started nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" dir) t)
          (let ((noninteractive nil)
                (liberime-auto-build nil)
                (liberime-module-auto-install 'ask)
                (system-type 'gnu/linux)
                (system-configuration "x86_64-pc-linux-gnu")
                (module-file-suffix ".so"))
            (cl-letf (((symbol-function 'liberime-get-library-directory)
                       (lambda () (file-name-as-directory dir)))
                      ((symbol-function 'liberime--release-tag)
                       (lambda (&optional _noerror) "v0.0.12"))
                      ((symbol-function 'liberime--try-require-core)
                       (lambda () downloaded))
                      ((symbol-function 'liberime--download-and-install-module)
                       (lambda (pkg tag)
                         (setq downloaded (list pkg tag))
                         t))
                      ((symbol-function 'liberime--start)
                       (lambda () (setq started t)))
                      ((symbol-function 'read-char-choice)
                       (lambda (prompt chars)
                         (setq prompt-seen prompt
                               choices-seen chars)
                         ?d)))
              (liberime-load)
              (should (equal choices-seen '(?d ?b ?s)))
              (should (string-match-p "liberime-v0\\.0\\.12-linux-x86_64\\.tar\\.gz"
                                      prompt-seen))
              (should (equal downloaded (list (file-name-as-directory dir) "v0.0.12")))
              (should started))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-ask-build ()
  "Choosing ?b in the install prompt triggers `liberime-build' and aborts caller."
  (let ((dir (make-temp-file "liberime-dl-ask-b" t))
        (built nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" dir) t)
          (let ((noninteractive nil)
                (liberime-auto-build nil)
                (liberime-module-auto-install 'ask)
                (system-type 'gnu/linux)
                (system-configuration "x86_64-pc-linux-gnu")
                (module-file-suffix ".so"))
            (cl-letf (((symbol-function 'liberime-get-library-directory)
                       (lambda () (file-name-as-directory dir)))
                      ((symbol-function 'liberime--release-tag)
                       (lambda (&optional _noerror) "v0.0.12"))
                      ((symbol-function 'liberime--try-require-core)
                       (lambda () nil))
                      ((symbol-function 'liberime-build)
                       (lambda () (setq built t)))
                      ((symbol-function 'read-char-choice)
                       (lambda (_prompt _chars) ?b)))
              (should-error (liberime-load) :type 'user-error)
              (should built))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-ask-skip ()
  "Choosing ?s signals `user-error' cleanly and prompts again on the next call."
  (let ((dir (make-temp-file "liberime-dl-ask-s" t))
        (prompts 0)
        (help-shown nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" dir) t)
          (let ((noninteractive nil)
                (liberime-auto-build nil)
                (liberime-module-auto-install 'ask)
                (system-type 'gnu/linux)
                (system-configuration "x86_64-pc-linux-gnu")
                (module-file-suffix ".so"))
            (cl-letf (((symbol-function 'liberime-get-library-directory)
                       (lambda () (file-name-as-directory dir)))
                      ((symbol-function 'liberime--release-tag)
                       (lambda (&optional _noerror) "v0.0.12"))
                      ((symbol-function 'liberime--try-require-core)
                       (lambda () nil))
                      ((symbol-function 'liberime--show-load-help)
                       (lambda () (setq help-shown t)))
                      ((symbol-function 'read-char-choice)
                       (lambda (_prompt _chars)
                         (setq prompts (1+ prompts))
                         ?s)))
              (should-error (liberime-load) :type 'user-error)
              (should (= prompts 1))
              (should-not help-shown)
              ;; Subsequent attempts prompt again.
              (should-error (liberime-load) :type 'user-error)
              (should (= prompts 2)))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-ask-unsupported-omits-download ()
  "On platforms without a pre-built binary, the prompt omits [d]."
  (let ((dir (make-temp-file "liberime-dl-ask-bsd" t))
        (choices-seen nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "src" dir) t)
          (let ((noninteractive nil)
                (liberime-auto-build nil)
                (liberime-module-auto-install 'ask)
                (system-type 'berkeley-unix)
                (system-configuration "x86_64-unknown-freebsd13.0")
                (module-file-suffix ".so"))
            (cl-letf (((symbol-function 'liberime-get-library-directory)
                       (lambda () (file-name-as-directory dir)))
                      ((symbol-function 'liberime--release-tag)
                       (lambda (&optional _noerror) "v0.0.12"))
                      ((symbol-function 'liberime--try-require-core)
                       (lambda () nil))
                      ((symbol-function 'read-char-choice)
                       (lambda (_prompt chars)
                         (setq choices-seen chars)
                         ?s)))
              (should-error (liberime-load) :type 'user-error)
              (should (equal choices-seen '(?b ?s))))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-download-mode ()
  "Setting `liberime-module-auto-install' to `download' downloads without prompting."
  (let ((dir (make-temp-file "liberime-dl-auto" t))
        (downloaded nil)
        (started nil))
    (unwind-protect
        (let ((noninteractive nil)
              (liberime-auto-build nil)
              (liberime-module-auto-install 'download)
              (system-type 'gnu/linux)
              (system-configuration "x86_64-pc-linux-gnu")
              (module-file-suffix ".so"))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'liberime--release-tag)
                     (lambda (&optional _noerror) "v0.0.12"))
                    ((symbol-function 'liberime--try-require-core)
                     (lambda () downloaded))
                    ((symbol-function 'liberime--download-and-install-module)
                     (lambda (_pkg _tag) (setq downloaded t)))
                    ((symbol-function 'liberime--start)
                     (lambda () (setq started t)))
                    ((symbol-function 'read-char-choice)
                     (lambda (&rest _) (error "Should not prompt"))))
            (liberime-load)
            (should downloaded)
            (should started)))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-download-load-failure ()
  "A downloaded module that still fails to load reports only the load failure."
  (let ((dir (make-temp-file "liberime-dl-load-fail" t)))
    (unwind-protect
        (let ((noninteractive nil)
              (liberime-auto-build nil)
              (liberime-module-auto-install 'download)
              (system-type 'gnu/linux)
              (system-configuration "x86_64-pc-linux-gnu")
              (module-file-suffix ".so"))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'liberime--release-tag)
                     (lambda (&optional _noerror) "v0.0.12"))
                    ((symbol-function 'liberime--try-require-core)
                     (lambda () nil))
                    ((symbol-function 'liberime--download-and-install-module)
                     (lambda (_pkg _tag) t))
                    ((symbol-function 'liberime--show-load-help)
                     (lambda () nil)))
            (let ((err (should-error (liberime-load) :type 'user-error)))
              (should (equal (error-message-string err)
                             "Liberime: module downloaded but could not be loaded")))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-download-preserves-user-error ()
  "A `user-error' raised by the download helper is re-signaled unwrapped."
  (let ((dir (make-temp-file "liberime-dl-user-error" t)))
    (unwind-protect
        (let ((noninteractive nil)
              (liberime-auto-build nil)
              (liberime-module-auto-install 'download)
              (system-type 'gnu/linux)
              (system-configuration "x86_64-pc-linux-gnu")
              (module-file-suffix ".so"))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'liberime--release-tag)
                     (lambda (&optional _noerror) "v0.0.12"))
                    ((symbol-function 'liberime--try-require-core)
                     (lambda () nil))
                    ((symbol-function 'liberime--download-and-install-module)
                     (lambda (_pkg _tag)
                       (user-error "Liberime: no pre-built module for platform %s"
                                   "berkeley-unix"))))
            (let ((err (should-error (liberime-load) :type 'user-error)))
              (should (equal (error-message-string err)
                             "Liberime: no pre-built module for platform berkeley-unix")))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-download-wraps-other-errors ()
  "A non-`user-error' download failure is wrapped with build advice."
  (let ((dir (make-temp-file "liberime-dl-error" t)))
    (unwind-protect
        (let ((noninteractive nil)
              (liberime-auto-build nil)
              (liberime-module-auto-install 'download)
              (system-type 'gnu/linux)
              (system-configuration "x86_64-pc-linux-gnu")
              (module-file-suffix ".so"))
          (cl-letf (((symbol-function 'liberime-get-library-directory)
                     (lambda () (file-name-as-directory dir)))
                    ((symbol-function 'liberime--release-tag)
                     (lambda (&optional _noerror) "v0.0.12"))
                    ((symbol-function 'liberime--try-require-core)
                     (lambda () nil))
                    ((symbol-function 'liberime--download-and-install-module)
                     (lambda (_pkg _tag) (error "connection reset"))))
            (let ((err (should-error (liberime-load) :type 'user-error)))
              (should (equal (error-message-string err)
                             (concat "Liberime: download failed (connection reset).  "
                                     "Try M-x liberime-build to build from source"))))))
      (delete-directory dir t))))

(ert-deftest liberime-download-test-auto-install-no-prompt-at-require ()
  "Calling `liberime-load' with NO-PROMPT never prompts or downloads."
  (let ((noninteractive nil)
        (liberime-auto-build nil)
        (liberime-module-auto-install 'ask)
        (liberime-verbose nil))
    (cl-letf (((symbol-function 'liberime--try-require-core)
               (lambda () nil))
              ((symbol-function 'read-char-choice)
               (lambda (&rest _) (error "Should not prompt at require time")))
              ((symbol-function 'liberime--download-and-install-module)
               (lambda (&rest _) (error "Should not download at require time")))
              ((symbol-function 'liberime--show-load-help)
               (lambda () (error "Should not pop up help buffer when auto-install is set"))))
      (liberime-load t))))

(ert-deftest liberime-download-test-auto-install-legacy-auto-build ()
  "Legacy `liberime-auto-build' still triggers `liberime-build' even with NO-PROMPT."
  (let ((liberime-auto-build t)
        (built nil))
    (cl-letf (((symbol-function 'liberime--try-require-core)
               (lambda () nil))
              ((symbol-function 'liberime-build)
               (lambda () (setq built t))))
      (liberime-load t)
      (should built))))

;; Module-independent source checks live here so they also run without librime.
(ert-deftest liberime-download-test-package-requires-declares-when-let ()
  "`Package-Requires' declares 26.1, the version that provides `when-let*'."
  (let* ((lib (locate-library "liberime"))
         (el (if (and lib (string-suffix-p ".el" lib))
                 lib
               (expand-file-name "liberime.el" (file-name-directory lib)))))
    (with-temp-buffer
      (insert-file-contents el)
      (let ((req (lm-header "package-requires")))
        (should req)
        (should (string-match "emacs[ \t]+\"\\([0-9.]+\\)\"" req))
        (should (version<= "26.1" (match-string 1 req)))))))

(provide 'liberime-download-test)
;;; liberime-download-test.el ends here
