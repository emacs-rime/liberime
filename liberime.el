;;; liberime.el --- Rime elisp binding    -*- lexical-binding: t; -*-

;; Author: A.I.
;; URL: https://github.com/merrickluo/liberime
;; Version: 0.0.12
;; Package-Requires: ((emacs "26.1"))
;; Keywords: convenience, Chinese, input-method, rime

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 675 Mass Ave, Cambridge, MA 02139, USA.

;;; Commentary:

;; A Emacs dynamic module provide librime bindings for Emacs.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(defcustom liberime-after-start-hook nil
  "List of functions to be called after liberime start."
  :group 'liberime
  :type 'hook)


(defcustom liberime-module-file nil
  "Liberime module file on the system.
When it is nil, librime will auto search module in many path."
  :group 'liberime
  :type 'file)

(defcustom liberime-shared-data-dir nil
  "Data directory on the system.

More info: https://github.com/rime/home/wiki/SharedData"
  :group 'liberime
  :type 'file)

(defcustom liberime-user-data-dir
  (locate-user-emacs-file "rime/")
  "Data directory on the user home directory."
  :group 'liberime
  :type 'file)

(defcustom liberime-auto-build nil
  "If set to t, try build when module file not found in the system.
Consider setting `liberime-module-auto-install' instead."
  :group 'liberime
  :type 'boolean)

(defcustom liberime-module-auto-install 'ask
  "What to do when the `liberime-core' module is missing on first use.
This is consulted when `liberime-load' is called after startup (such
as when activating an input method like `rimel' or running
`\\[liberime-load]'), never during `(require \\='liberime)' or
byte-compilation.

- `ask'      - prompt with a choice to download, build, or skip (default).
- `download' - automatically download a pre-built binary from GitHub releases.
- `build'    - automatically build from source via `liberime-build'.
- nil        - do nothing beyond showing the `*liberime load*' help buffer.

For backwards compatibility, a non-nil `liberime-auto-build' still
triggers `liberime-build' immediately."
  :group 'liberime
  :type '(choice (const :tag "Ask interactively" ask)
                 (const :tag "Download pre-built binary" download)
                 (const :tag "Build from source" build)
                 (const :tag "Do nothing (show help buffer)" nil)))

(defcustom liberime-download-timeout 300
  "Seconds to wait for a module download before giving up.
Passed to `url-retrieve-synchronously' by `liberime--download-file'.
Raise it on slow or proxied links."
  :group 'liberime
  :type 'integer)

(defconst liberime--releases-url
  "https://github.com/emacs-rime/liberime/releases"
  "Base URL of the liberime GitHub releases.")

(defvar url-request-method)
(defvar url-show-status)
(declare-function lm-version "lisp-mnt")
(declare-function url-retrieve-synchronously "url")
(declare-function zlib-decompress-region "decompress.c")

(defun liberime--normalize-release-tag (tag)
  "Trim TAG and prepend \"v\" when it starts with a digit."
  (let ((trimmed (string-trim tag)))
    (if (string-match-p "\\`[0-9]" trimmed)
        (concat "v" trimmed)
      trimmed)))

(defun liberime--release-tag (&optional noerror)
  "Return the release tag matching this liberime.el version.
The tag is derived from the Version header of liberime.el, so an
installed package downloads the binary cut for the same release.
When NOERROR is non-nil, return nil instead of signaling an error
if the version cannot be determined."
  (require 'lisp-mnt)
  (let* ((file (or (locate-library "liberime.el")
                   (when (and load-file-name
                              (string-equal "liberime.el"
                                            (file-name-nondirectory load-file-name)))
                     load-file-name)
                   (when (and buffer-file-name
                              (string-equal "liberime.el"
                                            (file-name-nondirectory buffer-file-name)))
                     buffer-file-name)))
         (version (and file (lm-version file))))
    (if version
        (liberime--normalize-release-tag version)
      (unless noerror
        (user-error "Liberime: cannot determine the package version; use C-u to pick a release tag")))))

(defun liberime--resolve-download-tag (version)
  "Resolve VERSION argument of `liberime-download-module' to a release tag."
  (cond
   ((stringp version)
    (let ((tag (liberime--normalize-release-tag version)))
      (when (string-empty-p tag)
        (user-error "Liberime: release tag cannot be empty"))
      tag))
   (version
    (let* ((default (liberime--release-tag t))
           (prompt (if default
                       (format "Release tag (default %s): " default)
                     "Release tag (e.g. v0.0.12): "))
           (input (liberime--normalize-release-tag
                   (read-string prompt nil nil default))))
      (when (string-empty-p input)
        (user-error "Liberime: release tag cannot be empty"))
      input))
   (t
    (liberime--release-tag))))

(defun liberime--module-platform ()
  "Return the CI platform identifier for the current system.
This is the middle component of release archive names, e.g.
\"linux-x86_64\".  Return nil when the platform has no pre-built
archive."
  (let ((arch (car (split-string system-configuration "-"))))
    (cl-case system-type
      (gnu/linux (pcase arch
                   ((or "x86_64" "amd64") "linux-x86_64")
                   ((or "aarch64" "arm64") "linux-aarch64")
                   ((pred (lambda (a) (string-prefix-p "arm" a)))
                    "linux-armhf")))
      (darwin (cond
               ((string-prefix-p "x86_64" arch) "macos-x86_64")
               ((or (string-prefix-p "aarch64" arch)
                    (string-prefix-p "arm64" arch))
                "macos-arm64")))
      (windows-nt (cond
                   ((string-prefix-p "x86_64" arch) "windows-ucrt-x86_64")
                   ((or (string-prefix-p "aarch64" arch)
                        (string-prefix-p "arm64" arch))
                    "windows-clang-arm64"))))))

(defun liberime--module-asset-name (tag)
  "Return the release archive name for the current platform at TAG.
TAG is a git release tag like \"v0.0.12\".  On Windows the archive
bundled with librime and its dependencies is used.  Return nil when
the platform has no pre-built archive."
  (when-let* ((platform (liberime--module-platform)))
    (format "liberime-%s-%s%s.%s" tag platform
            (if (eq system-type 'windows-nt) "-with-deps" "")
            (if (eq system-type 'windows-nt) "zip" "tar.gz"))))

(defun liberime--module-download-url (asset tag)
  "Return the download URL for release archive ASSET at TAG."
  (format "%s/download/%s/%s" liberime--releases-url tag asset))

(defun liberime--download-file (url dest)
  "Download URL to DEST, returning t on success or signaling an error.
Writes to a sibling temp file and renames it into place once the
download completes, so a partial download never replaces an existing
file.  The wait for a response is bounded by
`liberime-download-timeout'."
  (require 'url-vars)
  (let* ((url-request-method "GET")
         (url-show-status nil)
         (tmp (make-temp-name (concat dest ".tmp.")))
         (done nil)
         (reason nil))
    (unwind-protect
        (let ((buf (url-retrieve-synchronously url t t liberime-download-timeout)))
          (if (not buf)
              (setq reason "no response")
            (unwind-protect
                (with-current-buffer buf
                  (set-buffer-multibyte nil)
                  (goto-char (point-min))
                  (let ((status (string-trim-right
                                 (buffer-substring-no-properties
                                  (point-min) (line-end-position)))))
                    (if (not (looking-at "HTTP/[0-9.]+ 200\\b"))
                        (setq reason (if (string-empty-p status)
                                         "invalid HTTP response"
                                       status))
                      (if (not (re-search-forward "\r?\n\r?\n" nil t))
                          (setq reason "malformed HTTP headers")
                        (if (>= (point) (point-max))
                            (setq reason "empty response body")
                          (let ((coding-system-for-write 'no-conversion))
                            (write-region (point) (point-max) tmp nil 'silent)
                            (rename-file tmp dest t)
                            (setq done t)))))))
              (when (buffer-live-p buf)
                (kill-buffer buf)))))
      (unless done
        (when (file-exists-p tmp)
          (ignore-errors (delete-file tmp)))))
    (unless done
      (error "Liberime: download failed (%s): %s" (or reason "unknown error") url))
    t))

(defun liberime--safe-extract-path (relpath dir)
  "Resolve RELPATH inside DIR, signaling an error if it escapes DIR."
  (when (or (file-name-absolute-p relpath)
            (string-match-p "\\`[A-Za-z]:" relpath))
    (error "Liberime: unsafe archive path %s" relpath))
  (let* ((root (file-name-as-directory (expand-file-name dir)))
         (target (expand-file-name relpath root)))
    (unless (string-prefix-p root target)
      (error "Liberime: unsafe archive path %s" relpath))
    target))

(defun liberime--tar-octal (offset len)
  "Read an octal integer from the current buffer at OFFSET (0-based)."
  (string-to-number
   (buffer-substring-no-properties (1+ offset) (+ 1 offset len))
   8))

(defun liberime--tar-string (pos len)
  "Read a NUL-terminated string from POS (1-based) of at most LEN bytes."
  (let ((raw (buffer-substring-no-properties pos (+ pos len))))
    (if (string-match "\\`\\([^\0]*\\)" raw)
        (match-string 1 raw)
      "")))

(defun liberime--untar-buffer (dir)
  "Extract the tar archive in the current unibyte buffer into DIR.
Regular members are written under DIR with their single top-level
directory stripped; other members are skipped.  Pure Elisp."
  (let ((pos (point-min))
        (max (point-max)))
    (while (<= (+ pos 512) max)
      (let ((name (liberime--tar-string pos 100)))
        (if (string-empty-p name)
            (setq pos max)                ; zero block: end of archive
          (let* ((ustar (string-prefix-p
                         "ustar"
                         (buffer-substring-no-properties (+ pos 257) (+ pos 263))))
                 (prefix (if ustar (liberime--tar-string (+ pos 345) 155) ""))
                 (full-name (if (string-empty-p prefix)
                                name
                              (concat prefix "/" name)))
                 (size (liberime--tar-octal (+ (1- pos) 124) 12))
                 (type (char-after (+ pos 156)))
                 (data-start (+ pos 512))
                 (data-end (+ data-start size)))
            (when (> data-end max)
              (error "Liberime: truncated tar archive at %s" full-name))
            (when (and (memq type '(?0 ?\C-@))
                       (string-match "\\`[^/]+/\\(.+\\)\\'" full-name))
              (let ((file (liberime--safe-extract-path (match-string 1 full-name) dir)))
                (make-directory (file-name-directory file) t)
                (let ((coding-system-for-write 'no-conversion))
                  (write-region data-start data-end file nil 'silent))))
            (setq pos (+ data-start (* 512 (ceiling size 512))))))))))

(defun liberime--extract-tar-gz (archive dest)
  "Extract tar.gz ARCHIVE into DEST, stripping the top-level directory."
  (unless (fboundp 'zlib-decompress-region)
    (error "Liberime: this Emacs lacks zlib support, cannot extract %s" archive))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally archive)
    (unless (zlib-decompress-region (point-min) (point-max))
      (error "Liberime: failed to decompress %s" archive))
    (liberime--untar-buffer (expand-file-name dest)))
  t)

(defsubst liberime--zip-u16 (base offset)
  "Read a little-endian u16 from the current buffer at BASE+OFFSET (0-based)."
  (+ (char-after (+ 1 base offset))
     (* 256 (char-after (+ 2 base offset)))))

(defsubst liberime--zip-u32 (base offset)
  "Read a little-endian u32 from the current buffer at BASE+OFFSET (0-based)."
  (+ (liberime--zip-u16 base offset)
     (* 65536 (liberime--zip-u16 base (+ offset 2)))))

(defconst liberime--crc32-table
  (let ((table (make-vector 256 0)))
    (dotimes (i 256)
      (let ((c i))
        (dotimes (_ 8)
          (setq c (if (= (logand c 1) 1)
                      (logxor #xEDB88320 (ash c -1))
                    (ash c -1))))
        (aset table i c)))
    table)
  "CRC-32 lookup table for the reflected IEEE 802.3 polynomial.")

(defun liberime--crc32-region (start end)
  "Compute the IEEE 802.3 CRC-32 of unibyte buffer text between START and END."
  (let ((crc #xFFFFFFFF)
        (table liberime--crc32-table))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (setq crc (logxor (aref table (logand (logxor crc (char-after)) #xFF))
                          (ash crc -8)))
        (forward-char 1)))
    (logxor crc #xFFFFFFFF)))

(defun liberime--zip-le32-bytes (bytes)
  "Decode the 4-byte little-endian string BYTES as an integer."
  (+ (aref bytes 0)
     (ash (aref bytes 1) 8)
     (ash (aref bytes 2) 16)
     (ash (aref bytes 3) 24)))

(defun liberime--zip-member-data (dir name method lho csize crc-bytes usize-bytes)
  "Write the zip member NAME to DIR, from local header LHO with CSIZE bytes.
METHOD is the zip compression method (0 = stored, 8 = deflated).
CRC-BYTES and USIZE-BYTES are the 4-byte little-endian CRC-32 and
uncompressed size fields from the central directory entry.  Deflated
members are wrapped in a gzip header/trailer and inflated with Emacs's
builtin `zlib-decompress-region', so no external tools are required."
  (when (or (> (+ lho 30) (1- (point-max)))
            (not (string-equal
                  (buffer-substring-no-properties (1+ lho) (+ lho 5))
                  "PK\3\4")))
    (error "Liberime: invalid zip local header for %s" name))
  (let* ((l-name (liberime--zip-u16 lho 26))
         (l-extra (liberime--zip-u16 lho 28))
         (data-start (+ lho 30 l-name l-extra))
         (data-end (+ data-start csize))
         (file (liberime--safe-extract-path name dir)))
    (when (> (1+ data-end) (point-max))
      (error "Liberime: truncated zip archive at %s" name))
    (make-directory (file-name-directory file) t)
    (cond
     ((= method 0)
      (let ((usize (liberime--zip-le32-bytes usize-bytes))
            (expected-crc (liberime--zip-le32-bytes crc-bytes)))
        (unless (= csize usize)
          (error "Liberime: zip member %s size mismatch (%d != %d)"
                 name csize usize))
        (let ((actual-crc (liberime--crc32-region (1+ data-start) (1+ data-end))))
          (unless (= actual-crc expected-crc)
            (error "Liberime: zip member %s CRC mismatch" name))))
      (let ((coding-system-for-write 'no-conversion))
        (write-region (1+ data-start) (1+ data-end) file nil 'silent)))
     ((= method 8)
      (unless (fboundp 'zlib-decompress-region)
        (error "Liberime: this Emacs lacks zlib support, cannot extract %s" name))
      (let ((compressed (buffer-substring-no-properties
                         (1+ data-start) (1+ data-end))))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          ;; Wrap raw DEFLATE stream with a 10-byte gzip header and the
          ;; zip entry's CRC-32 + ISIZE trailer so `zlib-decompress-region'
          ;; inflates and checksum-verifies it in pure Elisp.
          (insert (unibyte-string #x1f #x8b #x08 0 0 0 0 0 0 #xff)
                  compressed
                  crc-bytes
                  usize-bytes)
          (unless (zlib-decompress-region (point-min) (point-max))
            (error "Liberime: failed to decompress zip member %s" name))
          (let ((coding-system-for-write 'no-conversion))
            (write-region (point-min) (point-max) file nil 'silent)))))
     (t (error "Liberime: unsupported zip compression method %d" method)))))

(defun liberime--unzip-buffer (archive dir)
  "Extract the zip archive in the current unibyte buffer into DIR."
  (let ((case-fold-search nil)
        (eocd-base nil))
    (goto-char (point-max))
    (while (and (not eocd-base)
                (re-search-backward "PK\5\6" nil t))
      (let ((base (1- (match-beginning 0))))
        (when (and (<= (+ base 22) (1- (point-max)))
                   (= (+ base 22 (liberime--zip-u16 base 20))
                      (1- (point-max))))
          (setq eocd-base base))))
    (unless eocd-base
      (error "Liberime: not a zip archive: %s" archive))
    (let ((cd-offset (liberime--zip-u32 eocd-base 16)))
      (goto-char (1+ cd-offset))
      (while (looking-at "PK\1\2")
        (let* ((base (1- (point)))
               (method (liberime--zip-u16 base 10))
               (crc-bytes (buffer-substring-no-properties (+ base 17) (+ base 21)))
               (csize (liberime--zip-u32 base 20))
               (usize-bytes (buffer-substring-no-properties (+ base 25) (+ base 29)))
               (name-len (liberime--zip-u16 base 28))
               (extra-len (liberime--zip-u16 base 30))
               (comment-len (liberime--zip-u16 base 32))
               (lho (liberime--zip-u32 base 42))
               (name (buffer-substring-no-properties
                      (+ base 47) (+ base 47 name-len))))
          (unless (string-suffix-p "/" name)
            (liberime--zip-member-data dir name method lho csize
                                       crc-bytes usize-bytes))
          (goto-char (+ (point) 46 name-len extra-len comment-len))))))
  t)

(defun liberime--extract-zip (archive dest)
  "Extract zip ARCHIVE into DEST."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally archive)
    (liberime--unzip-buffer archive (expand-file-name dest)))
  t)

(defun liberime--extract-archive (archive dest)
  "Extract release ARCHIVE (tar.gz or zip) into DEST.
For tar.gz archives the single top-level directory is stripped."
  (if (string-suffix-p ".zip" archive)
      (liberime--extract-zip archive dest)
    (liberime--extract-tar-gz archive dest)))

(defun liberime--copy-file-atomically (src dest &optional mode)
  "Copy SRC to DEST via a sibling temp file and atomic rename.
Replacing via rename avoids overwriting an already-loaded shared
library in place (which can crash Emacs on Unix).  When MODE is
non-nil, apply it to the file before renaming."
  (let* ((tmp (make-temp-name (concat dest ".tmp.")))
         (done nil))
    (unwind-protect
        (progn
          (copy-file src tmp t)
          (when mode
            (set-file-modes tmp mode))
          (rename-file tmp dest t)
          (setq done t))
      (unless done
        (when (file-exists-p tmp)
          (ignore-errors (delete-file tmp)))))))

(defun liberime--install-extracted (tmpdir package-dir)
  "Install the module files extracted under TMPDIR into PACKAGE-DIR.
The layout inside TMPDIR follows the release archives: lib/ holds the
module (bin/ on Windows), share/ holds auxiliary files.  A bin/
directory marks the archive as a Windows build.  The module is
installed as liberime-core`module-file-suffix' directly in
PACKAGE-DIR, where `liberime-load' finds it via `load-path'.  On
Windows all bundled DLLs in bin/ are installed next to it, and
share/rime-data becomes PACKAGE-DIR/rime-data.  Windows installs are
additive: DLLs from a previous release or toolchain that are absent
from the new archive (for example ucrt -> clang) stay in PACKAGE-DIR."
  (let* ((windows (file-directory-p (expand-file-name "bin" tmpdir)))
         (module-dir (if windows "bin" "lib"))
         (target-suffix (if windows ".dll" (or module-file-suffix ".so")))
         (suffixes (if windows
                       '(".dll")
                     (delete-dups (delq nil (list module-file-suffix ".dylib" ".so")))))
         (source (cl-find-if
                  #'file-exists-p
                  (mapcar (lambda (suffix)
                            (expand-file-name
                             (concat module-dir "/liberime-core" suffix)
                             tmpdir))
                          suffixes))))
    (unless source
      (error "Liberime: archive does not contain a liberime-core module"))
    (if (not windows)
        (liberime--copy-file-atomically
         source
         (expand-file-name (concat "liberime-core" target-suffix) package-dir)
         #o755)
      (let ((bin-dir (expand-file-name "bin" tmpdir)))
        (dolist (dll (directory-files bin-dir nil "\\.dll\\'"))
          (liberime--copy-file-atomically
           (expand-file-name dll bin-dir)
           (expand-file-name dll package-dir))))
      (let ((rime-data (expand-file-name "share/rime-data" tmpdir)))
        (when (file-directory-p rime-data)
          (let* ((dest (expand-file-name "rime-data" package-dir))
                 (tmp-dest (make-temp-name (concat dest ".tmp.")))
                 (backup nil)
                 (done nil))
            (unwind-protect
                (progn
                  (copy-directory rime-data tmp-dest)
                  (when (file-directory-p dest)
                    (let ((bak (make-temp-name (concat dest ".bak."))))
                      (rename-file dest bak)
                      (setq backup bak)))
                  (condition-case err
                      (progn
                        (rename-file tmp-dest dest)
                        (setq done t))
                    (error
                     (when (and backup
                                (file-directory-p backup)
                                (not (file-exists-p dest)))
                       (rename-file backup dest)
                       (setq backup nil))
                     (signal (car err) (cdr err))))
                  (when (and backup (file-directory-p backup))
                    (delete-directory backup t)
                    (setq backup nil)))
              (unless done
                (when (file-directory-p tmp-dest)
                  (ignore-errors (delete-directory tmp-dest t))))
              (when (and backup
                         (file-directory-p backup)
                         (not (file-exists-p dest)))
                (ignore-errors (rename-file backup dest))))))))))

(defun liberime--download-and-install-module (package-dir tag)
  "Download the pre-built module at TAG and install it into PACKAGE-DIR.
The archive is downloaded and extracted in a temporary directory; the
package directory is only modified after the extracted module has been
verified, so a failed download leaves an existing module untouched.
Return non-nil on success."
  (let ((asset (liberime--module-asset-name tag)))
    (unless asset
      (user-error "Liberime: no pre-built module for platform %s (%s)"
                  system-type system-configuration))
    (let* ((url (liberime--module-download-url asset tag))
           (tmpdir (make-temp-file "liberime-download" t))
           (archive (expand-file-name asset tmpdir)))
      (unwind-protect
          (progn
            (message "Liberime: downloading %s ..." url)
            (liberime--download-file url archive)
            (message "Liberime: extracting %s ..." asset)
            (liberime--extract-archive archive tmpdir)
            (liberime--install-extracted tmpdir package-dir)
            (message "Liberime: module %s installed in %s" tag package-dir)
            t)
        (delete-directory tmpdir t)))))

;;;###autoload
(defun liberime-download-module (&optional version)
  "Download a pre-built liberime-core module from GitHub releases.
The module is installed as liberime-core`module-file-suffix' in the
liberime package directory, where `liberime-load' finds it via
`load-path'; no `liberime-module-file' setup is needed.  Note that
reinstalling or upgrading the liberime package may remove the
downloaded file; run this command again in that case.

VERSION controls which release tag to download:
- nil (default): use the tag matching the installed liberime package's
  Version header, so the binary always matches the elisp.
- A string: use that release tag (a leading \"v\" is added if omitted).
- Any other non-nil value (such as a prefix argument `C-u'): prompt
  interactively for a release tag.

On Windows the archive bundled with librime and the rime schema data
is used; `liberime-get-shared-data-dir' picks up the installed
rime-data automatically.  Installation is additive: DLLs left over
from a previous release or toolchain (for example ucrt -> clang) stay
in the package directory and are not removed.  They are unused and
harmless, but can be deleted manually."
  (interactive "P")
  (unless module-file-suffix
    (user-error "Liberime: this Emacs does not support dynamic modules"))
  (unless (liberime--module-platform)
    (user-error "Liberime: no pre-built module for platform %s (%s)"
                system-type system-configuration))
  (let ((package-dir (or (liberime-get-library-directory)
                         (user-error "Liberime: cannot locate the package directory"))))
    (unless (file-writable-p package-dir)
      (user-error "Liberime: package directory %s is not writable" package-dir))
    (let* ((tag (liberime--resolve-download-tag version))
           (module (expand-file-name
                    (concat "liberime-core" module-file-suffix) package-dir)))
      (when (and (file-exists-p module)
                 (not (yes-or-no-p
                       (format "Module already exists at %s.  Re-download? " module))))
        (user-error "Cancelled"))
      (liberime--download-and-install-module package-dir tag)
      (when (and liberime-module-file
                 (not (equal (expand-file-name liberime-module-file)
                             (expand-file-name module))))
        (message "Liberime: note that `liberime-module-file' (%s) takes precedence over %s"
                 liberime-module-file module))
      (if (featurep 'liberime-core)
          (message "Liberime: module downloaded.  Restart Emacs to load the new version")
        (liberime-load)
        (when (featurep 'liberime-core)
          (message "Liberime: module downloaded and loaded successfully"))))))

(defcustom liberime-load-on-require t
  "If non-nil, load the module and start rime when this file is loaded.
When nil, loading `liberime' only defines things; you then call
`liberime-load' yourself after setting `liberime-user-data-dir',
`liberime-module-file' and friends.  This helps when a third-party
package (e.g. pyim) issues the `require', so you cannot wrap it in a
`let' to bind those variables around load time."
  :group 'liberime
  :type 'boolean)

(defcustom liberime-verbose t
  "If non-nil, echo progress messages while starting rime."
  :group 'liberime
  :type 'boolean)

(defvar liberime-select-schema-timer nil
  "Timer used by `liberime-select-schema'.")

(defvar liberime-current-schema nil
  "The rime schema set by `liberime-select-schema'.")

(declare-function liberime-clear-composition "ext:src/liberime-core.c")
(declare-function liberime-commit-composition "ext:src/liberime-core.c")
(declare-function liberime-finalize "ext:src/liberime-core.c")
(declare-function liberime-get-commit "ext:src/liberime-core.c")
(declare-function liberime-get-context "ext:src/liberime-core.c")
(declare-function liberime-get-input "ext:src/liberime-core.c")
(declare-function liberime-get-schema-config "ext:src/liberime-core.c")
(declare-function liberime-get-schema-list "ext:src/liberime-core.c")
(declare-function liberime-get-option "ext:src/liberime-core.c")
(declare-function liberime-set-option "ext:src/liberime-core.c")
(declare-function liberime-get-state-label "ext:src/liberime-core.c")
(declare-function liberime-get-switches "ext:src/liberime-core.c")
(declare-function liberime-get-status "ext:src/liberime-core.c")
(declare-function liberime-get-sync-dir "ext:src/liberime-core.c")
(declare-function liberime-get-user-config "ext:src/liberime-core.c")
(declare-function liberime-process-key "ext:src/liberime-core.c")
(declare-function liberime-simulate-key-sequence "ext:src/liberime-core.c")
(declare-function liberime-event-to-key-sequence "ext:src/liberime-core.c")
(declare-function liberime-process-event "ext:src/liberime-core.c")
(declare-function liberime-search "ext:src/liberime-core.c")
(declare-function liberime-get-candidates "ext:src/liberime-core.c")
(declare-function liberime-select-candidate "ext:src/liberime-core.c")
(declare-function liberime-select-schema "ext:src/liberime-core.c")
(declare-function liberime-set-schema-config "ext:src/liberime-core.c")
(declare-function liberime-set-user-config "ext:src/liberime-core.c")
(declare-function liberime-start "ext:src/liberime-core.c")
(declare-function liberime-sync-user-data "ext:src/liberime-core.c")

(defun liberime-get-library-directory ()
  "Return the liberime package direcory."
  (let ((file (or (locate-library "liberime")
                  (locate-library "liberime-config"))))
    (when (and file (file-exists-p file))
      (file-name-directory file))))

(defun liberime-find-rime-data (parent-dirs &optional names)
  "Find directories listed in NAMES from PARENT-DIRS.

if NAMES is nil, \"rime-data\" as fallback."
  (cl-some (lambda (parent)
             (cl-some (lambda (name)
                        (let ((dir (expand-file-name name parent)))
                          (when (file-directory-p dir)
                            dir)))
                      (or names '("rime-data"))))
           (remove nil (if (fboundp 'xdg-data-dirs)
                           `(,@parent-dirs ,@(xdg-data-dirs))
                         parent-dirs))))

(defun liberime-get-shared-data-dir ()
  "Return shared data directory."
  (or liberime-shared-data-dir
      ;; Data from a downloaded "with-deps" archive.
      (when-let* ((libdir (liberime-get-library-directory))
                  (data-dir (expand-file-name "rime-data" libdir))
                  ((file-directory-p data-dir)))
        data-dir)
      ;; Guess
      (cl-case system-type
        (gnu/linux
         (liberime-find-rime-data
          '("/usr/share/local"
            "/usr/share"
            ;; GuixOS support
            "~/.guix-home/profile/share"
            "~/.guix-profile/share"
            "/run/current-system/profile/share")))
        (darwin
         "/Library/Input Methods/Squirrel.app/Contents/SharedSupport")
        (windows-nt
         (liberime-find-rime-data
          (list
           (let ((file (executable-find "emacs")))
             (when (and file (file-exists-p file))
               (expand-file-name
                (concat (file-name-directory file)
                        "../share"))))
           "c:/" "d:/" "e:/" "f:/" "g:/")
          '("rime-data"
            "msys32/mingw32/share/rime-data"
            "msys64/mingw64/share/rime-data"))))
      ;; Fallback to user data dir.
      (liberime-get-user-data-dir)))

(defun liberime-get-user-data-dir ()
  "Return user data directory, create it if necessary."
  (let ((directory (expand-file-name liberime-user-data-dir)))
    (ignore-errors
      (make-directory directory t)
      directory)))

(declare-function w32-shell-execute "w32fns")

(defun liberime-open-directory (directory)
  "Open DIRECTORY with external app."
  (let ((directory (expand-file-name directory)))
    (when (file-directory-p directory)
      (cond ((string-equal system-type "windows-nt")
             (w32-shell-execute "open" directory))
            ((string-equal system-type "darwin")
             (start-process "" nil "open" directory))
            ((string-equal system-type "gnu/linux")
             (let ((process-connection-type nil))
               (start-process "" nil "xdg-open" directory)))))))

;;;###autoload
(defun liberime-open-user-data-dir ()
  "Open user data dir with external app."
  (interactive)
  (let ((user-dir (liberime-get-user-data-dir)))
    (when user-dir
      (liberime-open-directory user-dir))))

;;;###autoload
(defun liberime-open-shared-data-dir ()
  "Open shared data dir with external app."
  (interactive)
  (let ((shared-dir (liberime-get-shared-data-dir)))
    (when shared-dir
      (liberime-open-directory shared-dir))))

;;;###autoload
(defun liberime-open-package-directory ()
  "Open liberime library directory with external app."
  (interactive)
  (let ((library-dir (liberime-get-library-directory)))
    (when library-dir
      (liberime-open-directory library-dir))))

;;;###autoload
(defun liberime-open-package-readme ()
  "Open liberime library README.org."
  (interactive)
  (let ((library-dir (liberime-get-library-directory)))
    (when library-dir
      (find-file (concat library-dir "README.org")))))

;;;###autoload
(defun liberime-build ()
  "Build liberime-core module."
  (interactive)
  (let ((buffer (get-buffer-create "*liberime build help*"))
        (dir (liberime-get-library-directory)))
    (if (not (and dir (file-directory-p dir)))
        (message "Liberime: library directory is not found.")
      (message "Liberime: start build liberime-core module ...")
      (with-current-buffer buffer
        (erase-buffer)
        (insert "* Liberime build help")
        (unless module-file-suffix
          (insert "** Your emacs do not support dynamic module.\n"))
        (unless (executable-find "gcc")
          (insert "** You should install gcc."))
        (unless (executable-find "make")
          (insert "** You should install make.")))
      (let ((default-directory dir)
            (makefile
             (concat
              (if (eq system-type 'windows-nt)
                  "LIBRIME = -llibrime\n"
                "LIBRIME = -lrime\n")
              (concat
               "CC = gcc\n"
               "LDFLAGS = -shared\n"
               "SRC = src\n"
               "SOURCES = $(wildcard $(SRC)/*.c)\n"
               "OBJS = $(patsubst %.c, %.o, $(SOURCES))\n")
              (format "TARGET = $(SRC)/liberime-core%s\n" (or module-file-suffix ".so"))
              (let* ((path (replace-regexp-in-string
                            "/share/emacs/.*" ""
                            (or (locate-library "files") "/usr")))
                     (include-dir (concat (file-name-as-directory path) "include/")))
                (if (file-exists-p (concat include-dir "emacs-module.h"))
                    (concat "CFLAGS = -fPIC -O2 -Wall -DHAVE_RIME_API -I " include-dir "\n")
                  (concat "CFLAGS = -fPIC -O2 -Wall -DHAVE_RIME_API -I emacs-module/" (number-to-string emacs-major-version) "\n")))
              (let ((p (getenv "RIME_PATH")))
                (if p
                    (concat "CFLAGS += -I " p "/src/\n"
                            "LDFLAGS += -L " p "/build/lib/ \n"
                            "LDFLAGS += -L " p "/build/lib/Release/\n"
                            "LDFLAGS += -L " p "/dist/lib\n"
                            "LDFLAGS += -Wl,-rpath," p "/build/lib/\n"
                            "LDFLAGS += -Wl,-rpath," p "/build/lib/Release\n"
                            "LDFLAGS += -Wl,-rpath," p "/dist/lib\n")
                  "\n"))
              (concat
               ".PHONY:all objs\n"
               "all:$(TARGET)\n"
               "objs:$(OBJS)\n"
               "$(TARGET):$(OBJS)\n"
               "	$(CC) $(OBJS) $(LDFLAGS) $(LIBRIME) $(LIBS) -o $@"))))
        (with-temp-buffer
          (insert makefile)
          (write-region (point-min) (point-max) (concat dir "Makefile-liberime-build") nil :silent))
        (set-process-sentinel
         (start-process "liberime-build" "*liberime build*"
                        "make" "liberime-build")
         (lambda (proc _event)
           (when (eq 'exit (process-status proc))
             (if (= 0 (process-exit-status proc))
                 (progn (liberime-load)
                        (message "Liberime: load liberime-core module successful."))
               (pop-to-buffer buffer)
               (error "Liberime: building failed with exit code %d" (process-exit-status proc))))))))))

(defun liberime-workable-p ()
  "Return t when liberime can work."
  (featurep 'liberime-core))

(defun liberime--start ()
  "Start liberime."
  (let ((shared-dir (liberime-get-shared-data-dir))
        (user-dir (liberime-get-user-data-dir)))
    (when (and shared-dir user-dir)
      (when liberime-verbose
        (message "Liberime: start with shared dir: %S" shared-dir)
        (message "Liberime: start with user dir: %S" user-dir))
      (liberime-start shared-dir user-dir)
      (when liberime-current-schema
        (liberime-try-select-schema liberime-current-schema))
      (run-hooks 'liberime-after-start-hook))))

(defun liberime--try-require-core ()
  "Try to load `liberime-core' from `liberime-module-file' or package dir.
Return non-nil if `liberime-core' is now loaded."
  (when (and liberime-module-file
             (file-exists-p liberime-module-file)
             (not (featurep 'liberime-core)))
    (load-file liberime-module-file))
  (let* ((libdir (liberime-get-library-directory))
         (load-path
          (list libdir
                (concat libdir "src")
                (concat libdir "build"))))
    (require 'liberime-core nil t))
  (featurep 'liberime-core))

(defun liberime--show-load-help ()
  "Display the `*liberime load*' help buffer."
  (let ((buf (get-buffer-create "*liberime load*")))
    (with-current-buffer buf
      (erase-buffer)
      (insert "Liberime: Fail to load liberime-core module, try to run command:\n")
      (insert "  M-x liberime-download-module  - download a pre-built module\n")
      (insert "  M-x liberime-build            - build from source")
      (goto-char (point-min)))
    (pop-to-buffer buf)))

(defun liberime--ask-install-action (package-dir)
  "Prompt the user to install the missing module into PACKAGE-DIR.
Return `download', `build', `skip', or nil when neither downloading
nor building is available (no prompt is shown in that case)."
  (let* ((tag (liberime--release-tag t))
         (asset (and module-file-suffix tag (liberime--module-asset-name tag)))
         (url (and asset (liberime--module-download-url asset tag)))
         (writable (and package-dir (file-writable-p package-dir)))
         (can-download (and writable url))
         (can-build (and writable
                         module-file-suffix
                         (file-directory-p (expand-file-name "src" package-dir))))
         (choices nil)
         (lines nil))
    (when can-download
      (push ?d choices)
      (push (format "  [d] Download pre-built binary from:\n      %s" url) lines))
    (when can-build
      (push ?b choices)
      (push "  [b] Build from source (requires gcc, make, librime)" lines))
    (when choices
      (push ?s choices)
      (push "  [s] Skip — install manually later" lines)
      (let ((choice (read-char-choice
                     (concat "Liberime native module not found.\n\n"
                             (mapconcat #'identity (nreverse lines) "\n")
                             "\n\nChoice: ")
                     (nreverse choices))))
        (pcase choice
          (?d 'download)
          (?b 'build)
          (_ 'skip))))))

(defun liberime--install-missing-module ()
  "Handle a missing `liberime-core' module per `liberime-module-auto-install'.
Signals `user-error' if `liberime-core' is still not loaded afterwards
so callers (such as input-method activation) abort cleanly instead of
leaving a broken state active."
  (let* ((package-dir (liberime-get-library-directory))
         (action (cond
                  (noninteractive nil)
                  ((eq liberime-module-auto-install 'ask)
                   (liberime--ask-install-action package-dir))
                  (t liberime-module-auto-install))))
    (pcase action
      ('download
       (let ((tag (liberime--release-tag t)))
         (if (not (and module-file-suffix package-dir (file-writable-p package-dir)
                       tag (liberime--module-platform)))
             (progn
               (liberime--show-load-help)
               (user-error "Liberime: module not loaded; run M-x liberime-download-module or M-x liberime-build"))
           (condition-case err
               (progn
                 (liberime--download-and-install-module package-dir tag)
                 (if (liberime--try-require-core)
                     (liberime--start)
                   (liberime--show-load-help)
                   (user-error "Liberime: module downloaded but could not be loaded")))
             (user-error
              (signal (car err) (cdr err)))
             (error
              (user-error "Liberime: download failed (%s).  Try M-x liberime-build to build from source"
                          (error-message-string err)))))))
      ('build
       (liberime-build)
       (user-error "Liberime: building liberime-core module; try again once finished"))
      ('skip
       (user-error "Liberime: skipped module install; run M-x liberime-download-module or M-x liberime-build later"))
      (_
       (liberime--show-load-help)
       (user-error "Liberime: module not loaded; run M-x liberime-download-module or M-x liberime-build")))))

;;;###autoload
(defun liberime-load (&optional no-prompt)
  "Load liberime-core module and start rime.
When the module is missing and NO-PROMPT is nil, consult
`liberime-module-auto-install' to download, build, or prompt the
user interactively, signaling `user-error' if the module is still
unavailable so callers abort cleanly.  At `require' time NO-PROMPT
is non-nil so loading or byte-compiling never prompts, downloads,
or signals."
  (interactive)
  (if (liberime--try-require-core)
      (liberime--start)
    (cond
     (liberime-auto-build
      (liberime-build)
      (unless no-prompt
        (user-error "Liberime: building liberime-core module; try again once finished")))
     (no-prompt
      (if (null liberime-module-auto-install)
          (liberime--show-load-help)
        (when liberime-verbose
          (message "Liberime: module not found; run M-x liberime-download-module or M-x liberime-build"))))
     (t
      (liberime--install-missing-module)))))

(when liberime-load-on-require
  (liberime-load t))

(defun liberime-get-preedit ()
  "Get rime preedit."
  (let* ((context (liberime-get-context))
         (composition (alist-get 'composition context))
         (preedit (alist-get 'preedit composition)))
    preedit))

(defun liberime-get-page-size ()
  "Get rime page size from context."
  (let* ((context (liberime-get-context))
         (menu (alist-get 'menu context))
         (page-size (alist-get 'page-size menu)))
    page-size))

(defun liberime-select-candidate-crosspage (num)
  "Select rime candidate cross page.

This function is different from `liberime-select-candidate', When
NUM > page size, `liberime-select-candidate' do nothing, while
this function will go to proper page then select a candidate."
  (let ((page-size (liberime-get-page-size)))
    ;; No active composition/menu: nothing to select, avoid dividing by nil.
    (when page-size
      (let* ((position (- num 1))
             (page-n (/ position page-size))
             (n (% position page-size)))
        (liberime-process-key 65360) ;回退到第一页
        (dotimes (_ page-n)
          (liberime-process-key 65366)) ;发送翻页
        (liberime-select-candidate n)))))

(defun liberime-clear-commit ()
  "Clear the lastest rime commit."
  ;; NEED IMPROVE: Second run `liberime-get-commit' will clear commit.
  (liberime-get-commit))

(defun liberime-kbd-to-key-sequence (keys)
  "Convert Emacs key sequence KEYS to librime key sequence string.

KEYS is a key sequence (vector or string) as returned by `kbd', or a
plain string whose characters are treated as individual key events.
Each event is converted via `liberime-event-to-key-sequence' and the
results are concatenated.

See also `liberime-simulate-key-sequence'.

The output format follows librime's `KeySequence::Parse' convention
(see librime/src/rime/key_event.cc):
  - Plain printable ASCII (except `{` and `}`): output directly,
    e.g. \"a\", \"1\"
  - Named keys (Left, Return, F1, etc.): wrapped in braces,
    e.g. \"{Left}\", \"{F1}\"
  - Keys with modifiers: \"{Control+a}\", \"{Control+Left}\",
    \"{Meta+F1}\"
  - Braces `{` and `}` always use names: \"{braceleft}\",
    \"{braceright}\"

Examples:
  (liberime-kbd-to-key-sequence (kbd \"a\"))       => \"a\"
  (liberime-kbd-to-key-sequence (kbd \"C-a\"))     => \"{Control+a}\"
  (liberime-kbd-to-key-sequence (kbd \"C-M-a\"))   => \"{Control+Meta+a}\"
  (liberime-kbd-to-key-sequence (kbd \"<left>\"))  => \"{Left}\"
  (liberime-kbd-to-key-sequence (kbd \"C-<left>\")) => \"{Control+Left}\"
  (liberime-kbd-to-key-sequence (kbd \"C-<f1>\"))  => \"{Control+F1}\"
  (liberime-kbd-to-key-sequence (kbd \"{\") )      => \"{braceleft}\"
  (liberime-kbd-to-key-sequence (kbd \"C-M-<left>\"))
    => \"{Control+Meta+Left}\"

Multiple keys in a sequence are concatenated:
  (liberime-kbd-to-key-sequence \"abc\")            => \"abc\"
  (liberime-kbd-to-key-sequence (kbd \"C-a C-b\"))
    => \"{Control+a}{Control+b}\""
  (let ((sequences "")
        sequence)
    (dolist (event (listify-key-sequence keys))
      (setq sequence (liberime-event-to-key-sequence event))
      (setq sequences (concat sequences sequence)))
    sequences))

(defun liberime-process-keys (keys)
  "Process a sequence of KEYS by sending each event to librime.

KEYS is a key sequence (vector or string) as returned by `kbd', or a
plain string whose characters are treated as individual key events.
Each event is converted via `liberime-process-event' and sent to
librime in order.

This is the main entry point for feeding keystrokes to librime,
typically used in input method event handlers.

Examples:
  ;; Single keystroke
  (liberime-process-keys \"a\")

  ;; Multiple keystrokes
  (liberime-process-keys \"zhongwen\")

  ;; Control/meta combinations
  (liberime-process-keys (kbd \"C-<return>\"))
  (liberime-process-keys (kbd \"C-<SPC>\"))

  ;; Function keys
  (liberime-process-keys (kbd \"<f1>\"))"
  (dolist (event (listify-key-sequence keys))
    (liberime-process-event event)))

;;;###autoload
(defun liberime-deploy()
  "Deploy liberime to affect config file change."
  (interactive)
  (liberime-finalize)
  (liberime--start))

;;;###autoload
(defun liberime-set-page-size (page-size)
  "Set rime page-size to PAGE-SIZE or by default 10.
you also need to call `liberime-deploy' to make it take affect
you only need to do this once."
  (interactive "P")
  (liberime-set-user-config "default.custom" "patch/menu/page_size" (or page-size 10) "int"))

(defun liberime-try-select-schema (schema_id)
  "Try to select rime schema with SCHEMA_ID."
  (let ((n 1))
    (setq liberime-current-schema schema_id)
    (when (featurep 'liberime-core)
      (when liberime-select-schema-timer
        (cancel-timer liberime-select-schema-timer))
      (setq liberime-select-schema-timer
            (run-with-timer
             1 2
             (lambda ()
               (let ((id (alist-get 'schema_id (ignore-errors (liberime-get-status)))))
                 (cond ((or (equal id schema_id)
                            (> n 10))
                        (if (> n 10)
                            (message "Liberime: fail to select schema %S." schema_id)
                          (message "Liberime: success to select schema %S." schema_id))
                        (message "")
                        (cancel-timer liberime-select-schema-timer)
                        (setq liberime-select-schema-timer nil))
                       (t (message "Liberime: try (n=%s) to select schema %S ..." n schema_id)
                          (ignore-errors (liberime-select-schema schema_id))))
                 (setq n (+ n 1))))))
      t)))

;;;###autoload
(defun liberime-select-schema-interactive ()
  "Select a rime schema interactive."
  (interactive)
  (let ((schema-list
         (mapcar (lambda (x)
                   (cons (format "%s(%s)" (cadr x) (car x))
                         (car x)))
                 (ignore-errors (liberime-get-schema-list)))))
    (if schema-list
        (let* ((schema-name (completing-read "Rime schema: " schema-list))
               (schema (alist-get schema-name schema-list nil nil #'equal)))
          (liberime-try-select-schema schema))
      (message "Liberime: no schema has been found, ignore."))))

;;;###autoload
(defun liberime-option-menu ()
  "Select a rime switch or radio-group option interactively.
Switches are enumerated from the active schema's config via
`liberime-get-switches', so only switches the schema actually
defines are offered, with the schema's own state labels.

Plain toggle switches are shown as \"OPTION CURRENT -> TARGET\":
selecting one flips it.

Radio-group switches (those with an `options' list) are expanded
to one candidate per option, shown as \"OPTION LABEL\", with the
currently active option marked by a trailing \"*\".  Selecting a
candidate activates that option and deactivates the others, so
any option of the group is directly reachable instead of only
cycling to the next one (emacs-rime/rimel#38)."
  (interactive)
  (unless (fboundp 'liberime-get-switches)
    (user-error "Liberime: switch API not available (needs liberime > 0.0.11)"))
  (let ((entries nil))
    (dolist (sw (liberime-get-switches))
      (pcase-let ((`(,name ,states ,_reset ,options) sw))
        (if options
            ;; Radio group: expand to one candidate per option so that
            ;; any option can be selected directly.
            (let ((label (lambda (i)
                           (or (nth i states) (nth i options)))))
              (cl-loop for opt in options
                       for i from 0
                       do (push (cons (format "%s %s%s"
                                              opt
                                              (funcall label i)
                                              (if (liberime-get-option opt)
                                                  " *" ""))
                                      (list :radio options opt))
                                entries)))
          ;; Plain toggle switch.
          (let* ((state (liberime-get-option name))
                 (off-label (or (nth 0 states) "off"))
                 (on-label (or (nth 1 states) "on"))
                 (current (if state on-label off-label))
                 (target (if state off-label on-label)))
            (push (cons (format "%s %s -> %s" name current target)
                        (list :toggle name (not state)))
                  entries)))))
    (setq entries (nreverse entries))
    (if (null entries)
        (user-error "Liberime: no switches defined in the active schema")
      (let* ((choice (completing-read "Rime option: " entries nil t))
             (entry (assoc choice entries)))
        (when entry
          (pcase-let ((`(,kind ,arg1 ,arg2) (cdr entry)))
            (pcase kind
              (:toggle (liberime-set-option arg1 arg2))
              (:radio
               (dolist (opt arg1)
                 (liberime-set-option opt (equal opt arg2)))))
            (message "%s" choice)))))))

;;;###autoload
(defun liberime-sync ()
  "Sync rime user data.
User should specify sync_dir in installation.yaml file of
`liberime-user-data-dir' directory."
  (interactive)
  (liberime-sync-user-data))

(defun liberime--finalize-on-exit ()
  "Finalize librime when Emacs is about to exit."
  (when (featurep 'liberime-core)
    (ignore-errors (liberime-finalize))))

(add-hook 'kill-emacs-hook #'liberime--finalize-on-exit)


(provide 'liberime)

;;; liberime.el ends here
