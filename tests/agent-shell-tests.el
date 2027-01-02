;;; agent-shell-tests.el --- Tests for agent-shell -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'subr-x)

;;; Code:

(defconst agent-shell-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding this test file.")

(ert-deftest agent-shell-make-environment-variables-test ()
  "Test `agent-shell-make-environment-variables' function."
  ;; Test basic key-value pairs
  (should (equal (agent-shell-make-environment-variables
                  "PATH" "/usr/bin"
                  "HOME" "/home/user")
                 '("PATH=/usr/bin"
                   "HOME=/home/user")))

  ;; Test empty input
  (should (equal (agent-shell-make-environment-variables) '()))

  ;; Test single pair
  (should (equal (agent-shell-make-environment-variables "FOO" "bar")
                 '("FOO=bar")))

  ;; Test with keywords (should be filtered out)
  (should (equal (agent-shell-make-environment-variables
                  "VAR1" "value1"
                  :inherit-env nil
                  "VAR2" "value2")
                 '("VAR1=value1"
                   "VAR2=value2")))

  ;; Test error on incomplete pairs
  (should-error (agent-shell-make-environment-variables "PATH")
                :type 'error)

  ;; Test :inherit-env t
  (let ((process-environment '("EXISTING_VAR=existing_value"
                               "MY_OTHER_VAR=another_value")))
    (should (equal (agent-shell-make-environment-variables
                    "NEW_VAR" "new_value"
                    :inherit-env t)
                   '("NEW_VAR=new_value"
                     "EXISTING_VAR=existing_value"
                     "MY_OTHER_VAR=another_value"))))

  ;; Test :load-env with single file
  (let ((env-file (let ((file (make-temp-file "test-env" nil ".env")))
                    (with-temp-file file
                      (insert "TEST_VAR=test_value\n")
                      (insert "# This is a comment\n")
                      (insert "ANOTHER_TEST=another_value\n")
                      (insert "\n")  ; empty line
                      (insert "THIRD_VAR=third_value\n"))
                    file)))
    (unwind-protect
        (should (equal (agent-shell-make-environment-variables
                        "MANUAL_VAR" "manual_value"
                        :load-env env-file)
                       '("MANUAL_VAR=manual_value"
                         "TEST_VAR=test_value"
                         "ANOTHER_TEST=another_value"
                         "THIRD_VAR=third_value")))
      (delete-file env-file)))

  ;; Test :load-env with multiple files
  (let ((env-file1 (let ((file (make-temp-file "test-env1" nil ".env")))
                     (with-temp-file file
                       (insert "FILE1_VAR=file1_value\n")
                       (insert "SHARED_VAR=from_file1\n"))
                     file))
        (env-file2 (let ((file (make-temp-file "test-env2" nil ".env")))
                     (with-temp-file file
                       (insert "FILE2_VAR=file2_value\n")
                       (insert "SHARED_VAR=from_file2\n"))
                     file)))
    (unwind-protect
        (should (equal (agent-shell-make-environment-variables
                        :load-env (list env-file1 env-file2))
                       '("FILE1_VAR=file1_value"
                         "SHARED_VAR=from_file1"
                         "FILE2_VAR=file2_value"
                         "SHARED_VAR=from_file2")))
      (delete-file env-file1)
      (delete-file env-file2)))

  ;; Test :load-env with non-existent file (should error)
  (should-error (agent-shell-make-environment-variables
                 "TEST_VAR" "test_value"
                 :load-env "/non/existent/file")
                :type 'error)

  ;; Test :load-env combined with :inherit-env
  (let ((env-file (let ((file (make-temp-file "test-env" nil ".env")))
                    (with-temp-file file
                      (insert "ENV_FILE_VAR=env_file_value\n"))
                    file))
        (process-environment '("EXISTING_VAR=existing_value")))
    (unwind-protect
        (should (equal (agent-shell-make-environment-variables
                        "MANUAL_VAR" "manual_value"
                        :load-env env-file
                        :inherit-env t)
                       '("MANUAL_VAR=manual_value"
                         "ENV_FILE_VAR=env_file_value"
                         "EXISTING_VAR=existing_value")))
      (delete-file env-file))))

(ert-deftest agent-shell-make-environment-variables-defers-functions-test ()
  (let* ((called nil)
         (secret (lambda () (setq called t) "s3cret"))
         (vars (agent-shell-make-environment-variables
                "PLAIN" "value"
                "SECRET" secret)))
    (should-not called)
    (should (equal vars (list "PLAIN=value" (cons "SECRET" secret))))))

(ert-deftest agent-shell--resolve-environment-variables-test ()
  (let ((failures nil))
    (should (equal (agent-shell--resolve-environment-variables
                    :environment-variables
                    (list "PLAIN=value"
                          (cons "GOOD" (lambda () "resolved"))
                          (cons "BROKEN" (lambda () (error "Store locked")))
                          (cons "EMPTY" (lambda () nil))
                          "LAST=value")
                    :on-failure (lambda (failure)
                                  (push (cons (map-elt failure :name)
                                              (map-elt failure :message))
                                        failures)))
                   '("PLAIN=value" "GOOD=resolved" "LAST=value")))
    (should (equal (nreverse failures)
                   '(("BROKEN" . "Store locked")
                     ("EMPTY" . "Function returned nil"))))))

(ert-deftest agent-shell--resolve-client-environment-variables-test ()
  (let* ((calls 0)
         (client (list (cons :command "agent")
                       (cons :environment-variables
                             (list "PLAIN=value"
                                   (cons "GOOD" (lambda () (setq calls (1+ calls)) "resolved"))
                                   (cons "BROKEN" (lambda () (error "Store locked")))))))
         (state (list (cons :client client)))
         (warning nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--update-bootstrapping-fragment)
               (lambda (&rest args)
                 (setq warning (plist-get args :body)))))
      (agent-shell--resolve-client-environment-variables))
    (should (equal (map-elt client :environment-variables)
                   '("PLAIN=value" "GOOD=resolved")))
    (should (= calls 1))
    (should (string-match-p "BROKEN: Store locked" warning))
    (should-not (string-match-p "GOOD" warning))))

(ert-deftest agent-shell--resolve-client-environment-variables-no-warning-test ()
  (let ((client (list (cons :environment-variables
                            (list (cons "GOOD" (lambda () "resolved"))))))
        (warned nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () (list (cons :client client))))
              ((symbol-function 'agent-shell--update-bootstrapping-fragment)
               (lambda (&rest _) (setq warned t))))
      (agent-shell--resolve-client-environment-variables))
    (should (equal (map-elt client :environment-variables) '("GOOD=resolved")))
    (should-not warned)))

(ert-deftest agent-shell--shorten-paths-test ()
  "Test `agent-shell--shorten-paths' function."
  ;; Mock agent-shell-cwd to return a predictable value
  (cl-letf (((symbol-function 'agent-shell-cwd)
             (lambda () "/path/to/agent-shell/")))

    ;; Test shortening full paths to project-relative format
    (should (equal (agent-shell--shorten-paths
                    "/path/to/agent-shell/README.org")
                   "README.org"))

    ;; Test with subdirectories
    (should (equal (agent-shell--shorten-paths
                    "/path/to/agent-shell/tests/agent-shell-tests.el")
                   "tests/agent-shell-tests.el"))

    ;; Test mixed text with project path
    (should (equal (agent-shell--shorten-paths
                    "Read /path/to/agent-shell/agent-shell.el (4 - 6)")
                   "Read agent-shell.el (4 - 6)"))

    ;; Test text that doesn't contain project path (should remain unchanged)
    (should (equal (agent-shell--shorten-paths
                    "Some random text without paths")
                   "Some random text without paths"))

    ;; Test text with different paths (should remain unchanged)
    (should (equal (agent-shell--shorten-paths
                    "/some/other/path/file.txt")
                   "/some/other/path/file.txt"))

    ;; Test nil input
    (should (equal (agent-shell--shorten-paths nil) nil))

    ;; Test empty string
    (should (equal (agent-shell--shorten-paths "") ""))))

(ert-deftest agent-shell--unfinished-tool-calls-test ()
  "Test `agent-shell--unfinished-tool-calls' function."
  (let ((tool-calls '(("t1" . ((:group-id . "g1") (:status . "completed")))
                      ("t2" . ((:group-id . "g2") (:status . "failed")))
                      ("t3" . ((:group-id . "g2") (:status . "in_progress")))
                      ("t4" . ((:status . "pending")))
                      ("t5" . ((:status . "completed")))
                      ("t6" . ((:title . "No status"))))))
    ;; Unfinished calls stay, along with their group siblings.
    (should (equal (mapcar #'car (agent-shell--unfinished-tool-calls :tool-calls tool-calls))
                   '("t2" "t3" "t4"))))

  ;; A turn whose calls all finished leaves nothing behind.
  (should-not (agent-shell--unfinished-tool-calls
               :tool-calls '(("t1" . ((:group-id . "g1") (:status . "completed")))
                             ("t2" . ((:group-id . "g1") (:status . "failed"))))))

  (should-not (agent-shell--unfinished-tool-calls :tool-calls nil)))

(ert-deftest agent-shell--make-missing-executable-error-test ()
  "Test `agent-shell--make-missing-executable-error' function."
  (let ((default-directory "/tmp/"))
    (should (equal (agent-shell--make-missing-executable-error
                    :executable "agent")
                   "Executable \"agent\" not found.  Do you need (add-to-list 'exec-path \"another/path/to/consider/\")?"))
    (should (equal (agent-shell--make-missing-executable-error
                    :executable "agent"
                    :install-instructions "See https://example.com")
                   "Executable \"agent\" not found.  Do you need (add-to-list 'exec-path \"another/path/to/consider/\")?  See https://example.com")))
  (let ((default-directory "/ssh:my-host:/project/"))
    (should (equal (agent-shell--make-missing-executable-error
                    :executable "agent")
                   "Executable \"agent\" not found on my-host.  Do you need (add-to-list 'tramp-remote-path \"/remote/path/to/consider/\") followed by M-x tramp-cleanup-connection?"))))

(ert-deftest agent-shell--format-plan-test ()
  "Test `agent-shell--format-plan' function."
  ;; Plan steps carry no kind, so the default label is the status icon
  ;; alone, which renders the same on graphical and text frames.
  (dolist (test-case `(;; Graphical display mode
                       ( :graphic t
                         :homogeneous-expected
                         ,(concat "◔ Update state initialization\n"
                                  "◔ Update session initialization")
                         :mixed-expected
                         ,(concat "◔ First task\n"
                                  "◔ Second task\n"
                                  "✓ Third task"))
                       ;; Terminal display mode
                       ( :graphic nil
                         :homogeneous-expected
                         ,(concat "◔ Update state initialization\n"
                                  "◔ Update session initialization")
                         :mixed-expected
                         ,(concat "◔ First task\n"
                                  "◔ Second task\n"
                                  "✓ Third task"))))
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _display) (plist-get test-case :graphic))))
      ;; Test homogeneous statuses
      (should (equal (substring-no-properties
                      (agent-shell--format-plan [((content . "Update state initialization")
                                                  (status . "pending"))
                                                 ((content . "Update session initialization")
                                                  (status . "pending"))]))
                     (plist-get test-case :homogeneous-expected)))

      ;; Test mixed statuses
      (should (equal (substring-no-properties
                      (agent-shell--format-plan [((content . "First task")
                                                  (status . "pending"))
                                                 ((content . "Second task")
                                                  (status . "in_progress"))
                                                 ((content . "Third task")
                                                  (status . "completed"))]))
                     (plist-get test-case :mixed-expected)))))

  ;; Test empty entries
  (should (equal (agent-shell--format-plan []) "")))

(ert-deftest agent-shell--make-button-test ()
  "Test `agent-shell--make-button' brackets in terminal mode."
  ;; Graphical mode: spaces with box styling
  (cl-letf (((symbol-function 'display-graphic-p)
             (lambda (&optional _display) t)))
    (should (equal (substring-no-properties
                    (agent-shell--make-button
                     :text "Allow (y)"
                     :help "help"
                     :action #'ignore))
                   " Allow (y) ")))

  ;; Terminal mode: brackets
  (cl-letf (((symbol-function 'display-graphic-p)
             (lambda (&optional _display) nil)))
    (should (equal (substring-no-properties
                    (agent-shell--make-button
                     :text "Allow (y)"
                     :help "help"
                     :action #'ignore))
                   "[ Allow (y) ]"))))

(ert-deftest agent-shell--parse-file-mentions-test ()
  "Test `agent-shell--parse-file-mentions' function."
  ;; Simple @ mention
  (let ((mentions (agent-shell--parse-file-mentions "@file.txt")))
    (should (= (length mentions) 1))
    (should (equal (map-elt (car mentions) :path) "file.txt")))

  ;; @ mention with quotes
  (let ((mentions (agent-shell--parse-file-mentions "Compare @\"file with spaces.txt\" to @other.txt")))
    (should (= (length mentions) 2))
    (should (equal (map-elt (car mentions) :path) "file with spaces.txt"))
    (should (equal (map-elt (cadr mentions) :path) "other.txt")))

  ;; @ mention at start of line
  (let ((mentions (agent-shell--parse-file-mentions "@README.md is the main file")))
    (should (= (length mentions) 1))
    (should (equal (map-elt (car mentions) :path) "README.md")))

  ;; Multiple @ mentions
  (let ((mentions (agent-shell--parse-file-mentions "Compare @file1.txt with @file2.txt")))
    (should (= (length mentions) 2))
    (should (equal (map-elt (car mentions) :path) "file1.txt"))
    (should (equal (map-elt (cadr mentions) :path) "file2.txt")))

  ;; No @ mentions
  (let ((mentions (agent-shell--parse-file-mentions "No mentions here")))
    (should (= (length mentions) 0))))

(ert-deftest agent-shell--build-content-blocks-test ()
  "Test `agent-shell--build-content-blocks' function."
  (let* ((temp-file (make-temp-file "agent-shell-test" nil ".txt"))
         (file-content "Test file content")
         (default-directory (file-name-directory temp-file))
         (file-name (file-name-nondirectory temp-file))
         (file-path (expand-file-name temp-file))
         (file-uri (concat "file://" file-path)))

    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert file-content))

          ;; Mock agent-shell-cwd
          (cl-letf (((symbol-function 'agent-shell-cwd)
                     (lambda () default-directory)))

            ;; Test with embedded context support and small file
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities '((:embedded-context . t))))))
              (let ((blocks (agent-shell--build-content-blocks (format "Analyze @%s" file-name))))
                (should (equal blocks
                               `(((type . "text")
                                  (text . "Analyze"))
                                 ((type . "resource")
                                  (resource . ((uri . ,file-uri)
                                               (text . ,file-content)
                                               (mimeType . "text/plain")))))))))

            ;; Test without embedded context support
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities nil))))
              (let ((blocks (agent-shell--build-content-blocks (format "Analyze @%s" file-name))))
                (should (equal blocks
                               `(((type . "text")
                                  (text . "Analyze"))
                                 ((type . "resource_link")
                                  (uri . ,file-uri)
                                  (name . ,file-name)
                                  (mimeType . "text/plain")
                                  (size . ,(file-attribute-size (file-attributes temp-file)))))))))

            ;; Test fallback by setting a very small file size limit
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities '((:embedded-context . t)))))
                  (agent-shell-embed-file-size-limit 5))
              (let ((blocks (agent-shell--build-content-blocks (format "Analyze @%s" file-name))))
                (should (equal blocks
                               `(((type . "text")
                                  (text . "Analyze"))
                                 ((type . "resource_link")
                                  (uri . ,file-uri)
                                  (name . ,file-name)
                                  (mimeType . "text/plain")
                                  (size . ,(file-attribute-size (file-attributes temp-file)))))))))

            ;; Test with no mentions
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities '((:embedded-context . t))))))
              (let ((blocks (agent-shell--build-content-blocks "No mentions here")))
                (should (equal blocks
                               '(((type . "text")
                                  (text . "No mentions here")))))))))

      (delete-file temp-file))))

(ert-deftest agent-shell--build-content-blocks-binary-file-test ()
  "Test `agent-shell--build-content-blocks' with binary PNG files."
  (let* ((temp-file (make-temp-file "agent-shell-test" nil ".png"))
         ;; Minimal valid 1x1 PNG file (69 bytes)
         (png-data (unibyte-string
                    #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A ; PNG signature
                    #x00 #x00 #x00 #x0D #x49 #x48 #x44 #x52 ; IHDR chunk
                    #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x01
                    #x08 #x02 #x00 #x00 #x00 #x90 #x77 #x53
                    #xDE #x00 #x00 #x00 #x0C #x49 #x44 #x41 ; IDAT chunk
                    #x54 #x08 #xD7 #x63 #xF8 #xCF #xC0 #x00
                    #x00 #x03 #x01 #x01 #x00 #x18 #xDD #x8D
                    #xB4 #x00 #x00 #x00 #x00 #x49 #x45 #x4E ; IEND chunk
                    #x44 #xAE #x42 #x60 #x82))
         (default-directory (file-name-directory temp-file))
         (file-name (file-name-nondirectory temp-file))
         (file-path (expand-file-name temp-file))
         (file-uri (concat "file://" file-path)))

    (unwind-protect
        (progn
          ;; Write binary PNG data
          (with-temp-file temp-file
            (set-buffer-multibyte nil)
            (insert png-data))

          ;; Mock agent-shell-cwd
          (cl-letf (((symbol-function 'agent-shell-cwd)
                     (lambda () default-directory)))

            ;; PNG resolves to `image/png' via mailcap regardless of
            ;; whether `image-supported-file-p' recognises the file
            ;; (mailcap is the fallback when image lib support is
            ;; unavailable), so the image code-path is reachable in
            ;; both graphical and batch Emacs.
            ;; Test with image and embedded context support — should use ContentBlock::Image
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities '((:image . t) (:embedded-context . t))))))
              (let ((blocks (agent-shell--build-content-blocks (format "Analyze @%s" file-name))))
                ;; Should have text block and image block
                (should (= (length blocks) 2))

                ;; Check text block
                (should (equal (map-elt (nth 0 blocks) 'type) "text"))
                (should (equal (map-elt (nth 0 blocks) 'text) "Analyze"))

                ;; Check image block
                (let ((image-block (nth 1 blocks)))
                  (should (equal (map-elt image-block 'type) "image"))

                  ;; Check URI
                  (should (equal (map-elt image-block 'uri) file-uri))

                  ;; Check MIME type is image/png
                  (should (equal (map-elt image-block 'mimeType) "image/png"))

                  ;; Check content is base64-encoded (not raw binary)
                  (let ((content (map-elt image-block 'data)))
                    ;; Should be a string
                    (should (stringp content))
                    ;; Should not contain raw PNG signature
                    (should-not (string-match-p "\x89PNG" content))
                    ;; Should be base64 (alphanumeric + / + = padding)
                    (should (string-match-p "^[A-Za-z0-9+/\n]+=*$" content))
                    ;; Should be longer than original (base64 overhead)
                    (should (< 69 (length content)))))))

            ;; Test without image capability — should use resource_link with correct mime type
            (let ((agent-shell--state (list
                                       (cons :prompt-capabilities nil))))
              (let ((blocks (agent-shell--build-content-blocks (format "Analyze @%s" file-name))))
                (should (= (length blocks) 2))

                (let ((resource-link (nth 1 blocks)))
                  (should (equal (map-elt resource-link 'type) "resource_link"))
                  (should (equal (map-elt resource-link 'uri) file-uri))
                  ;; Should have image/png mime type
                  (should (equal (map-elt resource-link 'mimeType) "image/png"))
                  (should (equal (map-elt resource-link 'name) file-name))
                  (should (equal (map-elt resource-link 'size) 69)))))))

      (delete-file temp-file))))

(ert-deftest agent-shell--content-block-to-markdown-test ()
  "Test `agent-shell--content-block-to-markdown'.

Agent `session/update' content blocks may be text OR image (a content block
whose `type' is \"image\", e.g. an agent returning a screenshot, with a file
`uri' and/or base64 `data').  The render path historically extracted only
`(content text)', silently dropping image blocks.  This helper makes
extraction image-aware so images flow into the existing markdown
image-rendering path as `![alt](uri)'."
  ;; Text block -> its text, unchanged.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "text") (text . "hello world")))
                 "hello world"))

  ;; Image block with a file URI -> a markdown image referencing that URI,
  ;; so `agent-shell--render-markdown :render-images t' renders it inline.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "image")
                    (mimeType . "image/png")
                    (uri . "file:///tmp/shot.png")))
                 "\n\n![image](file:///tmp/shot.png)\n\n"))

  ;; Image block with an explicit alt/name is honored in the alt text.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "image")
                    (mimeType . "image/png")
                    (name . "chart")
                    (uri . "file:///tmp/chart.png")))
                 "\n\n![chart](file:///tmp/chart.png)\n\n"))

  ;; THE BUG: an image block must NOT extract to nil/empty -- that is the
  ;; silent drop. Any non-empty rendering is acceptable here.
  (should-not (string-empty-p
               (or (agent-shell--content-block-to-markdown
                    '((type . "image")
                      (mimeType . "image/png")
                      (uri . "file:///tmp/x.png")))
                   "")))

  ;; A uri -- local or remote -- is emitted verbatim; the renderer resolves
  ;; it (downloading remote uris on demand), so conversion stays I/O-free.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "image")
                    (mimeType . "image/png")
                    (uri . "https://example.com/x.png")))
                 "\n\n![image](https://example.com/x.png)\n\n"))

  ;; A resource_link block -> a markdown link (name as label, uri as target)
  ;; so the renderer's link machinery makes it clickable.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "resource_link")
                    (name . "report.pdf")
                    (uri . "file:///tmp/report.pdf")))
                 "\n\n[report.pdf](file:///tmp/report.pdf)\n\n"))

  ;; An embedded resource with text -> a blockquote (content set apart, not
  ;; dropped).
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "resource")
                    (resource . ((uri . "file:///tmp/note.txt")
                                 (mimeType . "text/plain")
                                 (text . "line1\nline2")))))
                 "\n\n> line1\n> line2\n\n"))

  ;; An audio block -> a link labelled "audio (EXT)" to a decoded cache file
  ;; (binary, opens externally when followed).
  (let* ((wav "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII=")
         (markdown (agent-shell--content-block-to-markdown
                    `((type . "audio") (mimeType . "audio/wav") (data . ,wav)))))
    (should (string-prefix-p "\n\n[audio (wav)](" markdown))
    (should (string-suffix-p ".wav)\n\n" markdown))
    (should (string-match "](\\([^)]+\\))" markdown))
    (should (file-exists-p (match-string 1 markdown)))
    (delete-file (match-string 1 markdown)))

  ;; An embedded binary (blob) resource -> a link to a decoded cache file,
  ;; labelled by the resource's filename.
  (let* ((blob "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII=")
         (markdown (agent-shell--content-block-to-markdown
                    `((type . "resource")
                      (resource . ((uri . "file:///tmp/report.pdf")
                                   (mimeType . "application/pdf")
                                   (blob . ,blob)))))))
    (should (string-match "\\`\n\n\\[report.pdf\\](\\(/.*\\.pdf\\))\n\n\\'" markdown))
    (should (file-exists-p (match-string 1 markdown)))
    (delete-file (match-string 1 markdown)))

  ;; A future/unknown block type -> a visible placeholder (so lagging support
  ;; is spottable), not a silent drop.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "video") (mimeType . "video/mp4")))
                 "[unsupported content: video]"))

  ;; Image block carrying base64 `data' (the spec-required field, no uri) is
  ;; decoded to a cache file and referenced as a markdown image rather than
  ;; dropped.
  (let* ((png "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII=")
         (markdown (agent-shell--content-block-to-markdown
                    `((type . "image") (mimeType . "image/png") (data . ,png)))))
    ;; A bare absolute cache path (no `file://'), so paths with URI-special
    ;; characters still resolve.
    (should (string-match "\\`\n\n!\\[image\\](\\(/.*\\.png\\))\n\n\\'" markdown))
    (should (file-exists-p (match-string 1 markdown)))
    (delete-file (match-string 1 markdown)))

  ;; When both `uri' and `data' are present the `uri' is used directly (no
  ;; redundant decode); `data' is only a fallback when `uri' is absent.
  (should (equal (agent-shell--content-block-to-markdown
                  '((type . "image") (mimeType . "image/png")
                    (uri . "file:///tmp/shot.png")
                    (data . "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII=")))
                 "\n\n![image](file:///tmp/shot.png)\n\n")))

(ert-deftest agent-shell--tool-call-update-output-markdown-test ()
  "Test `agent-shell--tool-call-update-output-markdown'."
  ;; Content blocks win over rawOutput when both are present.
  (should (equal
           (agent-shell--tool-call-update-output-markdown
            '((rawOutput . ((formatted_output . "stdout\nstderr\n")))
              (content . [((type . "content")
                           (content . ((type . "text")
                                       (text . "block content"))))])))
           "block content"))
  ;; Codex sends output via rawOutput and leaves content empty.
  (should (equal
           (agent-shell--tool-call-update-output-markdown
            '((rawOutput . ((formatted_output . "stdout\nstderr\n")))))
           "stdout\nstderr\n"))
  ;; `rawOutput' is agent-defined, so non-string payloads are ignored.
  (should (equal
           (agent-shell--tool-call-update-output-markdown
            '((rawOutput . ((formatted_output . 42)))))
           ""))
  (should (equal
           (agent-shell--tool-call-update-output-markdown
            '((rawOutput . "plain string raw output")))
           ""))
  (should (equal
           (agent-shell--tool-call-update-output-markdown
            '((content . [((type . "content")
                           (content . ((type . "text") (text . "first"))))
                          ((type . "content")
                           (content . ((type . "text") (text . "second"))))])))
           "first\n\nsecond"))
  (should (equal (agent-shell--tool-call-update-output-markdown nil) "")))

(ert-deftest agent-shell--truncate-tool-lines-test ()
  "Keep short lines intact and shorten only long tool call lines."
  (let* ((long-line (concat (make-string agent-shell--tool-max-line-length ?a)
                            (make-string agent-shell--tool-max-line-length ?z)))
         (omitted (- (length long-line) (* 2 agent-shell--tool-truncation-context-length)))
         (output (concat "short\n" long-line "\nlast")))
    (should (equal (agent-shell--truncate-tool-lines output)
                   (concat "short\n"
                           (make-string agent-shell--tool-truncation-context-length ?a)
                           (format " ... [%d characters omitted] ... " omitted)
                           (make-string agent-shell--tool-truncation-context-length ?z)
                           "\nlast")))
    (should (equal (agent-shell--truncate-tool-lines
                    (make-string agent-shell--tool-max-line-length ?x))
                   (make-string agent-shell--tool-max-line-length ?x)))))

(ert-deftest agent-shell-tool-line-limit-applies-to-chat-and-transcript-test ()
  "Shorten tool inputs and output in both the chat and transcript."
  (let* ((raw (make-string (* 2 agent-shell--tool-max-line-length) ?x))
         (omitted (- (length raw) (* 2 agent-shell--tool-truncation-context-length)))
         (input (concat "input-" raw))
         chat transcript)
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (setq chat (plist-get args :body))))
              ((symbol-function 'agent-shell--append-transcript)
               (lambda (&rest args) (setq transcript (plist-get args :text))))
              ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
              ((symbol-function 'agent-shell--sync-activity-group-fold) #'ignore)
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell-make-tool-call-label)
               (lambda (&rest _) '((:status . "done") (:title . "tool")))))
      (dolist (raw-input (list (list (cons 'command input))
                              (list (cons 'payload input))))
        (let ((state (agent-shell--make-state)))
          (agent-shell--on-notification
           :state state
           :acp-notification
           `((method . "session/update")
             (params (update (sessionUpdate . "tool_call_update")
                             (toolCallId . "tool-1")
                             (title . ,input)
                             (status . "completed")
                             (rawInput . ,raw-input)
                             (rawOutput (formatted_output . ,raw))))))
          (should (equal (map-nested-elt state '(:tool-calls "tool-1" :raw-input))
                         raw-input))
          (dolist (rendered (list chat transcript))
            (should (string-search (format "[%d characters omitted]" omitted) rendered))
            (should (string-match-p "input-x+ \\.\\.\\. \\[[0-9]+ characters omitted\\]" rendered))
            (should-not (string-search raw rendered))))))))

(ert-deftest agent-shell--image-data-to-file-test ()
  "Test `agent-shell--image-data-to-file'.

Image content blocks carry their payload as base64 `data' (the spec-required
field).  This writes that payload to a cache file so it can be rendered or
opened.  The extension is validated against `image-file-name-extensions', so
an agent-supplied MIME-TYPE cannot inject a path or stray characters into the
file name."
  (let ((png "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII="))
    ;; Valid PNG data -> a real file with a .png extension under the cache dir.
    (let ((file (agent-shell--image-data-to-file png "image/png")))
      (should (stringp file))
      (should (string-suffix-p ".png" file))
      (should (file-exists-p file))
      (delete-file file))

    ;; image/svg+xml maps to a .svg extension (not the literal "svg+xml").
    (let ((file (agent-shell--image-data-to-file png "image/svg+xml")))
      (should (string-suffix-p ".svg" file))
      (delete-file file))

    ;; Missing data -> nil (nothing to write).
    (should-not (agent-shell--image-data-to-file nil "image/png"))

    ;; Unknown image subtype -> nil (not in `image-file-name-extensions').
    (should-not (agent-shell--image-data-to-file png "image/whatever"))

    ;; SECURITY: a MIME-TYPE smuggling a path or stray characters past the
    ;; `image/' prefix is rejected outright by the extension allowlist, so
    ;; nothing is written outside the cache dir.
    (should-not (agent-shell--image-data-to-file png "image/../../../tmp/evil"))
    (should-not (agent-shell--image-data-to-file png "image/png ../evil"))))

(ert-deftest agent-shell--image-extension-from-content-type-test ()
  "Test `agent-shell--image-extension-from-content-type'.

Maps the response `Content-Type' header (parsed from the current buffer's
HTTP headers) to a file extension, so a URL without one -- like a GitHub
avatar -- can be cached under a name `image-supported-file-p' recognizes."
  (cl-flet ((extension-for (content-type)
              (with-temp-buffer
                (insert (format "HTTP/1.1 200 OK\r\nContent-Type: %s\r\n\r\nBODY"
                                content-type))
                (goto-char (point-min))
                (agent-shell--image-extension-from-content-type))))
    (should (equal (extension-for "image/png") "png"))
    (should (equal (extension-for "image/jpeg") "jpg"))
    (should (equal (extension-for "image/svg+xml") "svg"))
    ;; Parameters after the type (e.g. "; charset=...") are ignored.
    (should (equal (extension-for "image/png; charset=binary") "png"))
    (should (equal (extension-for "image/vnd.microsoft.icon") "ico"))
    ;; Non-image or unknown content types yield nil.
    (should-not (extension-for "text/html"))
    ;; No Content-Type header at all -> nil.
    (should-not (with-temp-buffer
                  (insert "HTTP/1.1 200 OK\r\n\r\nBODY")
                  (goto-char (point-min))
                  (agent-shell--image-extension-from-content-type)))))

(ert-deftest agent-shell--fetch-agent-icon-extensionless-url-test ()
  "Test `agent-shell--fetch-agent-icon' with an extensionless URL.

A GitHub avatar URL carries no file extension, so the cached copy must be
named from the response `Content-Type' -- otherwise `image-supported-file-p'
rejects it and no icon (not even a fallback) is shown.  Also verifies a
second call reuses the cached file instead of downloading again."
  (let* ((cache-dir (make-temp-file "agent-shell-icon-cache" t))
         (url "https://avatars.githubusercontent.com/u/131064358")
         (downloads 0)
         (fake-response
          (lambda (&rest _)
            (setq downloads (1+ downloads))
            (let ((buffer (generate-new-buffer " *fake-http*")))
              (with-current-buffer buffer
                (set-buffer-multibyte nil)
                (insert "HTTP/1.1 200 OK\r\nContent-Type: image/png\r\n\r\nPNGBYTES"))
              buffer))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cache-dir)
                   (lambda (&rest _) cache-dir))
                  ((symbol-function 'url-retrieve-synchronously) fake-response))
          ;; First call downloads and caches under a Content-Type-derived
          ;; extension, so the result is a recognizable image file.
          (let ((path (agent-shell--fetch-agent-icon url)))
            (should (stringp path))
            (should (string-suffix-p ".png" path))
            (should (file-exists-p path))
            ;; `image-supported-file-p' depends on the running Emacs being
            ;; built with PNG support, which headless CI may lack, so only
            ;; assert it where PNG is actually available.
            (when (image-type-available-p 'png)
              (should (image-supported-file-p path)))
            (should (equal downloads 1))
            ;; Second call reuses the cached file (globbed by base name), no
            ;; additional download.
            (should (equal (agent-shell--fetch-agent-icon url) path))
            (should (equal downloads 1))))
      (delete-directory cache-dir t))))

(ert-deftest agent-shell--content-extension-test ()
  "Test `agent-shell--content-extension'."
  (should (equal (agent-shell--content-extension "audio/wav") "wav"))
  (should (equal (agent-shell--content-extension "application/pdf") "pdf"))
  ;; Case-insensitive.
  (should (equal (agent-shell--content-extension "IMAGE/PNG") "png"))
  ;; Vendor/compound types don't reduce to a plain extension.
  (should-not (agent-shell--content-extension "application/octet-stream"))
  (should-not (agent-shell--content-extension "image/svg+xml"))
  (should-not (agent-shell--content-extension nil)))

(ert-deftest agent-shell--data-to-cache-file-test ()
  "Test `agent-shell--data-to-cache-file'."
  (let ((data "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGP4DwQACfsD/fteaysAAAAASUVORK5CYII="))
    ;; Valid data + extension -> a real file with that extension.
    (let ((file (agent-shell--data-to-cache-file data "pdf")))
      (should (stringp file))
      (should (string-suffix-p ".pdf" file))
      (should (file-exists-p file))
      (delete-file file))

    ;; Non-string data -> nil (nothing to write).
    (should-not (agent-shell--data-to-cache-file nil "pdf"))

    ;; SECURITY: an extension that isn't plain alphanumeric is rejected, so a
    ;; crafted value can't inject a path or stray characters into the name.
    (should-not (agent-shell--data-to-cache-file data "../evil"))
    (should-not (agent-shell--data-to-cache-file data "tar.gz"))))

(ert-deftest agent-shell--on-notification-agent-message-chunk-markdown-test ()
  "Test `agent_message_chunk' rendering wires through to markdown.

Drives an ACP `session/update' notification through
`agent-shell--on-notification' and asserts the body handed to the renderer
is what `agent-shell--content-block-to-markdown' produces for the content
block -- covering the dispatch path, not just the helper in isolation."
  (let ((agent-shell--stream-render-interval nil)
        (state (list (cons :chunked-group-count 0)
                     ;; Pre-set so the header/end-of-prompt branches are
                     ;; skipped; the test only exercises content rendering.
                     (cons :last-entry-type "agent_message_chunk")
                     (cons :last-agent-message-id nil)
                     (cons :last-activity-time nil)))
        (rendered nil))
    (cl-letf (((symbol-function 'agent-shell--active-requests-p)
               (lambda (_state) t))
              ((symbol-function 'agent-shell--append-transcript)
               #'ignore)
              ((symbol-function 'agent-shell--emit-event)
               #'ignore)
              ((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (setq rendered (plist-get args :body)))))
      ;; Text content block -> its text.
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "agent_message_chunk")
                             (content (type . "text") (text . "hello"))))))
      (should (equal rendered "hello"))

      ;; Image content block with a uri -> a markdown image, not a dropped
      ;; or text-only chunk.
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "agent_message_chunk")
                             (content (type . "image")
                                      (mimeType . "image/png")
                                      (uri . "file:///tmp/x.png"))))))
      (should (equal rendered "\n\n![image](file:///tmp/x.png)\n\n")))))

(ert-deftest agent-shell--stream-render-coalesces-chunks-test ()
  "Render consecutive chunks once, without postponing the batch timer."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 30)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push args rendered))))
        (agent-shell--update-streamed-fragment
         :state state :block-id "a" :body "hello " :create-new t)
        (let ((timer (map-elt state :stream-render-timer)))
          (agent-shell--update-streamed-fragment
           :state state :block-id "a" :body "world")
          (should (eq timer (map-elt state :stream-render-timer))))
        (should-not rendered)
        (agent-shell--flush-stream-render state)
        (should (= (length rendered) 1))
        (should (equal (plist-get (car rendered) :body) "hello world"))
        (should (plist-get (car rendered) :create-new))
        (should (plist-get (car rendered) :append))
        (should-not (map-elt state :stream-render-timer))))))

(ert-deftest agent-shell--on-notification-agent-thought-chunk-batches-continuations-test ()
  "Render a thought's first chunk at once and batch its continuations."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 30)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil)
          (group-updates 0))
      (cl-letf (((symbol-function 'agent-shell--active-requests-p)
                 (lambda (_state) t))
                ((symbol-function 'agent-shell--append-transcript)
                 #'ignore)
                ((symbol-function 'agent-shell--thought-process-icon)
                 #'ignore)
                ((symbol-function 'agent-shell--refresh-activity-group-header)
                 (lambda (&rest _) (setq group-updates (1+ group-updates))))
                ((symbol-function 'agent-shell--sync-activity-group-fold)
                 (lambda (&rest _) (setq group-updates (1+ group-updates))))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push args rendered))))
        (dolist (text '("a" "b" "c"))
          (agent-shell--on-notification
           :state state
           :acp-notification `((method . "session/update")
                               (params
                                (update
                                 (sessionUpdate . "agent_thought_chunk")
                                 (content (type . "text") (text . ,text)))))))
        (should (= (length rendered) 1))
        (should (equal (substring-no-properties (plist-get (car rendered) :label-left))
                       "Thinking"))
        (should (equal (substring-no-properties (plist-get (car rendered) :body)) "a"))
        (should (= group-updates 2))
        (agent-shell--flush-stream-render state)
        (should (= (length rendered) 2))
        (should (equal (plist-get (car rendered) :block-id)
                       (plist-get (cadr rendered) :block-id)))
        (should (equal (substring-no-properties (plist-get (car rendered) :body)) "bc"))
        (should (plist-get (car rendered) :append))
        (should-not (plist-get (car rendered) :create-new))
        (should-not (plist-get (car rendered) :label-left))
        (should (= group-updates 2))))))

(ert-deftest agent-shell--stream-render-flushes-on-fragment-change-test ()
  "Flush the previous batch when the fragment changes."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 30)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered))))
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "one")
        (agent-shell--update-streamed-fragment :state state :block-id "b" :body "two")
        (should (equal rendered '("one")))
        (agent-shell--flush-stream-render state)
        (should (equal (nreverse rendered) '("one" "two")))))))

(ert-deftest agent-shell--stream-render-flushes-on-create-new-test ()
  "A new message must not coalesce into the previous one."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 30)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered))))
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "old")
        (agent-shell--update-streamed-fragment
         :state state :block-id "a" :body "new" :create-new t)
        (should (equal rendered '("old")))
        (agent-shell--flush-stream-render state)
        (should (equal (nreverse rendered) '("old" "new")))))))

(ert-deftest agent-shell--stream-render-timer-flushes-batch-test ()
  "Render a pending batch without waiting for another chunk."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 0.01)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered))))
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "tail")
        (should-not rendered)
        (with-timeout (2 (ert-fail "Timer never flushed the batch"))
          (while (not rendered)
            (accept-process-output nil 0.005)))
        (should (equal rendered '("tail")))
        (should-not (map-elt state :stream-render-timer))
        (should-not (map-elt state :stream-render-pending))))))

(ert-deftest agent-shell--stream-render-timer-defers-mid-redisplay-test ()
  "Keep a batch pending when its timer fires mid-redisplay (issue #953)."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 0.01)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil)
          (unsafe t))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered)))
                ((symbol-function 'agent-shell--text-change-unsafe-p)
                 (lambda () unsafe)))
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "tail")
        (let ((first-timer (map-elt state :stream-render-timer)))
          (with-timeout (2 (ert-fail "Timer never fired"))
            (while (eq first-timer (map-elt state :stream-render-timer))
              (accept-process-output nil 0.005))))
        (should-not rendered)
        (should (map-elt state :stream-render-timer))
        (should (map-elt state :stream-render-pending))
        (setq unsafe nil)
        (with-timeout (2 (ert-fail "Rearmed timer never flushed the batch"))
          (while (not rendered)
            (accept-process-output nil 0.005)))
        (should (equal rendered '("tail")))
        (should-not (map-elt state :stream-render-timer))))))

(ert-deftest agent-shell--stream-render-flush-without-pending-is-noop-test ()
  "Flushing with nothing pending renders nothing."
  (with-temp-buffer
    (let ((state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push args rendered))))
        (agent-shell--flush-stream-render state)
        (should-not rendered)))))

(ert-deftest agent-shell--stream-render-disabled-test ()
  "A nil interval renders every chunk immediately."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval nil)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) rendered))))
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "one")
        (agent-shell--update-streamed-fragment :state state :block-id "a" :body "two")
        (should (equal (nreverse rendered) '("one" "two")))
        (should-not (map-elt state :stream-render-timer))
        (should-not (map-elt state :stream-render-pending))))))

(ert-deftest agent-shell--stream-render-restore-preserves-turn-order-test ()
  "Restored answers must precede the next user prompt."
  (with-temp-buffer
    (comint-mode)
    (let ((agent-shell--stream-render-interval 30)
          (agent-shell-persistent-prompt-enabled nil)
          (state (agent-shell--make-state
                  :buffer (current-buffer)
                  :agent-config '((:shell-prompt . "Agent> "))))
          (rendered nil))
      (map-put! state :pending-restore (agent-shell--make-pending-restore))
      (dolist (entry '(("user_message_chunk" . "first prompt")
                       ("agent_message_chunk" . "first answer")
                       ("user_message_chunk" . "second prompt")
                       ("agent_message_chunk" . "second answer")))
        (agent-shell--append-restore-notification
         state (agent-shell-tests--make-session-update (car entry) (cdr entry))))
      ;; Keep dispatch and both update paths real; record only the UI writes.
      (cl-letf (((symbol-function 'agent-shell--create-bootstrapping-placeholders) #'ignore)
                ((symbol-function 'agent-shell--append-transcript) #'ignore)
                ((symbol-function 'agent-shell--emit-event) #'ignore)
                ((symbol-function 'agent-shell--render-deferred-markup) #'ignore)
                ((symbol-function 'agent-shell--reset-undo-history) #'ignore)
                ((symbol-function 'shell-maker-insert-end-of-prompt-marker) #'ignore)
                ((symbol-function 'agent-shell--effective-restore-verbosity) (lambda (_) 'full))
                ((symbol-function 'agent-shell-viewport--buffer) (lambda (&rest _) nil))
                ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                ((symbol-function 'agent-shell-ui-update-text)
                 (lambda (&rest args) (push (plist-get args :text) rendered)))
                ((symbol-function 'agent-shell-ui-update-fragment)
                 (lambda (model &rest _) (push (map-elt model :body) rendered) nil)))
        (agent-shell--render-pending-restore state)
        (should (equal (nreverse rendered)
                       '("Agent> first prompt" "first answer"
                         "Agent> second prompt" "second answer")))
        (should-not (map-elt state :stream-render-pending))
        (should-not (map-elt state :stream-render-timer))))))

(ert-deftest agent-shell--render-pending-restore-skips-transcript-test ()
  "Replayed history isn't written to the transcript."
  (with-temp-buffer
    (comint-mode)
    (setq-local agent-shell--transcript-file "/tmp/transcript.md")
    (let ((agent-shell--stream-render-interval nil)
          (agent-shell-persistent-prompt-enabled nil)
          (state (agent-shell--make-state
                  :buffer (current-buffer)
                  :agent-config '((:shell-prompt . "Agent> "))))
          (transcript-paths nil))
      (map-put! state :pending-restore (agent-shell--make-pending-restore))
      (dolist (entry '(("user_message_chunk" . "first prompt")
                       ("agent_message_chunk" . "first answer")))
        (agent-shell--append-restore-notification
         state (agent-shell-tests--make-session-update (car entry) (cdr entry))))
      (cl-letf (((symbol-function 'agent-shell--create-bootstrapping-placeholders) #'ignore)
                ((symbol-function 'agent-shell--append-transcript)
                 (lambda (&rest args) (push (plist-get args :file-path) transcript-paths)))
                ((symbol-function 'agent-shell--emit-event) #'ignore)
                ((symbol-function 'agent-shell--render-deferred-markup) #'ignore)
                ((symbol-function 'agent-shell--reset-undo-history) #'ignore)
                ((symbol-function 'shell-maker-insert-end-of-prompt-marker) #'ignore)
                ((symbol-function 'agent-shell--effective-restore-verbosity) (lambda (_) 'full))
                ((symbol-function 'agent-shell-viewport--buffer) (lambda (&rest _) nil))
                ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                ((symbol-function 'agent-shell-ui-update-text) #'ignore)
                ((symbol-function 'agent-shell-ui-update-fragment) #'ignore))
        (agent-shell--render-pending-restore state)
        (should transcript-paths)
        (should-not (seq-some #'identity transcript-paths))
        (should (equal agent-shell--transcript-file "/tmp/transcript.md"))))))

(ert-deftest agent-shell--render-pending-restore-keeps-skipped-turn-state-test ()
  "Commands sent in a turn left out of the replay still reach STATE."
  (dolist (verbosity '(last first-last))
    (with-temp-buffer
      (comint-mode)
      (let ((agent-shell--stream-render-interval nil)
            (agent-shell-persistent-prompt-enabled nil)
            (state (agent-shell--make-state
                    :buffer (current-buffer)
                    :agent-config '((:shell-prompt . "Agent> "))))
            (rendered nil))
        (map-put! state :pending-restore (agent-shell--make-pending-restore))
        (dolist (entry '(("user_message_chunk" . "first prompt")
                         ("agent_message_chunk" . "first answer")
                         ("user_message_chunk" . "second prompt")
                         ("agent_message_chunk" . "second answer")
                         ("user_message_chunk" . "third prompt")
                         ("agent_message_chunk" . "third answer")))
          (agent-shell--append-restore-notification
           state (agent-shell-tests--make-session-update (car entry) (cdr entry)))
          ;; Sent mid-history, inside the second (skipped) turn.
          (when (equal (cdr entry) "second prompt")
            (agent-shell--append-restore-notification
             state '((method . "session/update")
                     (params . ((update . ((sessionUpdate . "available_commands_update")
                                           (availableCommands
                                            . [((name . "review")
                                                (description . "Review"))])))))))))
        (cl-letf (((symbol-function 'agent-shell--create-bootstrapping-placeholders) #'ignore)
                  ((symbol-function 'agent-shell--append-transcript) #'ignore)
                  ((symbol-function 'agent-shell--emit-event) #'ignore)
                  ((symbol-function 'agent-shell--render-deferred-markup) #'ignore)
                  ((symbol-function 'agent-shell--reset-undo-history) #'ignore)
                  ((symbol-function 'shell-maker-insert-end-of-prompt-marker) #'ignore)
                  ((symbol-function 'agent-shell--effective-restore-verbosity)
                   (lambda (_) verbosity))
                  ((symbol-function 'agent-shell-viewport--buffer) (lambda (&rest _) nil))
                  ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell-ui-update-text)
                   (lambda (&rest args) (push (plist-get args :text) rendered)))
                  ((symbol-function 'agent-shell-ui-update-fragment)
                   (lambda (model &rest _) (push (map-elt model :body) rendered) nil)))
          (agent-shell--render-pending-restore state)
          (should (equal (map-elt state :available-commands)
                         [((name . "review") (description . "Review"))]))
          (should-not (member "Agent> second prompt" rendered))
          (should-not (member "second answer" rendered))
          (should (member "Agent> third prompt" rendered))
          (should (member "third answer" rendered)))))))

(ert-deftest agent-shell--stream-render-flushes-on-session-push-end-test ()
  "A pushed turn's pending text renders before the next turn starts.

`session_push_end' finishes the turn and dispatches any queued prompt,
which bumps `:request-count'.  A batch left pending until then would
render under the queued prompt's namespace, after its text."
  (with-temp-buffer
    (let ((agent-shell--stream-render-interval 30)
          (state (agent-shell--make-state :buffer (current-buffer)))
          (rendered nil))
      (map-put! state :request-count 1)
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _)
                   (push (map-elt state :request-count) rendered)))
                ((symbol-function 'agent-shell-experimental--on-session-push-end)
                 (lambda (&rest _)
                   (should rendered)
                   ;; Stand in for the queued prompt `on-finished' dispatches.
                   (map-put! state :request-count 2))))
        (agent-shell--update-streamed-fragment
         :state state :block-id "a" :body "pushed answer")
        (agent-shell--on-notification
         :state state
         :acp-notification '((method . "session/update")
                             (params
                              (update
                               (sessionUpdate . "session_push_end")))))
        (should (equal rendered '(1)))
        (should-not (map-elt state :stream-render-pending))
        (should-not (map-elt state :stream-render-timer))))))

(ert-deftest agent-shell--on-notification-session-info-update-test ()
  "Test `session_info_update' updates the session title.

Drives an ACP `session/update' notification through
`agent-shell--on-notification' and asserts the title from the update
is handed to `agent-shell--set-session-title'."
  (with-temp-buffer
    (let ((state (list (cons :buffer (current-buffer))
                       (cons :last-entry-type nil)
                       (cons :last-activity-time nil)))
          (title nil))
      (cl-letf (((symbol-function 'agent-shell--set-session-title)
                 (lambda (new-title) (setq title new-title))))
        (agent-shell--on-notification
         :state state
         :acp-notification '((method . "session/update")
                             (params
                              (update
                               (sessionUpdate . "session_info_update")
                               (title . "Render Tool Updates")))))
        (should (equal title "Render Tool Updates"))))))

(ert-deftest agent-shell--collect-attached-files-test ()
  "Test `agent-shell--collect-attached-files' function."
  ;; Test with empty list
  (should (equal (agent-shell--collect-attached-files '()) '()))

  ;; Test with resource block
  (let ((blocks '(((type . "resource")
                   (resource . ((uri . "file:///path/to/file.txt")
                                (text . "content"))))
                  ((type . "text")
                   (text . "some text")))))
    (let ((uris (agent-shell--collect-attached-files blocks)))
      (should (= (length uris) 1))
      (should (equal (car uris) "file:///path/to/file.txt"))))

  ;; Test with resource_link block
  (let ((blocks '(((type . "resource_link")
                   (uri . "file:///path/to/file.txt")
                   (name . "file.txt"))
                  ((type . "text")
                   (text . "some text")))))
    (let ((uris (agent-shell--collect-attached-files blocks)))
      (should (= (length uris) 1))
      (should (equal (car uris) "file:///path/to/file.txt"))))

  ;; Test with multiple files
  (let ((blocks '(((type . "resource_link")
                   (uri . "file:///path/to/file1.txt"))
                  ((type . "text")
                   (text . " "))
                  ((type . "resource_link")
                   (uri . "file:///path/to/file2.txt")))))
    (let ((uris (agent-shell--collect-attached-files blocks)))
      (should (= (length uris) 2)))))

(ert-deftest agent-shell--get-numbered-region-test ()
  "Test `agent-shell--get-numbered-region' preserves selection and respects TRIM."
  (with-temp-buffer
    ;; Lines: 1="", 2="foo", 3="", 4="bar", 5="" (including trailing newline).
    (insert "
foo

bar

")
    ;; Without TRIM: empty boundary lines (1 and 5) are preserved.
    (should (equal (agent-shell--get-numbered-region
                    :buffer (current-buffer)
                    :from (point-min)
                    :to (point-max))
                   (string-join
                    '("   1: " "   2: foo" "   3: " "   4: bar" "   5: ")
                    "\n")))
    ;; With TRIM: empty boundary lines are stripped, internal empty kept.
    (should (equal (agent-shell--get-numbered-region
                    :buffer (current-buffer)
                    :from (point-min)
                    :to (point-max)
                    :trim t)
                   (string-join
                    '("   2: foo" "   3: " "   4: bar")
                    "\n"))))
  (with-temp-buffer
    (insert "foo
bar
baz
")
    (let (from to)
      (goto-char (point-min))
      (forward-line 1)
      (setq from (point))
      (forward-line 1)
      (setq to (point))
      ;; When selecting whole lines including trailing newline, adjust
      ;; region-end
      (should (equal (agent-shell--get-numbered-region
                    :buffer (current-buffer)
                    :from from
                    :to to)
                   "   2: bar")))))

(ert-deftest agent-shell--get-region-context-preserves-source-faces-only ()
  "Region context must keep faces but not source control properties.

A `markdown-mode' source buffer fonts emphasis markup (e.g. underscores)
with `invisible' and `face' properties.  When a single-line region is
grabbed for the file-link preview, source control properties must not
leak into the context, otherwise the compose buffer may hide literal
text.  Face properties are intentionally preserved for syntax
highlighting."
  (let* ((temp-file (make-temp-file "agent-shell-region" nil ".txt"))
         (default-directory (file-name-directory temp-file)))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "_hello_world_"))
          (with-current-buffer (find-file-noselect temp-file)
            ;; Simulate markdown-mode font-lock properties on the
            ;; underscores, as a real markdown/poly-markdown buffer
            ;; would carry.
            (put-text-property (point-min) (point-max)
                               'face 'markdown-markup-face)
            (put-text-property (point-min) (point-max)
                               'font-lock-face 'font-lock-string-face)
            (goto-char (point-min))
            (while (search-forward "_" nil t)
              (put-text-property (1- (point)) (point)
                                 'invisible 'markdown-markup))
            (goto-char (point-min))
            (set-mark (point-max))
            (activate-mark)
            (let ((ctx (agent-shell--get-region-context :deactivate t)))
              (should-not (text-property-any 0 (length ctx)
                                             'invisible 'markdown-markup ctx))
              (should (text-property-any 0 (length ctx)
                                         'face 'markdown-markup-face ctx))
              (should (text-property-any 0 (length ctx)
                                         'font-lock-face
                                         'font-lock-string-face ctx)))))
      (when (find-buffer-visiting temp-file)
        (with-current-buffer (find-buffer-visiting temp-file)
          (set-buffer-modified-p nil)))
      (ignore-errors (delete-file temp-file)))))

(ert-deftest agent-shell--get-region-context-labels-line-numbers ()
  "Region context label lists a single line once and a range otherwise.

For example, \"region.el:2\" for a single-line region and
\"region.el:1-3\" for a multi-line one."
  (let ((project-dir (file-name-as-directory
                      (make-temp-file "agent-shell-region" t))))
    (unwind-protect
        (with-temp-buffer
          (insert "one\ntwo\nthree\n")
          (setq buffer-file-name (expand-file-name "region.el" project-dir))
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (forward-line 1)
          (set-mark (point))
          (end-of-line)
          (activate-mark)
          (should (string-prefix-p "region.el:2\n"
                                   (agent-shell--get-region-context
                                    :agent-cwd project-dir)))
          (set-mark (point-min))
          (goto-char (point-max))
          (activate-mark)
          (should (string-prefix-p "region.el:1-3\n"
                                   (agent-shell--get-region-context
                                    :agent-cwd project-dir)))
          (setq buffer-file-name nil))
      (delete-directory project-dir t))))

(ert-deftest agent-shell--get-numbered-region-preserves-source-faces-only ()
  "Numbered region preview must keep faces but not source control properties.

A multi-line region spanning lines that carry foreign properties (e.g.
markdown-mode's `invisible' on emphasis markup) must drop control
properties so the compose buffer shows literal source text.  Face
properties are intentionally preserved for syntax highlighting."
  (with-temp-buffer
    (insert "_hello_
_world_")
    (put-text-property (point-min) (point-max) 'face 'markdown-markup-face)
    (put-text-property (point-min) (point-max)
                       'font-lock-face 'font-lock-string-face)
    (goto-char (point-min))
    (while (search-forward "_" nil t)
      (put-text-property (1- (point)) (point) 'invisible 'markdown-markup))
    (let ((result (agent-shell--get-numbered-region
                   :buffer (current-buffer)
                   :from (point-min)
                   :to (point-max))))
      (should-not (text-property-any 0 (length result)
                                     'invisible 'markdown-markup result))
      (should (text-property-any 0 (length result)
                                 'face 'markdown-markup-face result))
      (should (text-property-any 0 (length result)
                                 'font-lock-face
                                 'font-lock-string-face result)))))

(ert-deftest agent-shell--expand-truncated-regions-test ()
  "Test `agent-shell--expand-truncated-regions' substitutes marked spans for their full text."
  ;; No marked regions: prompt unchanged.
  (should (equal (agent-shell--expand-truncated-regions "plain prompt") "plain prompt"))

  ;; Single marked region: span replaced with `agent-shell-region-text'.
  (let* ((preview (propertize "1: foo\n   Expand..."
                              'agent-shell-region-id 'r1
                              'agent-shell-region-text "1: foo\n2: bar\n3: baz"))
         (prompt (concat "before " preview " after")))
    (should (equal (agent-shell--expand-truncated-regions prompt)
                   "before 1: foo\n2: bar\n3: baz after")))

  ;; Multiple marked regions: each expanded; forward iteration handles all.
  (let* ((a (propertize "A-preview"
                        'agent-shell-region-id 'a
                        'agent-shell-region-text "A-full"))
         (b (propertize "B-preview"
                        'agent-shell-region-id 'b
                        'agent-shell-region-text "B-full-LONGER"))
         (prompt (concat "x " a " y " b " z")))
    (should (equal (agent-shell--expand-truncated-regions prompt)
                   "x A-full y B-full-LONGER z")))

  ;; Region with id but missing text property: span left alone.
  (let ((prompt (concat "keep "
                        (propertize "preview" 'agent-shell-region-id 'r)
                        " me")))
    (should (equal (agent-shell--expand-truncated-regions prompt) "keep preview me"))))

(ert-deftest agent-shell--send-command-integration-test ()
  "Integration test: verify `agent-shell--send-command' calls ACP correctly."
  (let ((sent-request nil)
        (agent-shell--state (list
                             (cons :client 'test-client)
                             (cons :session (list (cons :id "test-session") (cons :title nil)))
                             (cons :prompt-capabilities '((:embedded-context . t)))
                             (cons :buffer (current-buffer))
                             (cons :last-entry-type nil)
                             (cons :active-requests nil)
                             (cons :idle-timer nil))))

    ;; Mock acp-send-request to capture what gets sent;
    ;; stub viewport--buffer to avoid interactive shell-buffer prompt in batch.
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq sent-request args)))
              ((symbol-function 'agent-shell-viewport--buffer)
               (lambda (&rest _) nil)))

      ;; Send a simple command
      (agent-shell--send-command
       :prompt "Hello agent"
       :shell-buffer nil)

      ;; Verify request was sent
      (should sent-request)

      ;; Verify basic request structure
      (let* ((request (plist-get sent-request :request))
             (params (map-elt request :params))
             (prompt (map-elt params 'prompt)))
        (should prompt)
        (should (equal prompt '[((type . "text") (text . "Hello agent"))]))))))

(ert-deftest agent-shell--send-command-error-fallback-test ()
  "Test `agent-shell--send-command' falls back to plain text on error.
The fallback triggers when `agent-shell--build-content-blocks' fails."
  (let ((sent-request nil)
        (agent-shell--state (list
                             (cons :client 'test-client)
                             (cons :session (list (cons :id "test-session") (cons :title nil)))
                             (cons :prompt-capabilities '((:embedded-context . t)))
                             (cons :buffer (current-buffer))
                             (cons :last-entry-type nil)
                             (cons :active-requests nil)
                             (cons :idle-timer nil))))

    ;; Mock build-content-blocks to throw an error;
    ;; stub viewport--buffer to avoid interactive shell-buffer prompt in batch.
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--build-content-blocks)
               (lambda (_prompt)
                 (error "Simulated error in build-content-blocks")))
              ((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq sent-request args)))
              ((symbol-function 'agent-shell-viewport--buffer)
               (lambda (&rest _) nil)))

      ;; First, verify that build-content-blocks actually throws an error
      (should-error (agent-shell--build-content-blocks "Test prompt")
                    :type 'error)

      ;; Now verify send-command handles the error gracefully
      (agent-shell--send-command
       :prompt "Test prompt with @file.txt"
       :shell-buffer nil)

      ;; Verify request was sent (fallback succeeded)
      (should sent-request)

      ;; Verify it fell back to plain text
      (let* ((request (plist-get sent-request :request))
             (params (map-elt request :params))
             (prompt (map-elt params 'prompt)))
        ;; Should still have a prompt
        (should prompt)
        ;; Should be a single text block with the original prompt
        (should (equal prompt '[((type . "text") (text . "Test prompt with @file.txt"))]))))))

(ert-deftest agent-shell--send-command-emits-turn-complete-event-test ()
  "Test `agent-shell--send-command' emits turn-complete on success."
  (let ((received-events nil)
        (captured-on-success nil)
        (agent-shell--state (list (cons :buffer (current-buffer))
                                  (cons :event-subscriptions nil)
                                  (cons :client 'test-client)
                                  (cons :session (list (cons :id "test-session") (cons :title nil)))
                                  (cons :last-entry-type nil)
                                  (cons :tool-calls nil)
                                  (cons :usage (list (cons :total-tokens 0)))
                                  (cons :usage-fragment-request-count nil)
                                  (cons :idle-timer nil)))
        (agent-shell-show-busy-indicator nil)
        (agent-shell-show-usage-at-turn-end nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq captured-on-success (plist-get args :on-success))))
              ((symbol-function 'agent-shell--finish-output)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell--prompt-queue-process-next)
               (lambda (&rest _))))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :event 'turn-complete
       :on-event (lambda (event)
                   (push event received-events)))
      (agent-shell--send-command
       :prompt "Hello"
       :shell-buffer (current-buffer))
      ;; Simulate the ACP response arriving
      (should captured-on-success)
      (funcall captured-on-success
               `((stopReason . "end_turn")
                 (usage . ((totalTokens . 1500)))))
      (should (= (length received-events) 1))
      (let ((data (map-elt (car received-events) :data)))
        (should (equal (map-elt data :stop-reason) "end_turn"))
        (should (equal (map-elt (map-elt data :usage) :total-tokens)
                       1500))))))

(ert-deftest agent-shell--send-command-turn-end-usage-test ()
  "Test the turn-end usage block follows the usage defcustoms."
  (dolist (expand '(nil t))
    (let ((captured-on-success nil)
          (fragment nil)
          (agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :client 'test-client)
                                    (cons :session (list (cons :id "test-session") (cons :title nil)))
                                    (cons :last-entry-type nil)
                                    (cons :tool-calls nil)
                                    (cons :usage (list (cons :total-tokens 0)))
                                    (cons :usage-fragment-request-count nil)
                                    (cons :idle-timer nil)))
          (agent-shell-show-busy-indicator nil)
          (agent-shell-show-usage-at-turn-end t)
          (agent-shell-usage-expand-by-default expand)
          (agent-shell-usage-format-function
           (lambda (usage)
             (format "total=%s" (map-elt usage :total-tokens)))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq captured-on-success (plist-get args :on-success))))
                ((symbol-function 'agent-shell--finish-output)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (setq fragment args)))
                ((symbol-function 'agent-shell--prompt-queue-process-next)
                 (lambda (&rest _)))
                ((symbol-function 'shell-maker-busy)
                 (lambda () t)))
        (agent-shell--send-command
         :prompt "Hello"
         :shell-buffer (current-buffer))
        (funcall captured-on-success
                 `((stopReason . "end_turn")
                   (usage . ((totalTokens . 1500)))))
        (should (equal (plist-get fragment :body) "total=1500"))
        (should (eq (plist-get fragment :expanded) expand))))))

(ert-deftest agent-shell-usage-format-functions-test ()
  "Test the built-in usage format functions."
  (let ((usage (list (cons :quota (list (list (cons :name "5-hour limit")
                                              (cons :used-percent 0))
                                        (list (cons :name "Weekly limit")
                                              (cons :used-percent 15))
                                        (list (cons :name "Extra usage")
                                              (cons :description "Disabled by your organization"))))
                     (cons :input-tokens 1000)
                     (cons :total-tokens 1110)
                     (cons :context-used 6000)
                     (cons :context-size 1000000)
                     (cons :cost-amount 0.01)
                     (cons :cost-currency "USD"))))
    (should (equal (substring-no-properties
                    (agent-shell-usage-one-line-format usage))
                   "Context: 0.6% (6k/1m) Cost: $0.01 Weekly limit: 15%"))
    (should (equal (substring-no-properties
                    (agent-shell-usage-multiline-format usage))
                   "Context       0.6% ░░░░░░░░
5-hour limit    0% ░░░░░░░░
Weekly limit   15% █░░░░░░░

Cost          $0.01
Extra usage   Disabled by your organization")))
  ;; Tokens alone have nothing to show.
  (should (equal (agent-shell-usage-multiline-format
                  (list (cons :total-tokens 1110)))
                 ""))
  (should (equal (agent-shell-usage-one-line-format
                  (list (cons :total-tokens 1110)))
                 "")))

(ert-deftest agent-shell--usage-headline-test ()
  "Test `agent-shell--usage-headline' shows context and plan usage with data."
  (should (equal (substring-no-properties
                  (agent-shell--usage-headline
                   (list (cons :context-used 6000)
                         (cons :context-size 1000000)
                         (cons :quota (list (list (cons :name "Weekly limit")
                                                  (cons :used-percent 15)))))))
                 "Context: 0.6% ░░░░░░░░ Weekly limit: 15% █░░░░░░░"))
  (should (equal (substring-no-properties
                  (agent-shell--usage-headline
                   (list (cons :quota (list (list (cons :name "Weekly limit")
                                                  (cons :used-percent 15)))))))
                 "Weekly limit: 15% █░░░░░░░"))
  ;; Labels are headings, numbers default and bars secondary, until
  ;; context needs attention.
  (let ((headline (agent-shell--usage-headline
                   (list (cons :context-used 100000)
                         (cons :context-size 1000000)
                         (cons :quota (list (list (cons :name "Weekly limit")
                                                  (cons :used-percent 15))))))))
    (should (eq (get-text-property 0 'face headline) 'agent-shell-section-heading))
    (should (eq (get-text-property (string-search "10.0%" headline) 'face headline)
                'default))
    (should (eq (get-text-property (string-search "█░░░░░░░" headline) 'face headline)
                'agent-shell-secondary))
    (should (eq (get-text-property (string-search "Weekly" headline) 'face headline)
                'agent-shell-section-heading))
    (should (eq (get-text-property (string-search "15%" headline) 'face headline)
                'default)))
  (let ((headline (agent-shell--usage-headline
                   (list (cons :context-used 700000)
                         (cons :context-size 1000000)))))
    (should (eq (get-text-property (string-search "70.0%" headline) 'face headline)
                'agent-shell-warning)))
  (should-not (agent-shell--usage-headline (list (cons :total-tokens 1110)))))

(ert-deftest agent-shell--send-command-asks-to-drain-queue-on-cancel-test ()
  "Test a cancelled turn moves on to the queued prompts only if confirmed.

Declining shows how to manage the prompts left queued, without listing
them again: the question already did."
  (dolist (answer '(t nil))
    (let ((captured-on-success nil)
          (processed nil)
          (displayed nil)
          (agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :client 'test-client)
                                    (cons :session (list (cons :id "test-session") (cons :title nil)))
                                    (cons :last-entry-type nil)
                                    (cons :tool-calls nil)
                                    (cons :pending-prompts (list "sorted by size"))
                                    (cons :usage (list (cons :total-tokens 0)))
                                    (cons :idle-timer nil)))
          (agent-shell-show-busy-indicator nil)
          (agent-shell-show-usage-at-turn-end nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq captured-on-success (plist-get args :on-success))))
                ((symbol-function 'agent-shell--finish-output)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--prompt-queue-display)
                 (lambda (&rest args) (setq displayed args)))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _) answer))
                ((symbol-function 'agent-shell--prompt-queue-process-next)
                 (lambda (&rest _) (setq processed t))))
        (agent-shell--send-command
         :prompt "Hello"
         :shell-buffer (current-buffer))
        (should captured-on-success)
        (funcall captured-on-success '((stopReason . "cancelled")))
        (should (eq processed answer))
        (should (equal displayed (unless answer '(:skip-summary t))))))))

(ert-deftest agent-shell--send-command-emits-input-submitted-with-prompt-test ()
  "Test `input-submitted' carries the expanded prompt text."
  (let ((received-events nil)
        (agent-shell--state (list (cons :buffer (current-buffer))
                                  (cons :event-subscriptions nil)
                                  (cons :client 'test-client)
                                  (cons :session (list (cons :id "test-session") (cons :title nil)))
                                  (cons :last-entry-type nil)
                                  (cons :tool-calls nil)
                                  (cons :idle-timer nil)))
        (agent-shell-show-busy-indicator nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell--finish-output)
               (lambda (&rest _))))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :event 'input-submitted
       :on-event (lambda (event)
                   (push event received-events)))
      (agent-shell--send-command
       :prompt (concat "Explain "
                       (propertize "region.el:1-10"
                                   'agent-shell-region-id "region-1"
                                   'agent-shell-region-text "(defun hello ())"))
       :shell-buffer (current-buffer))
      (should (= (length received-events) 1))
      (let ((prompt (map-nested-elt (car received-events) '(:data :prompt))))
        ;; Truncated regions are expanded, and no text properties leak out.
        (should (equal prompt "Explain (defun hello ())"))
        (should-not (text-properties-at 0 prompt))))))

(ert-deftest agent-shell--send-command-preserves-viewport-edit-draft-test ()
  "Sending a command must not disturb an in-progress viewport edit draft.

When a queued or external request is processed while the user is
composing in the viewport edit buffer, `agent-shell--send-command'
must leave that buffer untouched.  It only refreshes the viewport
when it is displaying the conversation (view mode), so an active
compose buffer keeps its draft in place and stays in edit mode."
  (let ((agent-shell-header-style 'graphical)
        (agent-shell-show-busy-indicator nil)
        (agent-shell--state (list (cons :buffer (current-buffer))
                                  (cons :event-subscriptions nil)
                                  (cons :client 'test-client)
                                  (cons :session (list (cons :id "test-session")
                                                       (cons :title "a title")))
                                  (cons :last-entry-type nil)
                                  (cons :tool-calls nil)
                                  (cons :idle-timer nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell--append-transcript)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell--set-session-title)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell-viewport--update-header)
               (lambda (&rest _)))
              ((symbol-function 'agent-shell-viewport--position)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (let ((viewport-buffer (current-buffer)))
          (agent-shell-viewport-edit-mode)
          (insert "my important draft")
          (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) viewport-buffer)))
            (agent-shell--send-command
             :prompt "queued prompt"
             :shell-buffer (current-buffer)))
          ;; The draft is left in place, untouched.
          (should (string-match-p "my important draft" (buffer-string)))
          ;; The buffer stays in edit mode, not hijacked to view mode.
          (should (derived-mode-p 'agent-shell-viewport-edit-mode))
          ;; The submitted prompt did not take over the buffer.
          (should-not (string-match-p "queued prompt" (buffer-string)))
          ;; No snapshot is needed since nothing was wiped.
          (should-not agent-shell-viewport--compose-snapshot))))))

(ert-deftest agent-shell-viewport-search-history-test ()
  "Candidates are offered newest first, without repeats."
  (let ((agent-shell-header-style 'graphical)
        (shell-buffer (generate-new-buffer " *test-shell*"))
        (offered))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
                   (lambda (&rest _) shell-buffer))
                  ((symbol-function 'agent-shell-viewport--position)
                   (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell-viewport--update-header)
                   (lambda (&rest _) nil))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt collection &rest _)
                     ;; Completion UIs query from the minibuffer, where
                     ;; `comint-input-ring' isn't the shell's.
                     (with-temp-buffer
                       (setq offered
                             (funcall (completion-metadata-get
                                       (completion-metadata "" collection nil)
                                       'display-sort-function)
                                      (all-completions "" collection))))
                     "cc")))
          (with-current-buffer shell-buffer
            (setq-local comint-input-ring (make-ring 10))
            (seq-do (lambda (input)
                      (ring-insert comint-input-ring input))
                    '("bbb" "a" "" "cc" "a")))
          (with-temp-buffer
            (agent-shell-viewport-edit-mode)
            (agent-shell-viewport-search-history)
            (should (equal offered '("a" "cc" "bbb")))
            (should (equal (buffer-string) "cc"))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-viewport-compose-send-and-dismiss-test ()
  "Composed prompts are sent, cleared, and dismissed or kept.

`agent-shell-viewport--compose-queue' hands the draft onward and clears
the compose buffer; `agent-shell-viewport-compose-send-and-dismiss'
additionally dismisses the window.  An empty draft signals an error.

Both seams are stubbed, since where the draft goes depends on whether a
turn is running: mid-turn through `agent-shell--busy-submit', otherwise
straight to the shell."
  (let ((agent-shell-header-style 'graphical)
        queued dismissed)
    (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
               (lambda (&rest _) (current-buffer)))
              ((symbol-function 'agent-shell--busy-submit)
               (lambda (&rest args) (setq queued (plist-get args :prompt))))
              ((symbol-function 'agent-shell--insert-to-shell-buffer)
               (lambda (&rest args) (setq queued (plist-get args :text))))
              ((symbol-function 'agent-shell-viewport--dismiss)
               (lambda (&rest _) (setq dismissed t)))
              ((symbol-function 'agent-shell-viewport--position)
               (lambda (&rest _) nil))
              ((symbol-function 'agent-shell-viewport--update-header)
               (lambda (&rest _) nil)))
      ;; Sends, clears the draft, and dismisses the window.
      (with-temp-buffer
        (agent-shell-viewport-edit-mode)
        (insert "my prompt")
        (agent-shell-viewport-compose-send-and-dismiss)
        (should (equal queued "my prompt"))
        (should (string-empty-p (string-trim (buffer-string))))
        (should dismissed))
      ;; Keep composing: sends and clears, but does not dismiss.
      (setq queued nil dismissed nil)
      (with-temp-buffer
        (agent-shell-viewport-edit-mode)
        (insert "another prompt")
        (agent-shell-viewport--compose-queue)
        (should (equal queued "another prompt"))
        (should (string-empty-p (string-trim (buffer-string))))
        (should-not dismissed))
      ;; An empty draft is rejected.
      (setq queued nil)
      (with-temp-buffer
        (agent-shell-viewport-edit-mode)
        (should-error (agent-shell-viewport-compose-send-and-dismiss))
        (should-not queued)))))

(ert-deftest agent-shell--format-diff-as-text-test ()
  "Test `agent-shell--format-diff-as-text' function."
  ;; Test nil input
  (should (equal (agent-shell--format-diff-as-text nil) nil))

  ;; Test basic diff formatting
  (let* ((old-text "line 1\nline 2\nline 3\n")
         (new-text "line 1\nline 2 modified\nline 3\n")
         (diff-info `((:old . ,old-text)
                      (:new . ,new-text)
                      (:file . "test.txt")))
         (result (agent-shell--format-diff-as-text diff-info)))

    ;; Should return a string
    (should (stringp result))

    ;; Should NOT contain file header lines with timestamps (they should be stripped)
    (should-not (string-match-p "^---" result))
    (should-not (string-match-p "^\\+\\+\\+" result))

    ;; Should contain unified diff hunk headers
    (should (string-match-p "^@@" result))

    ;; Should contain the actual changes
    (should (string-match-p "^-line 2" result))
    (should (string-match-p "^\\+line 2 modified" result))

    ;; Should have syntax highlighting (text properties)
    (let ((has-diff-face nil))
      (dotimes (i (length result))
        (when (get-text-property i 'font-lock-face result)
          (setq has-diff-face t)))
      (should has-diff-face))))

(ert-deftest agent-shell--diff-line-stats-test ()
  "Test `agent-shell--diff-line-stats' function."
  ;; Test nil input
  (should (equal (agent-shell--diff-line-stats nil) nil))

  ;; Test a replacement of 5 old lines with 23 new lines
  (let* ((old-text (mapconcat (lambda (n) (format "old line %d" n))
                              (number-sequence 1 5) "\n"))
         (new-text (mapconcat (lambda (n) (format "new line %d" n))
                              (number-sequence 1 23) "\n"))
         (stats (agent-shell--diff-line-stats `((:old . ,old-text)
                                                (:new . ,new-text)))))
    (should (equal (map-elt stats :added) 23))
    (should (equal (map-elt stats :removed) 5)))

  ;; Test a new file (no old text)
  (let ((stats (agent-shell--diff-line-stats '((:old . "") (:new . "a\nb\nc")))))
    (should (equal (map-elt stats :added) 3))
    (should (equal (map-elt stats :removed) 0)))

  ;; Test a deletion (no new text)
  (let ((stats (agent-shell--diff-line-stats '((:old . "a\nb\nc\nd") (:new . "")))))
    (should (equal (map-elt stats :added) 0))
    (should (equal (map-elt stats :removed) 4)))

  ;; Test a single-line swap
  (let ((stats (agent-shell--diff-line-stats '((:old . "a\nb\nc") (:new . "a\nB\nc")))))
    (should (equal (map-elt stats :added) 1))
    (should (equal (map-elt stats :removed) 1)))

  ;; Test no change
  (let ((stats (agent-shell--diff-line-stats '((:old . "a\nb") (:new . "a\nb")))))
    (should (equal (map-elt stats :added) 0))
    (should (equal (map-elt stats :removed) 0))))

(ert-deftest agent-shell--format-diff-line-stats-test ()
  "Test `agent-shell--format-diff-line-stats' function."
  ;; Test nil input
  (should (equal (agent-shell--format-diff-line-stats nil) nil))

  ;; Test no change returns nil rather than an empty summary
  (should (equal (agent-shell--format-diff-line-stats
                  '((:old . "a\nb") (:new . "a\nb")))
                 nil))

  ;; Test added and removed
  (should (equal (substring-no-properties
                  (agent-shell--format-diff-line-stats
                   '((:old . "a\nb\nc") (:new . "a\nB\nc"))))
                 "+1 -1"))

  ;; Test additions only (no leading/trailing space)
  (should (equal (substring-no-properties
                  (agent-shell--format-diff-line-stats
                   '((:old . "") (:new . "x\ny\nz"))))
                 "+3"))

  ;; Test deletions only
  (should (equal (substring-no-properties
                  (agent-shell--format-diff-line-stats
                   '((:old . "x\ny") (:new . ""))))
                 "-2")))

(ert-deftest agent-shell--make-diff-infos-test ()
  "Test `agent-shell--make-diff-infos' function."
  ;; Test no diff content
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . [((type . "text") (text . "hello"))])))
                 nil))

  ;; Test a single diff object in content
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . ((type . "diff")
                                               (oldText . "a")
                                               (newText . "b")
                                               (path . "foo.el")))))
                 '(((:old . "a") (:new . "b") (:file . "foo.el")))))

  ;; Test multiple diff items in a content vector (issue #580)
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . [((type . "diff")
                                                (oldText . "a1")
                                                (newText . "b1")
                                                (path . "one.el"))
                                               ((type . "text")
                                                (text . "ignore me"))
                                               ((type . "diff")
                                                (oldText . "a2")
                                                (newText . "b2")
                                                (path . "two.el"))])))
                 '(((:old . "a1") (:new . "b1") (:file . "one.el"))
                   ((:old . "a2") (:new . "b2") (:file . "two.el")))))

  ;; Test oldText defaulting to "" for new files
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . [((type . "diff")
                                                (newText . "new")
                                                (path . "created.el"))])))
                 '(((:old . "") (:new . "new") (:file . "created.el")))))

  ;; Test the ACP `locations' line is carried as a hint when its path
  ;; matches the diff.
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . ((type . "diff")
                                               (oldText . "a")
                                               (newText . "b")
                                               (path . "foo.el")))
                                   (locations . [((path . "foo.el") (line . 42))])))
                 '(((:old . "a") (:new . "b") (:file . "foo.el") (:line . 42)))))

  ;; Test a non-matching location path contributes no hint.
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((content . ((type . "diff")
                                               (oldText . "a")
                                               (newText . "b")
                                               (path . "foo.el")))
                                   (locations . [((path . "other.el") (line . 42))])))
                 '(((:old . "a") (:new . "b") (:file . "foo.el")))))

  ;; Test a diff from goose's before/after rawInput (issue #569)
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call '((rawInput . ((path . "/tmp/test.txt")
                                                (before . "")
                                                (after . "Test")))))
                 '(((:old . "") (:new . "Test") (:file . "/tmp/test.txt"))))))

(ert-deftest agent-shell--make-diff-infos-multi-hunk-test ()
  "Test a multi-hunk rawInput diff yields one diff info per hunk.
Based on Copilot traffic from
https://github.com/xenodium/agent-shell/issues/931."
  (should (equal (agent-shell--make-diff-infos
                  :acp-tool-call
                  '((rawInput . ((fileName . "/home/ivan/code/flakes/flake.nix")
                                 (diff . "diff --git a/flake.nix b/flake.nix
index 0000000..0000000 100644
--- a/flake.nix
+++ b/flake.nix
@@ -29,4 +29,3 @@
     };
\s
-    plasma-manager = {};
     emacs-overlay = {
@@ -179,3 +171,2 @@
               sharedNixSettings
-              inputs.plasma-manager.homeModules.plasma-manager
               ./hosts/home.nix
")))))
                 '(((:old . "    };\n\n    plasma-manager = {};\n    emacs-overlay = {\n")
                    (:new . "    };\n\n    emacs-overlay = {\n")
                    (:file . "/home/ivan/code/flakes/flake.nix")
                    (:line . 29))
                   ((:old . "              sharedNixSettings\n              inputs.plasma-manager.homeModules.plasma-manager\n              ./hosts/home.nix\n")
                    (:new . "              sharedNixSettings\n              ./hosts/home.nix\n")
                    (:file . "/home/ivan/code/flakes/flake.nix")
                    (:line . 179))))))

(ert-deftest agent-shell--diffs-line-stats-test ()
  "Test `agent-shell--diffs-line-stats' aggregates across diffs."
  ;; Test nil input
  (should (equal (agent-shell--diffs-line-stats nil) nil))

  ;; Test counts are summed across every diff
  (let ((stats (agent-shell--diffs-line-stats
                '(((:old . "a\nb\nc") (:new . "a\nB\nc"))
                  ((:old . "") (:new . "x\ny\nz"))))))
    (should (equal (map-elt stats :added) 4))
    (should (equal (map-elt stats :removed) 1))))

(ert-deftest agent-shell--format-diffs-line-stats-test ()
  "Test `agent-shell--format-diffs-line-stats' function."
  ;; Test nil input
  (should (equal (agent-shell--format-diffs-line-stats nil) nil))

  ;; Test aggregated summary across diffs
  (should (equal (substring-no-properties
                  (agent-shell--format-diffs-line-stats
                   '(((:old . "a\nb\nc") (:new . "a\nB\nc"))
                     ((:old . "") (:new . "x\ny\nz")))))
                 "+4 -1")))

(ert-deftest agent-shell--format-diffs-as-text-test ()
  "Test `agent-shell--format-diffs-as-text' function."
  ;; Test nil input
  (should (equal (agent-shell--format-diffs-as-text nil) nil))

  ;; Test each diff is rendered under a header naming its file
  (let ((result (substring-no-properties
                 (agent-shell--format-diffs-as-text
                  '(((:old . "a\n") (:new . "b\n") (:file . "one.el"))
                    ((:old . "c\n") (:new . "d\n") (:file . "two.el")))))))
    (should (string-match-p "one.el" result))
    (should (string-match-p "two.el" result))
    (should (string-match-p "^-a" result))
    (should (string-match-p "^\\+b" result))
    (should (string-match-p "^-c" result))
    (should (string-match-p "^\\+d" result))))

(ert-deftest agent-shell--format-agent-capabilities-test ()
  "Test `agent-shell--format-agent-capabilities' function."
  ;; Test with multiple capabilities (includes comma)
  (let ((capabilities '((promptCapabilities (image . t) (audio . :false) (embeddedContext . t))
                        (mcpCapabilities (http . t) (sse . t)))))
    (should (equal (substring-no-properties
                    (agent-shell--format-agent-capabilities capabilities))
                   (concat
                    "prompt  image and embedded context\n"
                    "mcp     http and sse"))))

  ;; Test with single capability per category (no comma)
  (let ((capabilities '((promptCapabilities (image . t))
                        (mcpCapabilities (http . t)))))
    (should (equal (substring-no-properties
                    (agent-shell--format-agent-capabilities capabilities))
                   (concat "prompt  image\n"
                           "mcp     http"))))

  ;; Test with top-level boolean capability (loadSession)
  (let ((capabilities '((loadSession . t)
                        (promptCapabilities (image . t) (embeddedContext . t)))))
    (should (equal (substring-no-properties
                    (agent-shell--format-agent-capabilities capabilities))
                   (concat "load session\n"
                           "prompt        image and embedded context"))))

  ;; Test with sessionCapabilities (bare keys without boolean values)
  (let ((capabilities '((promptCapabilities (image . t) (embeddedContext . t))
                        (mcpCapabilities (http . t) (sse . t))
                        (sessionCapabilities (fork) (list) (resume)))))
    (should (equal (substring-no-properties
                    (agent-shell--format-agent-capabilities capabilities))
                   (concat "prompt   image and embedded context\n"
                           "mcp      http and sse\n"
                           "session  fork, list and resume"))))

  ;; Test with all capabilities disabled (should return empty string)
  (let ((capabilities '((promptCapabilities (image . :false) (audio . :false)))))
    (should (equal (agent-shell--format-agent-capabilities capabilities) ""))))

(ert-deftest agent-shell--normalize-config-options-test ()
  "Test `agent-shell--normalize-config-options'."
  (let ((options (agent-shell--normalize-config-options
                  [((id . "mode")
                    (name . "Session Mode")
                    (description . "Controls permissions")
                    (category . "mode")
                    (type . "select")
                    (currentValue . "ask")
                    (options . [((value . "ask")
                                 (name . "Ask")
                                 (description . "Ask first"))
                                ((value . "code")
                                 (name . "Code"))]))
                    ((id . "verbosity")
                     (name . "Verbosity")
                     (type . "select")
                     (currentValue . "normal")
                     (options . [((value . "normal")
                                  (name . "Normal"))]))])))
    (should (equal (map-elt (car options) :id) "mode"))
    (should (equal (map-elt (car options) :category) "mode"))
    (should (equal (map-elt (car options) :current-value) "ask"))
    (should (equal (map-elt (car (map-elt (car options) :options)) :value)
                   "ask"))
    (should-not (agent-shell--config-option-by-category
                 (list (cons :config-options options))
                 "model"))))

(ert-deftest agent-shell--normalize-config-options-grouped-test ()
  "Test `agent-shell--normalize-config-options' flattens option groups."
  (let ((options (agent-shell--normalize-config-options
                  [((id . "model")
                    (name . "Model")
                    (category . "model")
                    (type . "select")
                    (currentValue . "model-1")
                    (options . [((group . "recommended")
                                 (name . "Recommended")
                                 (options . [((value . "model-1")
                                              (name . "Model 1")
                                              (description . "Fast"))
                                             ((value . "model-2")
                                              (name . "Model 2"))]))
                                ((group . "other")
                                 (name . "Other")
                                 (options . [((value . "model-3")
                                              (name . "Model 3"))]))]))])))
    (should (equal (map-elt (car options) :options)
                   '(((:value . "model-1")
                      (:name . "Model 1")
                      (:description . "Fast")
                      (:group . "Recommended"))
                     ((:value . "model-2")
                      (:name . "Model 2")
                      (:description . nil)
                      (:group . "Recommended"))
                     ((:value . "model-3")
                      (:name . "Model 3")
                      (:description . nil)
                      (:group . "Other")))))))

(ert-deftest agent-shell--config-option-value-choices-test ()
  "Test `agent-shell--config-option-value-choices'."
  ;; Ungrouped and uniquely named values keep their bare names.
  (should (equal (mapcar #'car (agent-shell--config-option-value-choices
                                '((:options . (((:value . "ask") (:name . "Ask"))
                                               ((:value . "code") (:name . "Code")))))))
                 '("Ask" "Code")))
  (should (equal (mapcar #'car (agent-shell--config-option-value-choices
                                '((:options . (((:value . "model-1")
                                                (:name . "Model 1")
                                                (:group . "Recommended")))))))
                 '("Model 1")))
  ;; Same-named values in different groups are qualified by group.
  (let ((choices (agent-shell--config-option-value-choices
                  '((:options . (((:value . "anthropic/sonnet")
                                  (:name . "Claude Sonnet")
                                  (:group . "Anthropic"))
                                 ((:value . "openrouter/sonnet")
                                  (:name . "Claude Sonnet")
                                  (:group . "OpenRouter"))
                                 ((:value . "opus")
                                  (:name . "Opus")
                                  (:group . "Anthropic"))))))))
    (should (equal (mapcar #'car choices)
                   '("Claude Sonnet (Anthropic)"
                     "Claude Sonnet (OpenRouter)"
                     "Opus")))
    (should (equal (map-elt (map-elt choices "Claude Sonnet (OpenRouter)") :value)
                   "openrouter/sonnet"))))

(ert-deftest agent-shell-set-session-config-option-grouped-duplicates-test ()
  "Test `agent-shell-set-session-config-option' selects same-named grouped values."
  (let* ((options (agent-shell--normalize-config-options
                   [((id . "model")
                     (name . "Model")
                     (type . "select")
                     (currentValue . "anthropic/sonnet")
                     (options . [((group . "anthropic")
                                  (name . "Anthropic")
                                  (options . [((value . "anthropic/sonnet")
                                               (name . "Claude Sonnet"))]))
                                 ((group . "openrouter")
                                  (name . "OpenRouter")
                                  (options . [((value . "openrouter/sonnet")
                                               (name . "Claude Sonnet"))]))]))]))
         (state (list (cons :session (list (cons :id "session-1")
                                           (cons :config-options options)))))
         (value-default nil)
         (sent-value nil))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () state))
                ((symbol-function 'completing-read)
                 (lambda (prompt _collection &optional _pred _require _initial _hist default &rest _)
                   (if (string-prefix-p "Set session option" prompt)
                       "Model"
                     (setq value-default default)
                     "Claude Sonnet (OpenRouter)")))
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args)
                   (setq sent-value (plist-get args :value)))))
        (agent-shell-set-session-config-option)))
    (should (equal value-default "Claude Sonnet (Anthropic)"))
    (should (equal sent-value "openrouter/sonnet"))))

(ert-deftest agent-shell--format-available-config-options-test ()
  "Test `agent-shell--format-available-config-options' enumerates values."
  (let ((rendered (agent-shell--format-available-config-options
                   (agent-shell--normalize-config-options
                    [((id . "thought_level")
                      (name . "Effort")
                      (description . "Reasoning effort")
                      (category . "thought_level")
                      (type . "select")
                      (currentValue . "high")
                      (options . [((value . "high") (name . "High"))
                                  ((value . "low") (name . "Low"))]))]))))
    ;; The option id (the alist key) is shown, with the description inline.
    (should (string-match-p "id: thought_level): Reasoning effort" rendered))
    ;; The current value shows both its name and id.
    (should (string-match-p "current: High (id: high)" rendered))
    ;; Every selectable value shows its name and the id the alist stores,
    ;; one per line.
    (should (string-match-p "values: High (id: high)" rendered))
    (should (string-match-p "\n *Low (id: low)" rendered))))

(ert-deftest agent-shell--config-option-value-label-test ()
  "Test `agent-shell--config-option-value-label'."
  ;; Annotates the name with its id.
  (should (equal (agent-shell--config-option-value-label "High" "high")
                 "High (id: high)"))
  ;; Falls back to the bare id when the name adds no information.
  (should (equal (agent-shell--config-option-value-label "high" "high")
                 "high"))
  (should (equal (agent-shell--config-option-value-label nil "high")
                 "high")))

(ert-deftest agent-shell--config-option-by-category-prefers-id-match-test ()
  "Test `agent-shell--config-option-by-category' tie-breaks on `:id'.

Cline tags both its `provider' and `model' options with category
\"model\".  Matching on category alone would resolve \"model\" to the
first match (provider); the lookup must prefer the option whose `:id'
equals the category."
  (let* ((options (agent-shell--normalize-config-options
                   [((id . "provider")
                     (name . "Provider")
                     (category . "model")
                     (type . "select")
                     (currentValue . "openai-codex")
                     (options . [((value . "cline") (name . "Cline"))
                                 ((value . "openai-codex")
                                  (name . "OpenAI ChatGPT Subscription"))]))
                    ((id . "model")
                     (name . "Model")
                     (category . "model")
                     (type . "select")
                     (currentValue . "gpt-5.5")
                     (options . [((value . "gpt-5.5") (name . "GPT-5.5"))]))]))
         (state (list (cons :config-options options))))
    ;; "model" category must resolve to the model option, not provider.
    (should (equal (map-elt (agent-shell--config-option-by-category state "model") :id)
                   "model"))
    ;; And available models must list models, not providers.
    (should (equal (mapcar (lambda (m) (map-elt m :model-id))
                           (agent-shell--get-available-models state))
                   '("gpt-5.5")))))

(ert-deftest agent-shell--config-option-by-category-falls-back-to-first-match-test ()
  "Test `agent-shell--config-option-by-category' falls back when no `:id' match.

When a single option carries a category but its `:id' differs from
the category, the option is still returned."
  (let* ((options (agent-shell--normalize-config-options
                   [((id . "model_id")
                     (name . "Model")
                     (category . "model")
                     (type . "select")
                     (currentValue . "sonnet")
                     (options . [((value . "sonnet") (name . "Sonnet"))]))]))
         (state (list (cons :config-options options))))
    (should (equal (map-elt (agent-shell--config-option-by-category state "model") :id)
                   "model_id"))))

(defun agent-shell-tests--more-config-options-state ()
  "Return a state advertising model, provider, effort, speed and mode options."
  (list (cons :config-options
              (agent-shell--normalize-config-options
               [((id . "provider") (name . "Provider") (category . "model")
                 (type . "select") (currentValue . "cline")
                 (options . [((value . "cline") (name . "Cline"))]))
                ((id . "model") (name . "Model") (category . "model")
                 (type . "select") (currentValue . "gpt-5.5")
                 (options . [((value . "gpt-5.5") (name . "GPT-5.5"))]))
                ((id . "reasoning_effort") (name . "Effort") (category . "thought_level")
                 (type . "select") (currentValue . "low")
                 (options . [((value . "low") (name . "Low"))]))
                ((id . "fast-mode") (name . "Speed") (category . "model_config")
                 (type . "select") (currentValue . "ultrafast")
                 (options . [((value . "off") (name . "Standard"))
                             ((value . "ultrafast") (name . "Ultrafast"))]))
                ((id . "approval") (name . "Approval") (category . "mode")
                 (type . "select") (currentValue . "auto")
                 (options . [((value . "auto") (name . "Auto"))]))
                ((id . "verbose") (name . "Verbose") (type . "boolean")
                 (currentValue . t))]))))

(ert-deftest agent-shell--more-config-options-test ()
  "Test `agent-shell--more-config-options' skips options with a header segment.

Model, thought level and mode already have their own segment.  The
provider shares the model category but has none, so it is kept.
Non-select options are never offered."
  (should (equal (mapcar (lambda (option)
                           (map-elt option :id))
                         (agent-shell--more-config-options
                          (agent-shell-tests--more-config-options-state)))
                 '("provider" "fast-mode"))))

(ert-deftest agent-shell--mode-line-more-menu-test ()
  "Test the more options menu labels options with their current value and sets them."
  (let ((state (agent-shell-tests--more-config-options-state))
        (request nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () state))
                ((symbol-function 'agent-shell--shell-buffer) #'current-buffer)
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args) (setq request args))))
        (let* ((menu (agent-shell--mode-line-more-menu))
               (speed (lookup-key menu [config-fast-mode])))
          (should (equal (keymap-prompt menu) "More"))
          (should (equal (nth 2 (assq 'config-fast-mode (cdr menu)))
                         "Speed (Ultrafast)"))
          (should (equal (mapcar #'car (seq-filter #'consp (cdr speed)))
                         '(value-off value-ultrafast)))
          (funcall (nth 3 (assq 'value-off (cdr speed))))
          (should (equal request '(:config-id "fast-mode" :value "off"))))))))

(ert-deftest agent-shell--mode-line-combined-menu-includes-more-test ()
  "Test the graphical header menu appends the more options after mode."
  (let ((state (agent-shell-tests--more-config-options-state)))
    (with-temp-buffer
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () state))
                ((symbol-function 'agent-shell--shell-buffer) #'current-buffer))
        (should (equal (mapcar #'car (seq-filter #'consp (cdr (agent-shell--mode-line-combined-menu))))
                       '(model thought-level mode config-provider config-fast-mode)))))))

(ert-deftest agent-shell--render-header-model-more-segment-test ()
  "Test the text header counts more options after mode, only when there are any."
  (let ((agent-shell-header-style 'text)
        (header-model '((:buffer-name . "Codex")
                        (:mode-name . "Auto")
                        (:project-name . "project"))))
    (cl-letf (((symbol-function 'agent-shell--mode-line-mode-menu) #'make-sparse-keymap)
              ((symbol-function 'agent-shell--mode-line-more-menu) #'make-sparse-keymap))
      (should-not (string-match-p "(\\+"
                                  (agent-shell--render-header-model-uncached header-model)))
      (should (string-match-p "Auto (\\+2) ➤ project"
                              (agent-shell--render-header-model-uncached
                               (cons '(:more-config-option-count . 2)
                                     header-model)))))))

(ert-deftest agent-shell--shell-response-start-ignores-quoted-marker-test ()
  "The response starts at shell-maker's own delimiter, not at a quoted one.
An agent asked about `<shell-maker-end-of-prompt>' writes those
characters back without the `shell-maker--marker' property, and reading
them as the delimiter would report the response starting mid-sentence."
  (with-temp-buffer
    (insert "Claude> ask\nplain <shell-maker-end-of-prompt> text\n")
    (cl-letf (((symbol-function 'shell-maker--prompt-begin-position)
               (lambda () (point-min))))
      (should-not (agent-shell--shell-response-start))))
  (with-temp-buffer
    (insert "Claude> ask\n"
            (propertize "<shell-maker-end-of-prompt>" 'shell-maker--marker t)
            "\nthe reply\n")
    (cl-letf (((symbol-function 'shell-maker--prompt-begin-position)
               (lambda () (point-min))))
      (should (equal "\nthe reply\n"
                     (buffer-substring-no-properties
                      (agent-shell--shell-response-start) (point-max)))))))

(defun agent-shell-tests--opencode-config-options-state ()
  "Return state advertising the config options OpenCode reports over ACP.

Its thought level option is `effort', categorized \"thought_level\", and
its \"fast\" option carries no category at all."
  (list (cons :config-options
              (agent-shell--normalize-config-options
               [((id . "model")
                 (name . "Model")
                 (category . "model")
                 (type . "select")
                 (currentValue . "anthropic/claude-opus-4-5")
                 (options . [((value . "anthropic/claude-opus-4-5")
                              (name . "Claude Opus 4.5"))]))
                ((id . "effort")
                 (name . "Effort")
                 (category . "thought_level")
                 (type . "select")
                 (currentValue . "low")
                 (options . [((value . "low") (name . "Low"))
                             ((value . "high") (name . "High"))
                             ((value . "max") (name . "Max"))]))
                ((id . "fast")
                 (name . "Fast mode")
                 (type . "select")
                 (currentValue . "off")
                 (options . [((value . "on") (name . "On"))
                             ((value . "off") (name . "Off"))]))]))))

(ert-deftest agent-shell--resolve-config-option-by-id-test ()
  "Test `agent-shell--resolve-config-option' matches advertised ids.

Ids are what a shell lists under \"Available config options\", and are
the only way to reach an option carrying no ACP category."
  (let ((state (agent-shell-tests--opencode-config-options-state)))
    (should (equal (map-elt (agent-shell--resolve-config-option state "effort") :id)
                   "effort"))
    (should (equal (map-elt (agent-shell--resolve-config-option state "fast") :id)
                   "fast"))
    (should-not (agent-shell--resolve-config-option state "nonexistent"))))

(ert-deftest agent-shell--resolve-config-option-by-category-test ()
  "Test `agent-shell--resolve-config-option' falls back to ACP categories.

OpenCode names its thought level option `effort', so the spec's
\"thought_level\" category has to resolve to it."
  (let ((state (agent-shell-tests--opencode-config-options-state)))
    (should (equal (map-elt (agent-shell--resolve-config-option state "thought_level") :id)
                   "effort"))
    (should (equal (map-elt (agent-shell--resolve-config-option state "model") :id)
                   "model"))))

(ert-deftest agent-shell--default-config-option-values-test ()
  "Test `agent-shell--default-config-option-values'."
  (let ((state (agent-shell-tests--opencode-config-options-state)))
    (should (equal (agent-shell--default-config-option-values state "effort")
                   '("low" "high" "max")))
    (should (equal (agent-shell--default-config-option-values state "thought_level")
                   '("low" "high" "max")))
    (should (equal (agent-shell--default-config-option-values state "model")
                   '("anthropic/claude-opus-4-5")))
    (should-not (agent-shell--default-config-option-values state "reasoning"))))

(ert-deftest agent-shell--default-config-option-settable-test ()
  "Test `agent-shell--default-config-option-settable-p'."
  (let ((state (agent-shell-tests--opencode-config-options-state)))
    (should (agent-shell--default-config-option-settable-p state "effort" "high"))
    (should-not (agent-shell--default-config-option-settable-p state "effort" "turbo"))
    (should-not (agent-shell--default-config-option-settable-p state "reasoning" "high")))
  ;; "model" and "mode" stay settable with no config options advertised,
  ;; since the legacy requests still reach the agent.
  (let ((state (list (cons :session (list (cons :id "session-1"))))))
    (should (agent-shell--default-config-option-settable-p state "model" "gpt-5.5"))
    (should (agent-shell--default-config-option-settable-p state "mode" "plan"))
    (should-not (agent-shell--default-config-option-settable-p state "effort" "high"))))

(ert-deftest agent-shell--default-config-option-skip-reason-test ()
  "Test `agent-shell--default-config-option-skip-reason'."
  (let ((state (agent-shell-tests--opencode-config-options-state)))
    (should (equal (agent-shell--default-config-option-skip-reason state "effort")
                   "agent offers low, high, max"))
    (should (equal (agent-shell--default-config-option-skip-reason state "reasoning")
                   "agent advertises no reasoning option"))))

(ert-deftest agent-shell--set-default-config-option-legacy-model-test ()
  "Test a \"model\" entry falls back to the legacy ACP model request.

An agent advertising no config options still answers
`session/set_model', so `agent-shell--set-default-config-options' has
to reach it the same way `:default-model-id' does."
  (let ((sent-request nil)
        (finished nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (list (cons :buffer (current-buffer))
                        (cons :client 'test-client)
                        (cons :session (list (cons :id "session-1")
                                             (cons :model-id "gpt-5")
                                             (cons :models '(((:model-id . "gpt-5"))
                                                             ((:model-id . "gpt-5.5"))))))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 #'ignore)
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq sent-request (plist-get args :request))
                   (funcall (plist-get args :on-success) nil))))
        (agent-shell--set-default-config-options
         :config-options '(("model" . "gpt-5.5"))
         :on-options-set (lambda () (setq finished t)))))
    (should (equal (map-elt sent-request :method) "session/set_model"))
    (should (equal (map-nested-elt sent-request '(:params modelId)) "gpt-5.5"))
    (should finished)))

(ert-deftest agent-shell--set-default-config-option-sibling-category-test ()
  "Test an entry naming a sibling of \"model\" is not routed as the model.

Cline tags both its `provider' and `model' options with category
\"model\", so routing on the resolved option's category would send a
`provider' entry to the model setter, which resolves category
\"model\" back to the model option."
  (let ((sent nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (list (cons :buffer (current-buffer))
                        (cons :session (list (cons :id "session-1")))
                        (cons :config-options
                              (agent-shell--normalize-config-options
                               [((id . "provider")
                                 (name . "Provider")
                                 (category . "model")
                                 (type . "select")
                                 (currentValue . "openai-codex")
                                 (options . [((value . "cline") (name . "Cline"))
                                             ((value . "openai-codex") (name . "Codex"))]))
                                ((id . "model")
                                 (name . "Model")
                                 (category . "model")
                                 (type . "select")
                                 (currentValue . "gpt-5.5")
                                 (options . [((value . "gpt-5.5") (name . "GPT-5.5"))]))]))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args)
                   (push (cons (plist-get args :config-id)
                               (plist-get args :value))
                         sent)
                   (funcall (plist-get args :on-success)))))
        (agent-shell--set-default-config-options
         :config-options '(("provider" . "cline")
                           ("model" . "gpt-5.5"))
         :on-options-set #'ignore)))
    (should (equal (reverse sent)
                   '(("provider" . "cline")
                     ("model" . "gpt-5.5"))))))

(ert-deftest agent-shell--set-default-config-options-test ()
  "Test `agent-shell--set-default-config-options' applies options in order.

Entries resolve by id or category, are sent one at a time in the order
listed, and anything the agent does not offer is skipped without
stalling the rest of initialization."
  (let ((sent nil)
        (finished nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (append (list (cons :buffer (current-buffer))
                                (cons :session (list (cons :id "session-1"))))
                          (agent-shell-tests--opencode-config-options-state)))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args)
                   (push (cons (plist-get args :config-id)
                               (plist-get args :value))
                         sent)
                   (funcall (plist-get args :on-success)))))
        (agent-shell--set-default-config-options
         :config-options '(("model" . "anthropic/claude-opus-4-5")
                           ("thought_level" . "high")
                           ("fast" . "on")
                           ("reasoning" . "high")
                           ("effort" . "turbo"))
         :on-options-set (lambda () (setq finished t)))))
    ;; "thought_level" resolves to the "effort" id OpenCode advertises,
    ;; while the unadvertised "reasoning" option and the "turbo" value
    ;; "effort" does not offer are both skipped.
    (should (equal (reverse sent)
                   '(("model" . "anthropic/claude-opus-4-5")
                     ("effort" . "high")
                     ("fast" . "on"))))
    (should finished)))

(ert-deftest agent-shell--set-default-config-options-tolerates-malformed-entry-test ()
  "Test an entry that is not an (OPTION . VALUE) pair is skipped, not fatal.

Writing \='(\"effort\") for \='((\"effort\" . \"high\")) is an easy typo.
Destructuring it blindly throws before the list finishes, and since the
throw lands before initialization completes, every later prompt retries
it and never gets sent."
  (let ((sent nil)
        (reported "")
        (warnings nil)
        (finished nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (append (list (cons :buffer (current-buffer))
                                (cons :session (list (cons :id "session-1"))))
                          (agent-shell-tests--opencode-config-options-state)))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest args)
                   (if (string-match-p "unapplied" (format "%s" (plist-get args :block-id)))
                       (push (plist-get args :body) warnings)
                     (setq reported (concat reported (or (plist-get args :body) ""))))))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args)
                   (push (plist-get args :config-id) sent)
                   (funcall (plist-get args :on-success)))))
        (agent-shell--set-default-config-options
         :config-options '("effort" ("fast" . "on"))
         :on-options-set (lambda () (setq finished t)))))
    ;; The bare string names an option carrying no value, so it is
    ;; skipped, and the well-formed entry after it still applies.
    (should (equal (reverse sent) '("fast")))
    (should (equal reported
                   "effort: requesting nil... skipped
fast: requesting on... done"))
    (should (string-match-p "Warning: Skipped effort: agent offers low, high, max"
                            (car warnings)))
    (should finished)))

(ert-deftest agent-shell--set-default-model-reports-refusal-test ()
  "Test a refused default model reports and still finishes the step.

Setting a default model is optional.  Stopping on a refusal would wedge
the shell, since every later prompt re-enters initialization, retries
the same request, and never gets sent."
  (let ((reported "")
        (warnings nil)
        (changed nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (list (cons :buffer (current-buffer))
                        (cons :session (list (cons :id "session-1")))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest args)
                   (if (string-match-p "unapplied" (format "%s" (plist-get args :block-id)))
                       (push (plist-get args :body) warnings)
                     (setq reported (concat reported (or (plist-get args :body) ""))))))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--config-option-set-model-id)
                 (lambda (&rest args)
                   (funcall (plist-get args :on-failure)
                            '((code . -32602) (message . "unknown model"))
                            "raw message"))))
        (agent-shell--set-default-model
         :model-id "gpt-5.5"
         :on-model-changed (lambda () (setq changed t)))))
    (should (equal reported "Requesting gpt-5.5..."))
    (should (equal (length warnings) 1))
    (should (string-match-p "Warning: Could not set model to gpt-5.5: unknown model"
                            (car warnings)))
    (should changed)))

(ert-deftest agent-shell--set-default-session-mode-reports-refusal-test ()
  "Test a refused default session mode reports and still finishes the step.

Setting a default mode is optional, so a refusal must not stop
initialization short of sending the prompt."
  (let ((reported "")
        (warnings nil)
        (changed nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (list (cons :buffer (current-buffer))
                        (cons :session (list (cons :id "session-1")))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest args)
                   (if (string-match-p "unapplied" (format "%s" (plist-get args :block-id)))
                       (push (plist-get args :body) warnings)
                     (setq reported (concat reported (or (plist-get args :body) ""))))))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--config-option-set-mode-id)
                 (lambda (&rest args)
                   (funcall (plist-get args :on-failure)
                            '((code . -32603))
                            "raw message"))))
        (agent-shell--set-default-session-mode
         :mode-id "plan"
         :on-mode-changed (lambda () (setq changed t)))))
    ;; An agent that gives no reason still gets one reported for it.
    (should (equal reported "Requesting plan..."))
    (should (string-match-p "Warning: Could not set session mode to plan: agent gave no reason"
                            (car warnings)))
    (should changed)))

(ert-deftest agent-shell--set-default-config-options-reports-rejection-test ()
  "Test a refused config option is reported and does not stall the list.

An agent may reject a value it advertised, and validating against the
advertised values cannot catch that.  Reporting the refusal and moving
on keeps the shell reaching its prompt, where aborting would leave
initialization hanging with no prompt at all."
  (let ((sent nil)
        (reported "")
        (warnings nil)
        (finished nil))
    (with-temp-buffer
      (setq-local agent-shell--state
                  (append (list (cons :buffer (current-buffer))
                                (cons :session (list (cons :id "session-1"))))
                          (agent-shell-tests--opencode-config-options-state)))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest args)
                   (if (string-match-p "unapplied" (format "%s" (plist-get args :block-id)))
                       (push (plist-get args :body) warnings)
                     (setq reported (concat reported (or (plist-get args :body) ""))))))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--set-session-config-option)
                 (lambda (&rest args)
                   (push (plist-get args :config-id) sent)
                   (if (equal (plist-get args :config-id) "effort")
                       (funcall (plist-get args :on-failure)
                                '((code . -32602)
                                  (message . "unsupported effort"))
                                "raw message")
                     (funcall (plist-get args :on-success))))))
        (agent-shell--set-default-config-options
         :config-options '(("effort" . "high")
                           ("fast" . "on"))
         :on-options-set (lambda () (setq finished t)))))
    ;; The refused entry reports the agent's reason, and "fast" still runs.
    (should (equal (reverse sent) '("effort" "fast")))
    (should (equal reported
                   "effort: requesting high... failed
fast: requesting on... done"))
    (should (equal (length warnings) 1))
    (should (string-match-p "Warning: Could not set effort to high: unsupported effort"
                            (car warnings)))
    (should finished)))

(ert-deftest agent-shell--session-from-response-config-options-test ()
  "Test `agent-shell--session-from-response' stores config options."
  (let ((session (agent-shell--session-from-response
                  :acp-session-id "session-1"
                  :acp-response
                  '((configOptions . [((id . "model")
                                       (name . "Model")
                                       (category . "model")
                                       (type . "select")
                                       (currentValue . "gpt-5")
                                       (options . [((value . "gpt-5")
                                                    (name . "GPT-5"))]))])))))
    (should (equal (map-elt session :id) "session-1"))
    (should (equal (map-elt (car (map-elt session :config-options)) :id)
                   "model"))))

(ert-deftest agent-shell--config-option-update-test ()
  "Test config_option_update refreshes config option state."
  (let ((state (list (cons :session (list (cons :id "session-1")
                                          (cons :config-options nil)))
                     (cons :config-options nil)
                     (cons :last-activity-time nil)))
        (config-options [((id . "mode")
                          (name . "Mode")
                          (category . "mode")
                          (type . "select")
                          (currentValue . "code")
                          (options . [((value . "code")
                                       (name . "Code"))]))]))
    (cl-letf (((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore)
              ;; `--emit-event' calls `(agent-shell--state)' which errors
              ;; outside of an `agent-shell-mode' buffer; the test exercises
              ;; the data layer, not subscription dispatch.
              ((symbol-function 'agent-shell--emit-event)
               #'ignore))
      (agent-shell--on-notification
       :state state
       :acp-notification `((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "config_option_update")
                             (configOptions . ,config-options))))))
    (should (equal (map-elt (car (map-elt state :config-options)) :current-value)
                   "code"))))

(ert-deftest agent-shell--usage-update-emits-event-test ()
  "Test usage_update emits `usage-update' with :usage and raw :meta."
  (let ((state (list (cons :usage (list (cons :context-used 0)
                                        (cons :context-size 0)))
                     (cons :last-activity-time nil)))
        (emitted nil))
    (cl-letf (((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore)
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args)
                 (push args emitted))))
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "usage_update")
                             (used . 1000)
                             (size . 200000)
                             (_meta (_claude/rateLimit (status . "allowed"))))))))
    (should (equal (plist-get (car emitted) :event) 'usage-update))
    (should (equal (map-nested-elt (plist-get (car emitted) :data) '(:usage :context-used))
                   1000))
    (should (equal (map-elt (plist-get (car emitted) :data) :meta)
                   '((_claude/rateLimit (status . "allowed")))))))

(defun agent-shell-tests--local-time (day hour)
  "Return December DAY 2026 at HOUR, local time."
  (encode-time (list 0 0 hour day 12 2026 nil -1 nil)))

(defun agent-shell-tests--quota-params ()
  "Return the params of a `quota/status_update' notification.

Resets are local times relative to Monday Dec 14 2026."
  (let ((iso (lambda (day hour)
               (format-time-string "%FT%T.000Z"
                                   (agent-shell-tests--local-time day hour)
                                   t))))
    `((pools . [((poolId . "plan")
                 (label . "Plan usage")
                 (state . "available")
                 (meters . [((meterId . "five_hour")
                             (label . "5-hour limit")
                             (usedPercent . 54.6)
                             (window . "PT5H")
                             (resetsAt . ,(funcall iso 14 15))
                             (status . "ok"))
                            ((meterId . "seven_day")
                             (label . "Weekly limit")
                             (usedPercent . 82.1)
                             (window . "P7D")
                             (resetsAt . ,(funcall iso 16 20))
                             (status . "warning"))]))
                ((poolId . "seven_day_fable")
                 (label . "Fable weekly")
                 (state . "available")
                 (meters . [((meterId . "seven_day")
                             (label . "Weekly limit")
                             (usedPercent . 0)
                             (window . "P7D")
                             (resetsAt . ,(funcall iso 16 20)))]))
                ((poolId . "extra_usage")
                 (label . "Extra usage")
                 (meters . [((meterId . "monthly_cap")
                             (label . "Monthly spend limit")
                             (usedPercent . 59.4)
                             (status . "ok")
                             (used . 118.73)
                             (limit . 200)
                             (unit . "USD")
                             (resetsAt . ,(funcall iso 31 16)))]))]))))

(ert-deftest agent-shell--make-quota-test ()
  "Test `agent-shell--make-quota' names meters and keeps described pools."
  (let ((quota (agent-shell--make-quota
                '((pools . [((poolId . "plan")
                             (label . "Plan usage")
                             (meters . [((meterId . "five_hour")
                                         (label . "5-hour limit")
                                         (window . "PT5H")
                                         (status . "ok"))]))
                            ((poolId . "extra_usage")
                             (label . "Extra usage")
                             (description . "Disabled by your organization")
                             (state . "unavailable")
                             (meters . []))
                            ((poolId . "empty")
                             (label . "Empty")
                             (meters . []))])))))
    (should (equal (seq-map (lambda (meter) (map-elt meter :name)) quota)
                   '("5-hour limit" "Extra usage")))
    (should-not (map-elt (seq-first quota) :used-percent))
    (should (equal (map-elt (seq-first quota) :status) "ok"))
    (should (equal (map-elt (seq-elt quota 1) :description)
                   "Disabled by your organization")))
  (should (equal (seq-map (lambda (meter) (map-elt meter :name))
                          (agent-shell--make-quota (agent-shell-tests--quota-params)))
                 '("5-hour limit" "Weekly limit" "Fable weekly" "Extra usage")))
  (should (equal (map-elt (seq-first (agent-shell--make-quota (agent-shell-tests--quota-params)))
                          :resets-at)
                 (agent-shell-tests--local-time 14 15))))

(ert-deftest agent-shell--usage-bar-test ()
  "Test `agent-shell--usage-bar' only fills the last cell at 100."
  (should (equal (agent-shell--usage-bar 0) "░░░░░░░░"))
  (should (equal (agent-shell--usage-bar 50) "████░░░░"))
  (should (equal (agent-shell--usage-bar 82) "███████░"))
  (should (equal (agent-shell--usage-bar 99) "███████░"))
  (should (equal (agent-shell--usage-bar 100) "████████"))
  (should (equal (agent-shell--usage-bar 120) "████████")))

(ert-deftest agent-shell--quota-headline-test ()
  "Test `agent-shell--quota-headline' picks the most used limit."
  (let ((headline (agent-shell--quota-headline
                   (agent-shell--make-quota (agent-shell-tests--quota-params)))))
    (should (equal (substring-no-properties headline)
                   "Weekly limit: 82% ███████░"))
    (should (eq (get-text-property 0 'face headline) 'agent-shell-section-heading))
    (should (eq (get-text-property (string-search "82%" headline) 'face headline)
                'agent-shell-warning)))
  ;; Spend meters never make the headline.
  (should (equal (substring-no-properties
                  (agent-shell--quota-headline
                   (list (list (cons :name "5-hour limit") (cons :used-percent 10))
                         (list (cons :name "Extra usage") (cons :used-percent 90)
                               (cons :used 180) (cons :limit 200)))))
                 "5-hour limit: 10% █░░░░░░░"))
  (should-not (agent-shell--quota-headline
               (agent-shell--make-quota
                '((pools . [((poolId . "plan")
                             (meters . [((meterId . "five_hour")
                                         (label . "5-hour limit"))]))])))))
  (should-not (agent-shell--quota-headline nil)))

(ert-deftest agent-shell--format-quota-reset-test ()
  "Test `agent-shell--format-quota-reset' adds the day or date when needed."
  (let ((now (agent-shell-tests--local-time 14 10)))
    (should (equal (agent-shell--format-quota-reset
                    (agent-shell-tests--local-time 14 15) now)
                   "15:00"))
    (should (equal (agent-shell--format-quota-reset
                    (agent-shell-tests--local-time 16 20) now)
                   "Wed 20:00"))
    (should (equal (agent-shell--format-quota-reset
                    (agent-shell-tests--local-time 31 16) now)
                   "Dec 31 16:00"))))

(ert-deftest agent-shell--format-usage-table-test ()
  "Test `agent-shell--format-usage-table' lays out percentages, then money."
  (let ((table (agent-shell--format-usage-table
                (agent-shell--usage-groups
                 (list (cons :quota (agent-shell--make-quota
                                     (agent-shell-tests--quota-params))))
                 (agent-shell-tests--local-time 14 10)))))
    (should (equal (substring-no-properties table)
                   "5-hour limit    55% ████░░░░          15:00
Weekly limit  ⚠ 82% ███████░      Wed 20:00
Fable weekly     0% ░░░░░░░░      Wed 20:00

Extra usage     59% █████░░░   Dec 31 16:00   $118.73 of $200"))
    ;; Amounts stand out over secondary names, bars and reset times,
    ;; unless a status flags the whole cell.
    (dolist (text '("55%" "$118.73"))
      (should (eq (get-text-property (string-search text table) 'face table)
                  'default)))
    (dolist (text '("5-hour limit" "████░░░░" "15:00"))
      (should (eq (get-text-property (string-search text table) 'face table)
                  'agent-shell-secondary)))
    (should (eq (get-text-property (string-search "⚠" table) 'face table)
                'agent-shell-warning))
    (should (eq (get-text-property (string-search "███████░" table) 'face table)
                'agent-shell-warning))
    (should (equal (get-text-property (string-search "⚠" table) 'help-echo table)
                   "warning")))
  ;; Context leads the percentages, and cost leads the money.
  (should (equal (agent-shell--format-usage-table
                  (agent-shell--usage-groups
                   (list (cons :context-used 274000)
                         (cons :context-size 1000000)
                         (cons :cost-amount 8.9)
                         (cons :cost-currency "USD")
                         (cons :quota (list (list (cons :name "Weekly limit")
                                                  (cons :used-percent 16)))))))
                 "Context       27.4% ██░░░░░░
Weekly limit    16% █░░░░░░░

Cost          $8.90"))
  (should (equal (agent-shell--format-usage-table nil) "")))

(ert-deftest agent-shell--format-quota-countdown-test ()
  "Test `agent-shell--format-quota-countdown' reads in minutes at most two units."
  (let ((now (agent-shell-tests--local-time 14 12)))
    (dolist (case '((0 . "now")
                    (59 . "now")
                    (-59 . "now")
                    (60 . "in 1m")
                    (2700 . "in 45m")
                    (3600 . "in 1h")
                    (8100 . "in 2h 15m")
                    (86400 . "in 1d")
                    (273600 . "in 3d 4h")
                    (-90 . "1m ago")
                    (-10800 . "3h ago")
                    (-187200 . "2d ago")))
      (should (equal (agent-shell--format-quota-countdown (time-add now (car case)) now)
                     (cdr case))))))

(ert-deftest agent-shell--usage-countdown-refresh-test ()
  "Test only the latest usage fragment's reset times count down."
  (let* ((now (agent-shell-tests--local-time 14 12))
         (usage-table (lambda (request-count)
                        (agent-shell-ui-update-fragment
                         (agent-shell-ui-make-fragment-model
                          :namespace-id request-count
                          :block-id (format "%s-usage" request-count)
                          :label-left "Usage"
                          :body (agent-shell--format-usage-table
                                 (agent-shell--usage-groups
                                  (list (cons :quota (list (list (cons :name "5-hour limit")
                                                                 (cons :used-percent 2)
                                                                 (cons :resets-at (time-add now 2700))))))
                                  now)))
                         :expanded t
                         :no-undo t)))
         (countdowns (lambda ()
                       (seq-map (lambda (overlay)
                                  (list (buffer-substring-no-properties (overlay-start overlay)
                                                                        (overlay-end overlay))
                                        (overlay-get overlay 'display)
                                        (map-elt (get-text-property (overlay-start overlay)
                                                                    'agent-shell-ui-state)
                                                 :qualified-id)))
                                (seq-filter (lambda (overlay)
                                              (overlay-get overlay 'agent-shell-usage-countdown))
                                            (overlays-in (point-min) (point-max)))))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'current-time) (lambda () now))
                ((symbol-function 'run-with-timer) #'ignore))
        (setq-local agent-shell--state (list (cons :usage-fragment-request-count 1)))
        (funcall usage-table 1)
        (agent-shell--usage-countdown-refresh)
        (should (equal (funcall countdowns)
                       '(("     12:45" "    in 45m" "1-1-usage"))))
        ;; A newer fragment takes over, and the older one keeps its time.
        (funcall usage-table 2)
        (map-put! agent-shell--state :usage-fragment-request-count 2)
        (agent-shell--usage-countdown-refresh)
        (should (equal (funcall countdowns)
                       '(("     12:45" "    in 45m" "2-2-usage"))))
        ;; A latest fragment without reset times leaves older ones alone.
        (map-put! agent-shell--state :usage-fragment-request-count 3)
        (agent-shell--usage-countdown-refresh)
        (should-not (funcall countdowns))))))

(ert-deftest agent-shell--quota-update-test ()
  "Test quota/status_update is stored and only refreshes the last turn's usage."
  (dolist (turn-ended '(nil t))
    (let ((state (list (cons :quota nil)
                       (cons :usage nil)
                       (cons :usage-fragment-request-count (when turn-ended 3))
                       (cons :request-count 3)
                       (cons :last-activity-time nil)))
          (acp-logging-enabled t)
          (agent-shell-show-usage-at-turn-end t)
          (fragments nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args)
                   (push args fragments)))
                ((symbol-function 'shell-maker-busy)
                 #'ignore))
        (agent-shell--on-notification
         :state state
         :acp-notification `((method . "quota/status_update")
                             (params . ,(agent-shell-tests--quota-params)))))
      (should (equal (seq-map (lambda (meter) (map-elt meter :name))
                              (map-elt state :quota))
                     '("5-hour limit" "Weekly limit" "Fable weekly" "Extra usage")))
      (if turn-ended
          (progn
            (should (= (length fragments) 1))
            (should (equal (plist-get (car fragments) :block-id) "3-usage"))
            (should (equal (substring-no-properties (plist-get (car fragments) :label-left))
                           "Weekly limit: 82% ███████░"))
            (should (plist-get (car fragments) :above-last-prompt)))
        (should-not fragments)))))

(ert-deftest agent-shell--usage-update-refreshes-last-turn-test ()
  "Test usage_update refreshes the last turn's usage until the next turn."
  (dolist (request-count '(3 4))
    (let ((state (list (cons :quota nil)
                       (cons :usage (list (cons :context-used 0)
                                          (cons :context-size 0)))
                       (cons :usage-fragment-request-count 3)
                       (cons :request-count request-count)
                       (cons :last-activity-time nil)))
          (agent-shell-show-usage-at-turn-end t)
          (fragments nil))
      (cl-letf (((symbol-function 'agent-shell--update-header-and-mode-line)
                 #'ignore)
                ((symbol-function 'agent-shell--emit-event)
                 #'ignore)
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args)
                   (push args fragments)))
                ((symbol-function 'shell-maker-busy)
                 #'ignore))
        (agent-shell--on-notification
         :state state
         :acp-notification '((method . "session/update")
                             (params
                              (update
                               (sessionUpdate . "usage_update")
                               (used . 6000)
                               (size . 1000000))))))
      (if (= request-count 3)
          (should (equal (substring-no-properties (plist-get (car fragments) :label-left))
                         "Context: 0.6% ░░░░░░░░"))
        (should-not fragments)))))

(ert-deftest agent-shell--update-usage-fragment-test ()
  "Test the usage fragment follows `agent-shell-show-usage-at-turn-end'."
  (dolist (show '(nil t))
    (let ((agent-shell-show-usage-at-turn-end show)
          (agent-shell-usage-expand-by-default t)
          (fragment nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (setq fragment args)))
                ((symbol-function 'shell-maker-busy)
                 #'ignore))
        (agent-shell--update-usage-fragment
         :state (list (cons :quota nil)
                      (cons :usage (list (cons :context-used 6000)
                                         (cons :context-size 1000000)))
                      (cons :usage-fragment-request-count 2))))
      (if show
          (progn
            (should (equal (plist-get fragment :block-id) "2-usage"))
            (should (equal (substring-no-properties (plist-get fragment :label-left))
                           "Context: 0.6% ░░░░░░░░"))
            ;; The table would only repeat the label.
            (should-not (plist-get fragment :body))
            (should (plist-get fragment :expanded)))
        (should-not fragment))))
  ;; A cost the label doesn't show keeps the table, and so does a custom
  ;; format function, whatever the label covers.
  (dolist (case `((,(list (cons :context-used 6000)
                          (cons :context-size 1000000)
                          (cons :cost-amount 8.9)
                          (cons :cost-currency "USD"))
                   agent-shell-usage-multiline-format
                   "Context  0.6% ░░░░░░░░

Cost     $8.90")
                  (,(list (cons :context-used 6000)
                          (cons :context-size 1000000))
                   ,(lambda (_usage) "custom")
                   "custom")))
    (let ((agent-shell-show-usage-at-turn-end t)
          (agent-shell-usage-format-function (nth 1 case))
          (fragment nil))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (setq fragment args)))
                ((symbol-function 'shell-maker-busy)
                 #'ignore))
        (agent-shell--update-usage-fragment
         :state (list (cons :quota nil)
                      (cons :usage (nth 0 case))
                      (cons :usage-fragment-request-count 2))))
      (should (equal (substring-no-properties (plist-get fragment :body))
                     (nth 2 case)))))
  ;; Cost alone has no bar to summarize, so the label falls back to Usage.
  (let ((agent-shell-show-usage-at-turn-end t)
        (fragment nil))
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (setq fragment args)))
              ((symbol-function 'shell-maker-busy)
               #'ignore))
      (agent-shell--update-usage-fragment
       :state (list (cons :quota nil)
                    (cons :usage (list (cons :cost-amount 8.9)
                                       (cons :cost-currency "USD")))
                    (cons :usage-fragment-request-count 2))))
    (should (equal (substring-no-properties (plist-get fragment :label-left))
                   "Usage")))
  ;; Nothing to show, no fragment.
  (let ((agent-shell-show-usage-at-turn-end t)
        (fragment nil))
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (setq fragment args)))
              ((symbol-function 'shell-maker-busy)
               #'ignore))
      (agent-shell--update-usage-fragment
       :state (list (cons :quota nil)
                    (cons :usage (list (cons :total-tokens 1500)))
                    (cons :usage-fragment-request-count 2))))
    (should-not fragment)))

(ert-deftest agent-shell--usage-needs-body-p-test ()
  "Test `agent-shell--usage-needs-body-p' spots what the label leaves out."
  (let ((agent-shell-usage-format-function #'agent-shell-usage-multiline-format))
    (should-not (agent-shell--usage-needs-body-p
                 (list (cons :context-used 6000) (cons :context-size 1000000))))
    ;; Meters without a percentage, spend or description don't show anywhere.
    (should-not (agent-shell--usage-needs-body-p
                 (list (cons :context-size 1000000)
                       (cons :quota (list (list (cons :name "5-hour limit")))))))
    (should-not (agent-shell--usage-needs-body-p
                 (list (cons :quota (list (list (cons :name "Weekly limit")
                                                (cons :used-percent 16)))))))
    (should (agent-shell--usage-needs-body-p
             (list (cons :context-size 1000000) (cons :cost-amount 8.9))))
    (should (agent-shell--usage-needs-body-p
             (list (cons :quota (list (list (cons :name "Weekly limit")
                                            (cons :used-percent 16)
                                            (cons :resets-at (current-time))))))))
    (should (agent-shell--usage-needs-body-p
             (list (cons :quota (list (list (cons :name "5-hour limit")
                                            (cons :used-percent 2))
                                      (list (cons :name "Weekly limit")
                                            (cons :used-percent 16)))))))
    (should (agent-shell--usage-needs-body-p
             (list (cons :quota (list (list (cons :name "Extra usage")
                                            (cons :description "Disabled by your organization"))))))))
  (let ((agent-shell-usage-format-function (lambda (_usage) "custom")))
    (should (agent-shell--usage-needs-body-p
             (list (cons :context-used 6000) (cons :context-size 1000000))))))

(ert-deftest agent-shell--send-command-turn-end-plan-usage-test ()
  "Test a finished turn's usage includes plan usage, and a cancelled one has none."
  (dolist (stop-reason '("end_turn" "cancelled"))
    (let ((captured-on-success nil)
          (fragments nil)
          (agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :client 'test-client)
                                    (cons :session (list (cons :id "test-session") (cons :title nil)))
                                    (cons :last-entry-type nil)
                                    (cons :tool-calls nil)
                                    (cons :usage (list (cons :total-tokens 0)))
                                    (cons :quota (agent-shell--make-quota
                                                  (agent-shell-tests--quota-params)))
                                    (cons :usage-fragment-request-count nil)
                                    (cons :idle-timer nil)))
          (agent-shell-show-busy-indicator nil)
          (agent-shell-show-usage-at-turn-end t))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq captured-on-success (plist-get args :on-success))))
                ((symbol-function 'agent-shell--finish-output)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push args fragments)))
                ((symbol-function 'agent-shell--prompt-queue-process-next)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell--prompt-queue-display)
                 (lambda (&rest _)))
                ((symbol-function 'shell-maker-busy)
                 (lambda () t)))
        (agent-shell--send-command
         :prompt "Hello"
         :shell-buffer (current-buffer))
        (funcall captured-on-success `((stopReason . ,stop-reason)))
        (let ((usage (seq-find (lambda (fragment)
                                 (string-suffix-p "-usage"
                                                  (plist-get fragment :block-id)))
                               fragments)))
          (if (equal stop-reason "end_turn")
              (progn
                (should (string-match-p "Weekly limit" (plist-get usage :body)))
                (should (equal (map-elt agent-shell--state :usage-fragment-request-count)
                               (map-elt agent-shell--state :request-count))))
            (should-not usage)
            (should-not (map-elt agent-shell--state :usage-fragment-request-count))))))))

(ert-deftest agent-shell--make-auth-status-test ()
  "Test `agent-shell--make-auth-status' skips accounts without a label."
  (should (equal (agent-shell--make-auth-status
                  '((state . "authenticated")
                    (accounts . [((label . "Claude Max")
                                  (active . t)
                                  (email . "user@example.com"))
                                 ((active . t))
                                 ((label . "Vertex AI"))])))
                 '((:state . "authenticated")
                   (:accounts . (((:label . "Claude Max")
                                  (:description)
                                  (:active . t)
                                  (:name)
                                  (:email . "user@example.com")
                                  (:organization))
                                 ((:label . "Vertex AI")
                                  (:description)
                                  (:active)
                                  (:name)
                                  (:email)
                                  (:organization)))))))
  (should (equal (agent-shell--make-auth-status '((state . "unauthenticated")))
                 '((:state . "unauthenticated")
                   (:accounts)))))

(ert-deftest agent-shell--format-auth-status-test ()
  "Test `agent-shell--format-auth-status' leaves out name and email."
  (should (equal (substring-no-properties
                  (agent-shell--format-auth-status
                   (agent-shell--make-auth-status
                    '((state . "authenticated")
                      (accounts . [((label . "Claude Max")
                                    (active . t)
                                    (name . "Jo")
                                    (email . "user@example.com")
                                    (organization . "Example Inc."))
                                   ((label . "Anthropic API key")
                                    (description . "API key helper"))
                                   ((label . "Vertex AI"))])))))
                 "Claude Max (active)
Example Inc.

Anthropic API key
API key helper

Vertex AI"))
  (should (equal (substring-no-properties
                  (agent-shell--format-auth-status
                   (agent-shell--make-auth-status '((state . "unauthenticated")))))
                 "unauthenticated"))
  (should (equal (substring-no-properties
                  (agent-shell--format-auth-status
                   (agent-shell--make-auth-status nil)))
                 "unknown")))

(ert-deftest agent-shell--auth-status-update-test ()
  "Test auth/status_update is stored, rendered and emitted."
  (let ((state (agent-shell--make-state))
        (fragments nil)
        (emitted nil)
        (acp-logging-enabled t))
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args)
                 (push args fragments)))
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args)
                 (push args emitted))))
      (agent-shell--on-notification
       :state state
       :acp-notification '((jsonrpc . "2.0")
                           (method . "auth/status_update")
                           (params
                            (state . "authenticated")
                            (accounts . [((label . "Azure AI Foundry")
                                          (active . t)
                                          (_meta (claudeCode (kind . "external"))))])))))
    (should (equal (map-nested-elt state '(:auth-status :state)) "authenticated"))
    (should (equal (map-elt (car (map-nested-elt state '(:auth-status :accounts))) :label)
                   "Azure AI Foundry"))
    (should (equal (length fragments) 1))
    (should (equal (plist-get (car fragments) :namespace-id) "bootstrapping"))
    (should (equal (plist-get (car fragments) :block-id) "auth_status_update"))
    (should (equal (substring-no-properties (plist-get (car fragments) :body))
                   "Azure AI Foundry (active)"))
    (should (equal (plist-get (car emitted) :event) 'auth-status-update))
    (should (equal (map-elt (plist-get (car emitted) :data) :auth-status)
                   (map-elt state :auth-status)))))

(ert-deftest agent-shell--config-option-update-emits-meta-test ()
  "Test config_option_update passes the notification's `_meta' as :meta."
  (let ((state (list (cons :session (list (cons :id "session-1")
                                          (cons :config-options nil)))
                     (cons :config-options nil)
                     (cons :last-activity-time nil)))
        (emitted nil))
    (cl-letf (((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore)
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args)
                 (push args emitted))))
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "config_option_update")
                             (configOptions . [])
                             (_meta (foo . "bar")))))))
    (should (equal (plist-get (car emitted) :event) 'config-option-update))
    (should (equal (map-elt (plist-get (car emitted) :data) :meta)
                   '((foo . "bar"))))))

(ert-deftest agent-shell--config-option-set-model-id-config-option-test ()
  "Test model changes prefer session config options."
  (let* ((initial-config-options [((id . "model")
                                   (name . "Model")
                                   (category . "model")
                                   (type . "select")
                                   (currentValue . "gpt-5")
                                   (options . [((value . "gpt-5")
                                                (name . "GPT-5"))
                                               ((value . "gpt-5.5")
                                                (name . "GPT-5.5"))]))])
         (normalized-options (agent-shell--normalize-config-options
                              initial-config-options))
         (state (list (cons :client 'test-client)
                      (cons :session (list (cons :id "session-1")
                                           (cons :config-options normalized-options)))
                      (cons :config-options normalized-options)))
         (sent-request nil)
         (success-callback nil)
         (updated-config-options [((id . "model")
                                   (name . "Model")
                                   (category . "model")
                                   (type . "select")
                                   (currentValue . "gpt-5.5")
                                   (options . [((value . "gpt-5")
                                                (name . "GPT-5"))
                                               ((value . "gpt-5.5")
                                                (name . "GPT-5.5"))]))]))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq sent-request (plist-get args :request))
                 (setq success-callback (plist-get args :on-success))))
              ((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore))
      (agent-shell--config-option-set-model-id :model-id "gpt-5.5")
      (should (equal (map-elt sent-request :method)
                     "session/set_config_option"))
      (should (equal (map-nested-elt sent-request '(:params configId))
                     "model"))
      (funcall success-callback
               `((configOptions . ,updated-config-options)))
      (should (equal (agent-shell--current-model-id state) "gpt-5.5")))))

(ert-deftest agent-shell--set-session-config-option-emits-event-test ()
  "Test `agent-shell--set-session-config-option' emits `config-option-update'."
  (let ((state (list (cons :client 'test-client)
                     (cons :session (list (cons :id "session-1")))))
        (emitted nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (funcall (plist-get args :on-success)
                          '((configOptions . [((id . "model")
                                               (name . "Model")
                                               (category . "model")
                                               (type . "select")
                                               (currentValue . "gpt-5.5")
                                               (options . [((value . "gpt-5.5")
                                                            (name . "GPT-5.5"))]))])))))
              ((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore)
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args)
                 (push args emitted))))
      (agent-shell--set-session-config-option :config-id "model" :value "gpt-5.5")
      (should (equal (plist-get (car emitted) :event) 'config-option-update))
      (should (equal (map-elt (car (map-elt (plist-get (car emitted) :data) :config-options))
                              :current-value)
                     "gpt-5.5")))))

(ert-deftest agent-shell-initialized-p-test ()
  "Test `agent-shell-initialized-p' reads current or given buffer."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state (list (cons :init-finished nil)))
    (should-not (agent-shell-initialized-p))
    (setf (map-elt agent-shell--state :init-finished) t)
    (should (agent-shell-initialized-p))
    (let ((shell-buffer (current-buffer)))
      (with-temp-buffer
        (should (agent-shell-initialized-p :shell-buffer shell-buffer))
        (should (string-prefix-p "Not an agent-shell buffer"
                                 (cadr (should-error (agent-shell-initialized-p)))))))))

(ert-deftest agent-shell-initialized-p-state-without-init-finished-test ()
  "Test `agent-shell-initialized-p' falls back to the session for older state."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:session . ((:id . nil)))))
    (should-not (agent-shell-initialized-p))
    (setq-local agent-shell--state '((:session . ((:id . "session-1")))))
    (should (agent-shell-initialized-p))))

(ert-deftest agent-shell-config-option-not-initialized-test ()
  "Test config option functions signal until the shell is initialized."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (rename-buffer "initializing" t)
    (setq-local agent-shell--state
                `((:init-finished . nil)
                  (:session . ((:id . "session-1")
                               (:config-options . ,(agent-shell--normalize-config-options
                                                    [((id . "effort")
                                                      (category . "thought_level")
                                                      (currentValue . "low"))]))))))
    (cl-letf (((symbol-function 'agent-shell--send-request)
               (lambda (&rest _args)
                 (error "Should not send a request"))))
      (dolist (call (list (lambda () (agent-shell-config-options))
                          (lambda () (agent-shell-config-option :id "effort"))
                          (lambda () (agent-shell-config-option-value :id "effort"))
                          (lambda () (agent-shell-set-config-option-value :id "effort"
                                                                          :value "high"))))
        (should (string-prefix-p "Shell not initialized yet: initializing"
                                 (cadr (should-error (funcall call)))))))))

(ert-deftest agent-shell--handle-emits-init-finished-once-test ()
  "Test `agent-shell--handle' emits `init-finished' once per initialization."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (map-put! agent-shell--state :client '((:request-handlers . handlers)
                                           (:notification-handlers . handlers)
                                           (:error-handlers . handlers)))
    (map-put! agent-shell--state :initialized t)
    (map-put! (map-elt agent-shell--state :session) :id "session-1")
    (let ((events nil))
      (cl-letf (((symbol-function 'shell-maker--current-request-id)
                 (lambda () 0))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest args)
                   (push (plist-get args :event) events))))
        (agent-shell--handle :shell-buffer (current-buffer))
        (should (agent-shell-initialized-p))
        (agent-shell--handle :shell-buffer (current-buffer))
        (should (equal events '(init-finished)))))))

(ert-deftest agent-shell--handle-state-without-init-finished-test ()
  "Test `agent-shell--handle' copes with state made before `:init-finished'."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state
                (map-delete (agent-shell--make-state :buffer (current-buffer))
                            :init-finished))
    (map-put! agent-shell--state :client '((:request-handlers . handlers)
                                           (:notification-handlers . handlers)
                                           (:error-handlers . handlers)))
    (map-put! agent-shell--state :initialized t)
    (map-put! (map-elt agent-shell--state :session) :id "session-1")
    (should-not (assq :init-finished agent-shell--state))
    (cl-letf (((symbol-function 'shell-maker--current-request-id)
               (lambda () 0))
              ((symbol-function 'agent-shell--emit-event)
               #'ignore))
      (agent-shell--handle :shell-buffer (current-buffer))
      (should (agent-shell-initialized-p))
      (with-temp-buffer
        (should-not (map-elt agent-shell--state :init-finished))))))

(ert-deftest agent-shell-config-options-test ()
  "Test `agent-shell-config-options' reads current or given buffer."
  (let ((normalized-options (agent-shell--normalize-config-options
                             [((id . "effort")
                               (name . "Effort")
                               (category . "thought_level")
                               (type . "select")
                               (currentValue . "low")
                               (options . [((value . "low") (name . "Low"))
                                           ((value . "high") (name . "High"))]))])))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state
                  `((:init-finished . t)
                    (:session . ((:id . "session-1")
                                 (:config-options . ,normalized-options)))))
      (let ((shell-buffer (current-buffer)))
        (should (equal (agent-shell-config-options) normalized-options))
        (with-temp-buffer
          (rename-buffer "not-a-shell" t)
          (should (string-prefix-p "Not an agent-shell buffer: not-a-shell"
                                   (cadr (should-error (agent-shell-config-options)))))
          (let ((config-options (agent-shell-config-options :shell-buffer shell-buffer)))
            (should (equal config-options normalized-options))
            (setf (map-elt (car config-options) :current-value) "high")
            (should (equal (map-elt (car normalized-options) :current-value)
                           "low"))))))))

(ert-deftest agent-shell-config-option-test ()
  "Test `agent-shell-config-option' finds options by id or category."
  (let ((normalized-options (agent-shell--normalize-config-options
                             [((id . "effort")
                               (name . "Effort")
                               (category . "thought_level")
                               (type . "select")
                               (currentValue . "low")
                               (options . [((value . "low") (name . "Low"))
                                           ((value . "high") (name . "High"))]))])))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state
                  `((:init-finished . t)
                    (:session . ((:id . "session-1")
                                 (:config-options . ,normalized-options)))))
      (should (equal (agent-shell-config-option :id "effort")
                     (car normalized-options)))
      (should (equal (agent-shell-config-option :category "thought_level")
                     (car normalized-options)))
      (should-not (agent-shell-config-option :category "model"))
      (let ((config-option (agent-shell-config-option :id "effort")))
        (setf (map-elt config-option :current-value) "high")
        (should (equal (map-elt (car normalized-options) :current-value)
                       "low"))))))

(ert-deftest agent-shell-config-option-ambiguous-category-test ()
  "Test `agent-shell-config-option' refuses to guess between options."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state
                `((:init-finished . t)
                  (:session . ((:id . "session-1")
                               (:config-options . ,(agent-shell--normalize-config-options
                                                    [((id . "effort")
                                                      (category . "thought_level")
                                                      (currentValue . "low"))
                                                     ((id . "reasoning")
                                                      (category . "thought_level")
                                                      (currentValue . "on"))]))))))
    (should (equal (cadr (should-error (agent-shell-config-option
                                        :category "thought_level")))
                   "Several thought_level options, pass :id with one of: effort, reasoning"))
    (should (equal (agent-shell-config-option-value :id "reasoning") "on"))
    (should (equal (cadr (should-error (agent-shell-config-option)))
                   "Pass either :id or :category"))
    (should (equal (cadr (should-error (agent-shell-config-option
                                        :id "effort"
                                        :category "thought_level")))
                   "Pass either :id or :category"))))

(ert-deftest agent-shell-config-option-value-test ()
  "Test `agent-shell-config-option-value' returns the current value."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state
                `((:init-finished . t)
                  (:session . ((:id . "session-1")
                               (:config-options . ,(agent-shell--normalize-config-options
                                                    [((id . "effort")
                                                      (category . "thought_level")
                                                      (currentValue . "low"))]))))))
    (should (equal (agent-shell-config-option-value :id "effort") "low"))
    (should (equal (agent-shell-config-option-value :category "thought_level") "low"))
    (should-not (agent-shell-config-option-value :category "model"))))

(ert-deftest agent-shell-set-config-option-value-test ()
  "Test `agent-shell-set-config-option-value' resolves categories and reports results."
  (let* ((acp-config-options (lambda (current-value)
                               `[((id . "effort")
                                  (name . "Effort")
                                  (category . "thought_level")
                                  (type . "select")
                                  (currentValue . ,current-value)
                                  (options . [((value . "low") (name . "Low"))
                                              ((value . "high") (name . "High"))]))]))
         (normalized-options (agent-shell--normalize-config-options
                              (funcall acp-config-options "low")))
         (state (list (cons :client 'test-client)
                      (cons :init-finished t)
                      (cons :session (list (cons :id "session-1")
                                           (cons :config-options normalized-options)))
                      (cons :config-options normalized-options)))
         (sent-request nil)
         (success-callback nil)
         (failure-callback nil)
         (result nil))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq sent-request (plist-get args :request))
                   (setq success-callback (plist-get args :on-success))
                   (setq failure-callback (plist-get args :on-failure))))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 #'ignore))
        (agent-shell-set-config-option-value
         :category "thought_level"
         :value "high"
         :on-success (lambda (success)
                       (setq result success))
         :on-failure (lambda (failure)
                       (setq result failure)))
        (should (equal (map-elt sent-request :method)
                       "session/set_config_option"))
        (should (equal (map-nested-elt sent-request '(:params configId))
                       "effort"))
        (should (equal (map-nested-elt sent-request '(:params value))
                       "high"))
        (funcall success-callback
                 `((configOptions . ,(funcall acp-config-options "high"))))
        (should (equal (map-nested-elt result '(:config-option :current-value))
                       "high"))
        (funcall failure-callback '((message . "Refused")) nil)
        (should (equal result '((:acp-error . ((message . "Refused"))))))))))

(ert-deftest agent-shell-set-config-option-value-unadvertised-test ()
  "Test `agent-shell-set-config-option-value' signals for unadvertised options."
  (let ((state (list (cons :client 'test-client)
                     (cons :init-finished t)
                     (cons :session (list (cons :id "session-1")
                                          (cons :models '(((:model-id . "gpt-5")))))))))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest _args)
                   (error "Should not send a request"))))
        (should (equal (cadr (should-error (agent-shell-set-config-option-value
                                            :category "thought_level"
                                            :value "high")))
                       "Agent advertises no thought_level option"))
        (should (equal (cadr (should-error (agent-shell-set-config-option-value
                                            :category "model"
                                            :value "gpt-5")))
                       "Agent advertises no model option"))
        (with-temp-buffer
          (should (string-prefix-p "Not an agent-shell buffer"
                                   (cadr (should-error (agent-shell-set-config-option-value
                                                        :id "effort"
                                                        :value "high"))))))))))

(ert-deftest agent-shell--config-option-set-mode-id-config-option-test ()
  "Test mode changes prefer session config options."
  (let* ((initial-config-options [((id . "mode")
                                   (name . "Mode")
                                   (category . "mode")
                                   (type . "select")
                                   (currentValue . "ask")
                                   (options . [((value . "ask")
                                                (name . "Ask"))
                                               ((value . "auto")
                                                (name . "Auto"))]))])
         (normalized-options (agent-shell--normalize-config-options
                              initial-config-options))
         (state (list (cons :client 'test-client)
                      (cons :session (list (cons :id "session-1")
                                           (cons :config-options normalized-options)))
                      (cons :config-options normalized-options)))
         (sent-request nil)
         (success-callback nil)
         (updated-config-options [((id . "mode")
                                   (name . "Mode")
                                   (category . "mode")
                                   (type . "select")
                                   (currentValue . "auto")
                                   (options . [((value . "ask")
                                                (name . "Ask"))
                                               ((value . "auto")
                                                (name . "Auto"))]))]))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq sent-request (plist-get args :request))
                 (setq success-callback (plist-get args :on-success))))
              ((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore))
      (agent-shell--config-option-set-mode-id :mode-id "auto")
      (should (equal (map-elt sent-request :method)
                     "session/set_config_option"))
      (should (equal (map-nested-elt sent-request '(:params configId))
                     "mode"))
      (should (equal (map-nested-elt sent-request '(:params value))
                     "auto"))
      (funcall success-callback
               `((configOptions . ,updated-config-options)))
      (should (equal (agent-shell--current-mode-id state) "auto")))))

(ert-deftest agent-shell--config-option-set-model-id-legacy-fallback-test ()
  "Test model changes fall back to legacy ACP model requests."
  (let* ((models '(((:model-id . "gpt-5")
                    (:name . "GPT-5"))
                   ((:model-id . "gpt-5.5")
                    (:name . "GPT-5.5"))))
         (session (list (cons :id "session-1")
                        (cons :model-id "gpt-5")
                        (cons :models models)))
         (state (list (cons :client 'test-client)
                      (cons :session session)))
         (sent-request nil)
         (success-callback nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq sent-request (plist-get args :request))
                 (setq success-callback (plist-get args :on-success))))
              ((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore))
      (agent-shell--config-option-set-model-id :model-id "gpt-5.5")
      (should (equal (map-elt sent-request :method)
                     "session/set_model"))
      (should (equal (map-nested-elt sent-request '(:params modelId))
                     "gpt-5.5"))
      (funcall success-callback nil)
      (should (equal (agent-shell--current-model-id state) "gpt-5.5")))))

(ert-deftest agent-shell--config-option-set-model-id-config-option-no-echo-test ()
  "Test model changes update local state when response omits configOptions."
  (let* ((initial-config-options [((id . "model")
                                   (name . "Model")
                                   (category . "model")
                                   (type . "select")
                                   (currentValue . "gpt-5")
                                   (options . [((value . "gpt-5")
                                                (name . "GPT-5"))
                                               ((value . "gpt-5.5")
                                                (name . "GPT-5.5"))]))])
         (normalized-options (agent-shell--normalize-config-options
                              initial-config-options))
         (state (list (cons :client 'test-client)
                      (cons :session (list (cons :id "session-1")
                                           (cons :config-options normalized-options)))
                      (cons :config-options normalized-options)))
         (success-callback nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq success-callback (plist-get args :on-success))))
              ((symbol-function 'agent-shell--update-header-and-mode-line)
               #'ignore))
      (agent-shell--config-option-set-model-id :model-id "gpt-5.5")
      (funcall success-callback nil)
      (should (equal (agent-shell--current-model-id state) "gpt-5.5")))))

(ert-deftest agent-shell--make-transcript-frontmatter-test ()
  "Test `agent-shell--make-transcript-frontmatter' function."
  ;; All fields present.  Times render as unquoted YAML timestamps.
  (should (equal (agent-shell--make-transcript-frontmatter
                  `(("agent" . "Claude")
                    ("started" . ,(encode-time '(41 17 18 2 11 2025 nil nil -18000)))
                    ("working_directory" . "/home/user/project/")
                    ("session_id" . "eb5b6105")
                    ("model" . "opus")))
                 (format "---
agent: \"Claude\"
started: %s
working_directory: \"/home/user/project/\"
session_id: \"eb5b6105\"
model: \"opus\"
---

"
                         (format-time-string "%FT%T%:z"
                                             (encode-time '(41 17 18 2 11 2025 nil nil -18000))))))
  ;; Nil values omit their key entirely.
  (should (equal (agent-shell--make-transcript-frontmatter
                  '(("agent" . "Claude")
                    ("session_id" . nil)
                    ("model" . nil)))
                 "---
agent: \"Claude\"
---

"))
  ;; Quotes, backslashes and newlines are escaped.
  (should (equal (agent-shell--make-transcript-frontmatter
                  '(("working_directory" . "C:\\Users\\\"me\"\nproject")))
                 "---
working_directory: \"C:\\\\Users\\\\\\\"me\\\"\\nproject\"
---

")))

(ert-deftest agent-shell--make-transcript-tool-call-entry-test ()
  "Test `agent-shell--make-transcript-tool-call-entry' function."
  ;; Mock format-time-string to return a predictable value
  (cl-letf (((symbol-function 'format-time-string)
             (lambda (format &optional _time _zone)
               (cond
                ((string= format "%F %T") "2025-11-02 18:17:41")
                (t (error "Unexpected format-time-string format: %s" format))))))

    ;; Test with all parameters provided
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "grep \"transcript\""
                  :kind "search"
                  :description "Search for transcript references"
                  :command "grep \"transcript\""
                  :output "Found 6 files\n/path/to/file1.md\n/path/to/file2.md")))
      (should (equal entry "\n\n### Tool Call [completed]: grep \"transcript\"

**Tool:** search
**Timestamp:** 2025-11-02 18:17:41
**Description:** Search for transcript references
**Command:** grep \"transcript\"

```
Found 6 files
/path/to/file1.md
/path/to/file2.md
```
")))

    ;; Test with minimal parameters
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "test command"
                  :output "simple output")))
      (should (equal entry "\n\n### Tool Call [completed]: test command

**Timestamp:** 2025-11-02 18:17:41

```
simple output
```
")))

    ;; Test with nil status and title
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status nil
                  :title nil
                  :output "output")))
      (should (equal entry "

### Tool Call [no status]: \n
**Timestamp:** 2025-11-02 18:17:41

```
output
```
")))

    ;; Test that output whitespace is trimmed
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "test"
                  :output "  \n  output with spaces  \n  ")))
      (should (equal entry "\n\n### Tool Call [completed]: test

**Timestamp:** 2025-11-02 18:17:41

```
output with spaces
```
")))

    ;; Test that code blocks in output are stripped and output containing backtick fences gets a longer outer fence
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "test"
                  :output "```\ncode block content\n```")))
      (should (equal entry "

### Tool Call [completed]: test

**Timestamp:** 2025-11-02 18:17:41

````
```
code block content
```
````
")))

    ;; Test that output containing backtick fences with whitespace is trimmed and output containing backtick fences gets a longer outer fence
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "test"
                  :output "  \n  ```\ncode block content with spaces\n```\n")))
      (should (equal entry "

### Tool Call [completed]: test

**Timestamp:** 2025-11-02 18:17:41

````
```
code block content with spaces
```
````
")))

    ;; Test output with 4-backtick fences gets 5-backtick outer fence
    (let ((entry (agent-shell--make-transcript-tool-call-entry
                  :status "completed"
                  :title "test"
                  :output "````\ncode block content\n````")))
      (should (equal entry "\n\n### Tool Call [completed]: test

**Timestamp:** 2025-11-02 18:17:41

`````
````
code block content
````
`````
")))))

(ert-deftest agent-shell--longest-backtick-run-test ()
  "Test `agent-shell--longest-backtick-run'."
  (should (= (agent-shell--longest-backtick-run "") 0))
  (should (= (agent-shell--longest-backtick-run "no backticks here") 0))
  (should (= (agent-shell--longest-backtick-run "has `one` inline") 1))
  (should (= (agent-shell--longest-backtick-run "has ``` three") 3))
  (should (= (agent-shell--longest-backtick-run "```elisp\n(foo)\n```") 3))
  (should (= (agent-shell--longest-backtick-run "has ```` four and ``` three") 4))
  (should (= (agent-shell--longest-backtick-run "``````") 6)))

(ert-deftest agent-shell--indent-markdown-headers-test ()
  "Test `agent-shell--indent-markdown-headers'."
  ;; Text without headers is unchanged.
  (should (equal (agent-shell--indent-markdown-headers "no headers here")
                 "no headers here"))
  ;; Simple H1 becomes H3.
  (should (equal (agent-shell--indent-markdown-headers "# Foo")
                 "### Foo"))
  ;; H2 becomes H4.
  (should (equal (agent-shell--indent-markdown-headers "## Bar")
                 "#### Bar"))
  ;; H4 becomes H6.
  (should (equal (agent-shell--indent-markdown-headers "#### Deep")
                 "###### Deep"))
  ;; H5 is capped at H6.
  (should (equal (agent-shell--indent-markdown-headers "##### Five")
                 "###### Five"))
  ;; H6 stays at H6.
  (should (equal (agent-shell--indent-markdown-headers "###### Six")
                 "###### Six"))
  ;; Mixed content with multiple headers.
  (should (equal (agent-shell--indent-markdown-headers
                  "some text\n# Heading 1\nmore text\n## Heading 2\nend")
                 "some text\n### Heading 1\nmore text\n#### Heading 2\nend"))
  ;; Headers inside code blocks are left unchanged.
  (should (equal (agent-shell--indent-markdown-headers
                  "before\n```\n# code comment\n## also code\n```\nafter")
                 "before\n```\n# code comment\n## also code\n```\nafter"))
  ;; Headers outside code blocks are indented, inside are not.
  (should (equal (agent-shell--indent-markdown-headers
                  "# Top\n```\n# Inside\n```\n# Bottom")
                 "### Top\n```\n# Inside\n```\n### Bottom"))
  ;; Code blocks with 4+ backticks.
  (should (equal (agent-shell--indent-markdown-headers
                  "````\n# Inside\n````\n# Outside")
                 "````\n# Inside\n````\n### Outside"))
  ;; Nested code blocks (inner fence shorter than outer).
  (should (equal (agent-shell--indent-markdown-headers
                  "````\n```\n# Inside\n```\n````\n# Outside")
                 "````\n```\n# Inside\n```\n````\n### Outside"))
  ;; Nil input returns empty string.
  (should (equal (agent-shell--indent-markdown-headers nil) ""))
  ;; Empty string.
  (should (equal (agent-shell--indent-markdown-headers "") ""))
  ;; Hash without space is not a header.
  (should (equal (agent-shell--indent-markdown-headers "#not-a-header")
                 "#not-a-header"))
  ;; Simulated LLM output with mixed headers and code blocks.
  ;; This is the primary transcript use case: an agent response containing
  ;; its own markdown structure that must be indented to stay below the
  ;; transcript's ## section headers.
  (should (equal (agent-shell--indent-markdown-headers
                  (concat "Here's my analysis:\n"
                          "# Summary\n"
                          "Some text\n"
                          "## Details\n"
                          "More text\n"
                          "```elisp\n"
                          "# this is a comment in code\n"
                          "(defun foo () nil)\n"
                          "```\n"
                          "### Conclusion\n"
                          "Final thoughts"))
                 (concat "Here's my analysis:\n"
                          "### Summary\n"
                          "Some text\n"
                          "#### Details\n"
                          "More text\n"
                          "```elisp\n"
                          "# this is a comment in code\n"
                          "(defun foo () nil)\n"
                          "```\n"
                          "##### Conclusion\n"
                          "Final thoughts")))
  ;; Tool call entries (### Tool Call) are NOT passed through this function
  ;; because they are code-generated, not LLM output.  Verify that if
  ;; they hypothetically were, they would be indented -- this confirms the
  ;; function is agnostic and the correct behavior comes from applying it
  ;; only to LLM text.
  (should (equal (agent-shell--indent-markdown-headers "### Tool Call [completed]: grep")
                 "##### Tool Call [completed]: grep")))

(ert-deftest agent-shell--separate-transcript-after-agent-message-test ()
  "Ensure a turn ending mid-agent-message leaves a blank-line separator.

Reproduces the interrupted-turn bug where an interrupted agent
message had no trailing newline, so the next `## User' heading was
glued onto the same line as the partial message:

    Actually, I should## User (2026-06-20 19:45:42)

The separator must be written whether the turn ends in success or
failure (interrupt), so `agent-shell--append-transcript' can be
driven by a single helper on both paths."
  (let ((file (make-temp-file "agent-shell-transcript")))
    (unwind-protect
        ;; `agent-shell--ensure-transcript-file' guards on the major mode
        ;; and creates the file with a header; the file is pre-seeded
        ;; here, so stub it to just hand back the path and exercise the
        ;; real conditional + real `write-region' append.
        (cl-letf (((symbol-function 'agent-shell--ensure-transcript-file)
                   (lambda () file)))
          ;; Simulate content left by an interrupted agent_message_chunk:
          ;; a header plus partial body with NO trailing newline.
          (write-region (format "## Agent (%s)\n\nActually, I should"
                                (format-time-string "%F %T"))
                        nil file)
          ;; The turn ending mid-message must add the blank-line separator.
          (agent-shell--separate-transcript-after-agent-message
           :last-entry-type "agent_message_chunk"
           :file-path file)
          (with-temp-buffer
            (insert-file-contents file)
            ;; The next `## User' must land on its own line, i.e. the
            ;; agent's partial body must be followed by a blank line.
            (should (string-suffix-p "Actually, I should\n\n"
                                     (buffer-string))))
          ;; When the turn did not end on an agent message, no separator
          ;; is written (avoids spurious blank lines elsewhere).
          (let ((size-before (file-attribute-size
                              (file-attributes file))))
            (agent-shell--separate-transcript-after-agent-message
             :last-entry-type "tool_call"
             :file-path file)
            (should (= (file-attribute-size (file-attributes file))
                       size-before))))
      (delete-file file))))

(ert-deftest agent-shell--find-session-transcript-test ()
  "Test finding a session's newest transcript by its frontmatter."
  (let ((dir (make-temp-file "transcripts" t)))
    (unwind-protect
        (cl-flet ((write (name session-id body mtime)
                    (let ((file (expand-file-name name dir)))
                      (with-temp-file file
                        (insert (agent-shell--make-transcript-frontmatter
                                 (list (cons "agent" "Claude")
                                       (cons "session_id" session-id)))
                                body))
                      (set-file-times file (seconds-to-time mtime))
                      file)))
          (write "older.md" "abc" "# Agent Shell Transcript\n" 100)
          (let ((newer (write "newer.md" "abc" "# Agent Shell Transcript\n" 200)))
            (write "other.md" "xyz" "# Agent Shell Transcript\n" 300)
            ;; Only mentions the id in its body, not its frontmatter.
            (write "body.md" "xyz" "\nsession_id: \"abc\"\n" 400)
            (should (equal (agent-shell--find-session-transcript "abc" dir) newer))
            (should-not (agent-shell--find-session-transcript "missing" dir))
            (should-not (agent-shell--find-session-transcript
                         "abc" (expand-file-name "no-such-dir" dir)))))
      (delete-directory dir t))))

(ert-deftest agent-shell--use-session-transcript-test ()
  "Test a resumed shell writes to its session's existing transcript."
  (let ((dir (make-temp-file "transcripts" t)))
    (unwind-protect
        (with-temp-buffer
          (let ((existing (expand-file-name "2026-12-07-18-13-02.md" dir))
                (fresh (expand-file-name "2026-12-07-19-21-45.md" dir)))
            (with-temp-file existing
              (insert (agent-shell--make-transcript-frontmatter
                       (list (cons "session_id" "abc")))))
            (setq-local agent-shell--transcript-file fresh)
            (agent-shell--use-session-transcript "missing")
            (should (equal agent-shell--transcript-file fresh))
            (agent-shell--use-session-transcript "abc")
            (should (equal agent-shell--transcript-file existing))
            (setq-local agent-shell--transcript-file nil)
            (agent-shell--use-session-transcript "abc")
            (should-not agent-shell--transcript-file)))
      (delete-directory dir t))))

(ert-deftest agent-shell--fork-transcript-test ()
  "Test a forked shell's transcript starts as a copy of its source's."
  (let ((dir (make-temp-file "transcripts" t)))
    (unwind-protect
        (with-temp-buffer
          (let ((source (expand-file-name "2026-12-07-18-13-02.md" dir))
                (fork (expand-file-name "2026-12-07-19-21-45.md" dir)))
            (with-temp-file source
              (insert (agent-shell--make-transcript-frontmatter
                       (list (cons "session_id" "abc")))
                      "# Agent Shell Transcript\n\n## User\n\nhello\n"))
            (setq-local agent-shell--state
                        (list (cons :session (list (cons :id "def")))))
            (setq-local agent-shell--transcript-file fork)
            (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () dir)))
              (agent-shell--fork-transcript :session-id "missing")
              (should-not (file-exists-p fork))
              (agent-shell--fork-transcript :session-id "abc"))
            (with-temp-buffer
              (insert-file-contents fork)
              (let ((text (buffer-string)))
                (should (string-match-p "\nsession_id: \"def\"\n" text))
                (should (string-match-p "\nforked_from: \"abc\"\n" text))
                (should-not (string-match-p "session_id: \"abc\"" text))
                (should (string-suffix-p
                         "---\n\n# Agent Shell Transcript\n\n## User\n\nhello\n"
                         text))))
            ;; The history load then finds the copy.
            (should (equal (agent-shell--find-session-transcript "def" dir) fork))
            ;; A fork at a cursor leaves the conversation out.
            (delete-file fork)
            (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () dir)))
              (agent-shell--fork-transcript :session-id "abc" :cursor-id "after:e1"))
            (with-temp-buffer
              (insert-file-contents fork)
              (should (string-match-p "\nforked_from: \"abc\"\n" (buffer-string)))
              (should (string-suffix-p "---\n\n# Agent Shell Transcript\n\n"
                                       (buffer-string))))))
      (delete-directory dir t))))

(ert-deftest agent-shell--append-transcript-recreates-deleted-dir-test ()
  "Recreate the transcript when its directory is deleted mid-session."
  (let* ((root (make-temp-file "agent-shell-transcript" t))
         (file (expand-file-name ".agent-shell/transcripts/t.md" root)))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'agent-shell-mode)
          (setq default-directory (file-name-as-directory root))
          (setq-local agent-shell--transcript-file file)
          (agent-shell--append-transcript :text "before\n" :file-path file)
          (delete-directory (expand-file-name ".agent-shell" root) t)
          (agent-shell--append-transcript :text "after\n" :file-path file)
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-prefix-p "---\nagent: " (buffer-string)))
            (should (string-suffix-p "after\n" (buffer-string)))))
      (delete-directory root t))))

(ert-deftest agent-shell--append-transcript-disables-when-project-deleted-test ()
  "Disable the transcript with a single message when the project is deleted."
  (let* ((root (make-temp-file "agent-shell-transcript" t))
         (file (expand-file-name ".agent-shell/transcripts/t.md" root))
         (messages nil))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'agent-shell-mode)
          (setq default-directory (file-name-as-directory root))
          (setq-local agent-shell--transcript-file file)
          (agent-shell--append-transcript :text "before\n"
                                          :file-path agent-shell--transcript-file)
          (delete-directory root t)
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (push (apply #'format args) messages))))
            (dotimes (_ 3)
              (agent-shell--append-transcript :text "after\n"
                                              :file-path agent-shell--transcript-file)))
          (should-not agent-shell--transcript-file)
          (should-not (file-exists-p root))
          (should (= (length messages) 1))
          (should (string-prefix-p "Transcript disabled:" (car messages))))
      (when (file-exists-p root)
        (delete-directory root t)))))

(ert-deftest agent-shell-mcp-servers-test ()
  "Test `agent-shell-mcp-servers' function normalization."
  ;; Test with nil
  (let ((agent-shell-mcp-servers nil))
    (should (equal (agent-shell--mcp-servers) nil)))

  ;; Test with empty list
  (let ((agent-shell-mcp-servers '()))
    (should (equal (agent-shell--mcp-servers) nil)))

  ;; Test stdio transport with lists that need normalization
  (let ((agent-shell-mcp-servers
         '(((name . "filesystem")
            (command . "npx")
            (args . ("-y" "@modelcontextprotocol/server-filesystem" "/tmp"))
            (env . (((name . "DEBUG") (value . "true"))
                    ((name . "LOG_LEVEL") (value . "info"))))))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "filesystem")
                     (command . "npx")
                     (args . ["-y" "@modelcontextprotocol/server-filesystem" "/tmp"])
                     (env . [((name . "DEBUG") (value . "true"))
                             ((name . "LOG_LEVEL") (value . "info"))]))])))

  ;; Test HTTP transport with lists that need normalization
  (let ((agent-shell-mcp-servers
         '(((name . "notion")
            (type . "http")
            (url . "https://mcp.notion.com/mcp")
            (headers . (((name . "Authorization") (value . "Bearer token"))
                        ((name . "Content-Type") (value . "application/json"))))))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "notion")
                     (type . "http")
                     (url . "https://mcp.notion.com/mcp")
                     (headers . [((name . "Authorization") (value . "Bearer token"))
                                 ((name . "Content-Type") (value . "application/json"))]))])))

  ;; Test empty list fields normalize to empty vectors
  (let ((agent-shell-mcp-servers
         '(((name . "empty")
            (command . "npx")
            (args . ())
            (env . ())
            (headers . ())))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "empty")
                     (command . "npx")
                     (args . [])
                     (env . [])
                     (headers . []))])))

  ;; Test with already-vectorized fields (should remain unchanged)
  (let ((agent-shell-mcp-servers
         '(((name . "filesystem")
            (command . "npx")
            (args . ["-y" "@modelcontextprotocol/server-filesystem" "/tmp"])
            (env . [])))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "filesystem")
                     (command . "npx")
                     (args . ["-y" "@modelcontextprotocol/server-filesystem" "/tmp"])
                     (env . []))])))

  ;; Test multiple servers
  (let ((agent-shell-mcp-servers
         '(((name . "notion")
            (type . "http")
            (url . "https://mcp.notion.com/mcp")
            (headers . ()))
           ((name . "filesystem")
            (command . "npx")
            (args . ("-y" "@modelcontextprotocol/server-filesystem" "/tmp"))
            (env . ())))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "notion")
                     (type . "http")
                     (url . "https://mcp.notion.com/mcp")
                     (headers . []))
                    ((name . "filesystem")
                     (command . "npx")
                     (args . ["-y" "@modelcontextprotocol/server-filesystem" "/tmp"])
                     (env . []))])))

  ;; Test stdio transport defaults missing ACP collection fields
  (let ((agent-shell-mcp-servers
         '(((name . "simple")
            (command . "simple-server")))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "simple")
                     (command . "simple-server")
                     (args . [])
                     (env . []))])))

  ;; Test HTTP transport defaults missing ACP collection fields
  (let ((agent-shell-mcp-servers
         '(((name . "remote")
            (type . "http")
            (url . "https://example.com/mcp")))))
    (should (equal (agent-shell--mcp-servers)
                   [((name . "remote")
                     (type . "http")
                     (url . "https://example.com/mcp")
                     (headers . []))]))))

(ert-deftest agent-shell-mcp-servers-per-agent-test ()
  "Per-agent `:mcp-servers' take precedence over `agent-shell-mcp-servers'."
  (let ((agent-shell-mcp-servers
         '(((name . "global") (type . "http") (url . "https://global/mcp")))))
    ;; The agent config's servers win when present.
    (let ((agent-shell--state
           (agent-shell--make-state
            :agent-config (agent-shell-make-agent-config
                           :identifier 'test
                           :mcp-servers '(((name . "per-agent")
                                           (type . "http")
                                           (url . "https://per-agent/mcp")))))))
      (should (equal (agent-shell--mcp-servers)
                     [((name . "per-agent")
                       (type . "http")
                       (url . "https://per-agent/mcp")
                       (headers . []))])))
    ;; Falls back to the global variable when the config has no override.
    (let ((agent-shell--state
           (agent-shell--make-state
            :agent-config (agent-shell-make-agent-config :identifier 'test))))
      (should (equal (agent-shell--mcp-servers)
                     [((name . "global")
                       (type . "http")
                       (url . "https://global/mcp")
                       (headers . []))])))))

(ert-deftest agent-shell--system-prompt-test ()
  "Built-in prompt leads, per-agent `:system-prompt' wins, none without capability."
  (let ((agent-shell-system-prompt "Global prompt."))
    ;; The agent config's prompt wins when present.
    (let ((agent-shell--state
           (agent-shell--make-state
            :agent-config (agent-shell-make-agent-config
                           :identifier 'test
                           :system-prompt "Per-agent prompt."))))
      (map-put! agent-shell--state :supports-system-prompt t)
      (should (equal (agent-shell--system-prompt)
                     (concat agent-shell-builtin-system-prompt
                             "\n\nPer-agent prompt."))))
    ;; Falls back to the global variable when the config has no override.
    (let ((agent-shell--state
           (agent-shell--make-state
            :agent-config (agent-shell-make-agent-config :identifier 'test))))
      (map-put! agent-shell--state :supports-system-prompt t)
      (should (equal (agent-shell--system-prompt)
                     (concat agent-shell-builtin-system-prompt
                             "\n\nGlobal prompt.")))
      ;; Agents not advertising the capability get no prompt.
      (map-put! agent-shell--state :supports-system-prompt nil)
      (should-not (agent-shell--system-prompt))))
  (let ((agent-shell-system-prompt nil)
        (agent-shell--state
         (agent-shell--make-state
          :agent-config (agent-shell-make-agent-config :identifier 'test))))
    ;; The built-in instructions are sent on their own.
    (map-put! agent-shell--state :supports-system-prompt t)
    (should (equal (agent-shell--system-prompt)
                   agent-shell-builtin-system-prompt))
    ;; Unless they are turned off too, leaving nothing to send.
    (let ((agent-shell-builtin-system-prompt nil))
      (should-not (agent-shell--system-prompt))))
  ;; Turning off the built-in instructions keeps the user's prompt.
  (let ((agent-shell-builtin-system-prompt nil)
        (agent-shell-system-prompt "Global prompt.")
        (agent-shell--state
         (agent-shell--make-state
          :agent-config (agent-shell-make-agent-config :identifier 'test))))
    (map-put! agent-shell--state :supports-system-prompt t)
    (should (equal (agent-shell--system-prompt) "Global prompt."))))

(ert-deftest agent-shell--ignored-system-prompt-warning-test ()
  "Warn only about user-configured prompts, naming the one ignored."
  (let ((agent-shell-builtin-system-prompt "Built-in.")
        (agent-shell-system-prompt nil)
        (agent-shell--state
         (agent-shell--make-state
          :agent-config (agent-shell-make-agent-config
                         :identifier 'test
                         :mode-line-name "Test"))))
    ;; The built-in prompt alone never warns.
    (should-not (agent-shell--ignored-system-prompt-warning))
    (let ((agent-shell-system-prompt "Global prompt."))
      (should (equal (agent-shell--ignored-system-prompt-warning)
                     "Test does not support system prompts, ignoring `agent-shell-system-prompt'"))
      ;; Agents supporting system prompts don't warn.
      (map-put! agent-shell--state :supports-system-prompt t)
      (should-not (agent-shell--ignored-system-prompt-warning))))
  (let ((agent-shell-system-prompt "Global prompt.")
        (agent-shell--state
         (agent-shell--make-state
          :agent-config (agent-shell-make-agent-config
                         :identifier 'test
                         :mode-line-name "Test"
                         :system-prompt "Per-agent prompt."))))
    (should (equal (agent-shell--ignored-system-prompt-warning)
                   "Test does not support system prompts, ignoring its agent config's :system-prompt"))))

(ert-deftest agent-shell--initiate-new-session-sends-system-prompt-test ()
  "Send the configured system prompt with session/new."
  (with-temp-buffer
    (let ((agent-shell-system-prompt "Keep answers short.")
          (request nil))
      (setq-local agent-shell--state
                  (agent-shell--make-state
                   :agent-config (agent-shell-make-agent-config :identifier 'test)
                   :buffer (current-buffer)))
      (map-put! agent-shell--state :supports-system-prompt t)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path) (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers) (lambda () []))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq request (plist-get args :request)))))
        (agent-shell--initiate-new-session :shell-buffer (current-buffer)
                                           :on-session-init #'ignore))
      (should (equal (map-nested-elt request '(:params systemPrompt))
                     `((mode . "append")
                       (content . [((type . "text")
                                    (text . ,(concat agent-shell-builtin-system-prompt
                                                     "\n\nKeep answers short.")))])))))))

(ert-deftest agent-shell--completion-bounds-test ()
  "Test `agent-shell--completion-bounds' function."
  (let ((path-chars "[:alnum:]/_.-"))

    ;; Test finding bounds after @ trigger
    (with-temp-buffer
      (insert "@file.txt")
      (goto-char (point-min))
      (forward-char 1)
      (let ((bounds (agent-shell--completion-bounds path-chars ?@)))
        (should bounds)
        (should (equal (map-elt bounds :start) 2))  ; start after @
        (should (equal (map-elt bounds :end) 10)))) ; end of file.txt

    ;; Test with cursor in middle of word
    (with-temp-buffer
      (insert "@some/path/file.el")
      (goto-char 8)
      (let ((bounds (agent-shell--completion-bounds path-chars ?@)))
        (should bounds)
        (should (equal (map-elt bounds :start) 2))
        (should (equal (map-elt bounds :end) 19))))

    ;; Test returns nil when trigger character is missing
    (with-temp-buffer
      (insert "file.txt")
      (goto-char (point-min))
      (let ((bounds (agent-shell--completion-bounds path-chars ?@)))
        (should-not bounds)))

    ;; Test with empty word after trigger
    (with-temp-buffer
      (insert "@ ")
      (goto-char 2) ; Right after @
      (let ((bounds (agent-shell--completion-bounds path-chars ?@)))
        (should bounds)
        (should (equal (map-elt bounds :start) 2))
        (should (equal (map-elt bounds :end) 2)))) ; Empty range

    ;; Test with text before trigger
    (with-temp-buffer
      (insert "Look at @README.md please")
      (goto-char 12) ; In middle of README
      (let ((bounds (agent-shell--completion-bounds path-chars ?@)))
        (should bounds)
        (should (equal (map-elt bounds :start) 10))
        (should (equal (map-elt bounds :end) 19))))))

(ert-deftest agent-shell--capf-exit-with-space-test ()
  "Test `agent-shell--capf-exit-with-space' function."
  (with-temp-buffer
    (insert "test")
    (agent-shell--capf-exit-with-space "ignored" 'finished)
    (should (equal (buffer-string) "test "))
    (should (equal (point) 6))))

(ert-deftest agent-shell-subscribe-to-test ()
  "Test `agent-shell-subscribe-to' and event dispatching."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :on-event (lambda (event)
                   (push event received-events)))

      (agent-shell--emit-event :event 'init-client)
      (agent-shell--emit-event :event 'init-session)
      (agent-shell--emit-event :event 'init-model)

      (should (= (length received-events) 3))

      ;; Events are pushed, so most recent is first
      (should (equal (map-elt (nth 2 received-events) :event) 'init-client))
      (should (equal (map-elt (nth 1 received-events) :event) 'init-session))
      (should (equal (map-elt (nth 0 received-events) :event) 'init-model)))))

(ert-deftest agent-shell-subscribe-to-filtered-test ()
  "Test `agent-shell-subscribe-to' with :event filter."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :event 'init-session
       :on-event (lambda (event)
                   (push event received-events)))

      (agent-shell--emit-event :event 'init-client)
      (agent-shell--emit-event :event 'init-session)
      (agent-shell--emit-event :event 'init-client)
      (agent-shell--emit-event :event 'init-session)

      ;; Only init-session events should be received
      (should (= (length received-events) 2))
      (should (equal (map-elt (nth 0 received-events) :event) 'init-session))
      (should (equal (map-elt (nth 1 received-events) :event) 'init-session)))))

(ert-deftest agent-shell-unsubscribe-test ()
  "Test `agent-shell-unsubscribe' removes subscription."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((token (agent-shell-subscribe-to
                    :shell-buffer (current-buffer)
                    :on-event (lambda (event)
                                (push event received-events)))))

        (agent-shell--emit-event :event 'init-client)
        (should (= (length received-events) 1))

        (agent-shell-unsubscribe :subscription token)

        (agent-shell--emit-event :event 'init-session)
        ;; Should still be 1 — no new events after unsubscribe
        (should (= (length received-events) 1))))))

(ert-deftest agent-shell--emit-event-with-data-test ()
  "Test `agent-shell--emit-event' passes :data to subscribers."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :on-event (lambda (event)
                   (push event received-events)))

      (agent-shell--emit-event
       :event 'file-write
       :data (list (cons :path "/tmp/test.txt")
                   (cons :content "hello")))

      (should (= (length received-events) 1))
      (let ((event (car received-events)))
        (should (equal (map-elt event :event) 'file-write))
        (should (equal (map-elt (map-elt event :data) :path) "/tmp/test.txt"))
        (should (equal (map-elt (map-elt event :data) :content) "hello"))))))

(ert-deftest agent-shell--emit-event-data-omitted-when-nil-test ()
  "Test `agent-shell--emit-event' omits :data when nil."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :on-event (lambda (event)
                   (push event received-events)))

      (agent-shell--emit-event :event 'init-client)

      (should (= (length received-events) 1))
      (let ((event (car received-events)))
        (should (equal (map-elt event :event) 'init-client))
        (should-not (assoc :data event))))))

(ert-deftest agent-shell--emit-event-no-subscribers-test ()
  "Test `agent-shell--emit-event' works with no subscribers."
  (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                  (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      ;; Should not error when no subscriptions exist
      (agent-shell--emit-event :event 'init-client))))

(ert-deftest agent-shell--emit-event-isolates-throwing-subscriber-test ()
  "Test `agent-shell--emit-event' isolates a throwing subscriber.
A subscriber signaling an error must not abort dispatch to the
remaining subscribers nor propagate out of `agent-shell--emit-event'."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :on-event (lambda (_event) (error "Boom")))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :on-event (lambda (event) (push event received-events)))

      ;; Should not propagate the subscriber's error.
      (agent-shell--emit-event :event 'init-client)

      ;; The non-throwing subscriber must still have received the event.
      (should (= (length received-events) 1))
      (should (equal (map-elt (car received-events) :event) 'init-client)))))

(ert-deftest agent-shell--sync-system-sleep-tracks-status-test ()
  "Test system sleep tracks `agent-shell-status' across a turn."
  ;; The `cl-letf' below is what makes
  ;; `agent-shell--system-sleep-available-p' return non-nil, so these
  ;; run on Emacs < 31 too, where the library is absent.
  (let ((blocked 0)
        (status 'busy)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell-inhibit-system-sleep t))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) status))
              ((symbol-function 'system-sleep-block-sleep)
               (lambda (&rest _) (setq blocked (1+ blocked)) '(:system test)))
              ((symbol-function 'system-sleep-unblock-sleep)
               (lambda (_token) (setq blocked (1- blocked)))))
      ;; Busy blocks sleep.
      (setq status 'busy)
      (agent-shell--emit-event :event 'input-submitted)
      (should (equal (map-elt state :sleep-token) '(:system test)))
      (should (= blocked 1))

      ;; Blocked (waiting on a permission) is waiting on user input, so
      ;; it releases the block.
      (setq status 'blocked)
      (agent-shell--emit-event :event 'permission-request)
      (should-not (map-elt state :sleep-token))
      (should (= blocked 0))

      ;; Resuming work blocks it again.
      (setq status 'busy)
      (agent-shell--emit-event :event 'permission-response)
      (should (= blocked 1))

      ;; Ready releases it.
      (setq status 'ready)
      (agent-shell--emit-event :event 'turn-complete)
      (should-not (map-elt state :sleep-token))
      (should (= blocked 0)))))

(ert-deftest agent-shell--sync-system-sleep-terminal-event-releases-test ()
  "Test `error'/`clean-up' release the block even when status reads busy."
  ;; The `cl-letf' below is what makes
  ;; `agent-shell--system-sleep-available-p' return non-nil, so these
  ;; run on Emacs < 31 too, where the library is absent.
  (let ((blocked 0)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell-inhibit-system-sleep t))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) 'busy))
              ((symbol-function 'system-sleep-block-sleep)
               (lambda (&rest _) (setq blocked (1+ blocked)) '(:system test)))
              ((symbol-function 'system-sleep-unblock-sleep)
               (lambda (_token) (setq blocked (1- blocked)))))
      (agent-shell--emit-event :event 'input-submitted)
      (should (= blocked 1))
      ;; Status still reports busy, but a terminal event must release.
      (agent-shell--emit-event :event 'error)
      (should-not (map-elt state :sleep-token))
      (should (= blocked 0)))))

(ert-deftest agent-shell--sync-system-sleep-disabled-is-noop-test ()
  "Test no sleep block is acquired when the option is nil."
  (let ((require-calls 0)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell--system-sleep-load-attempted nil)
        (agent-shell-inhibit-system-sleep nil))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) 'busy))
              ((symbol-function 'require)
               (lambda (&rest _)
                 (setq require-calls (1+ require-calls))
                 nil))
              ((symbol-function 'system-sleep-block-sleep) nil))
      (agent-shell--emit-event :event 'input-submitted)
      (should-not (map-elt state :sleep-token))
      (should (= 0 require-calls)))))

(ert-deftest agent-shell--sync-system-sleep-unavailable-loads-once-test ()
  "Test unavailable sleep support is loaded at most once."
  (let ((require-calls 0)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell--system-sleep-load-attempted nil)
        (agent-shell-inhibit-system-sleep t))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) 'busy))
              ((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (should (eq feature 'system-sleep))
                 (setq require-calls (1+ require-calls))
                 nil))
              ((symbol-function 'system-sleep-block-sleep) nil))
      (agent-shell--emit-event :event 'input-submitted)
      (agent-shell--emit-event :event 'tool-call-update)
      (should (= 1 require-calls))
      (should-not (map-elt state :sleep-token)))))

(ert-deftest agent-shell--sync-system-sleep-single-token-test ()
  "Test repeated busy events don't leak extra blocks."
  ;; The `cl-letf' below is what makes
  ;; `agent-shell--system-sleep-available-p' return non-nil, so these
  ;; run on Emacs < 31 too, where the library is absent.
  (let ((blocked 0)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell-inhibit-system-sleep t))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) 'busy))
              ((symbol-function 'system-sleep-block-sleep)
               (lambda (&rest _) (setq blocked (1+ blocked)) '(:system test)))
              ((symbol-function 'system-sleep-unblock-sleep)
               (lambda (_token) (setq blocked (1- blocked)))))
      (agent-shell--emit-event :event 'input-submitted)
      (agent-shell--emit-event :event 'tool-call-update)
      (should (= blocked 1))

      (agent-shell--emit-event :event 'clean-up)
      (should (= blocked 0)))))

(ert-deftest agent-shell--sync-system-sleep-non-token-not-released-test ()
  "Test a non-token block result is reported and never released.
`system-sleep-block-sleep' returns `warn''s t when, for example, logind
requires interactive authorization."
  ;; The `cl-letf' below is what makes
  ;; `agent-shell--system-sleep-available-p' return non-nil, so these
  ;; run on Emacs < 31 too, where the library is absent.
  (let ((unblock-calls 0)
        (messages nil)
        (state (list (cons :buffer (current-buffer))
                     (cons :event-subscriptions nil)
                     (cons :sleep-token nil)))
        (agent-shell-inhibit-system-sleep t))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () state))
              ((symbol-function 'agent-shell-status)
               (lambda (&rest _) 'busy))
              ((symbol-function 'system-sleep-block-sleep)
               (lambda (&rest _) t))
              ((symbol-function 'system-sleep-unblock-sleep)
               (lambda (_token) (setq unblock-calls (1+ unblock-calls))))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (agent-shell--emit-event :event 'input-submitted)
      (should-not (map-elt state :sleep-token))
      (should (seq-find (lambda (msg)
                          (string-prefix-p "Sleep inhibit unavailable" msg))
                        messages))
      (agent-shell--emit-event :event 'clean-up)
      (should (= unblock-calls 0)))))

(ert-deftest agent-shell-subscribe-to-prompt-ready-test ()
  "Test subscribing to `prompt-ready' event."
  (let* ((received-events nil)
         (agent-shell--state (list (cons :buffer (current-buffer))
                                   (cons :event-subscriptions nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :event 'prompt-ready
       :on-event (lambda (event)
                   (push event received-events)))

      ;; Other events should not be received.
      (agent-shell--emit-event :event 'init-session)
      (agent-shell--emit-event :event 'init-finished)
      (should (= (length received-events) 0))

      ;; prompt-ready should be received.
      (agent-shell--emit-event :event 'prompt-ready)
      (should (= (length received-events) 1))
      (should (equal (map-elt (nth 0 received-events) :event) 'prompt-ready)))))

(ert-deftest agent-shell-idle-event-fires-after-timeout-test ()
  "Test that idle event fires after timeout following a trigger event."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout 0.01)
          (fired nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (_event) (setq fired t)))
        (agent-shell--start-idle-timer :event 'permission-request)
        (sit-for 0.05)
        (should fired)))))

(ert-deftest agent-shell-idle-event-does-not-fire-immediately-test ()
  "Test that idle event does not fire synchronously."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout 999)
          (fired nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (_event) (setq fired t)))
        (agent-shell--start-idle-timer :event 'permission-request)
        (should-not fired)))))

(ert-deftest agent-shell-idle-event-cancelled-by-activity-test ()
  "Test that activity cancels the idle timer."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout 0.01)
          (fired nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (_event) (setq fired t)))
        (agent-shell--start-idle-timer :event 'permission-request)
        (agent-shell--cancel-idle-timer)
        (sit-for 0.05)
        (should-not fired)))))

(ert-deftest agent-shell-idle-event-rearms-on-new-trigger-test ()
  "Test that re-firing a trigger event restarts the idle timer."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout 0.05)
          (count 0))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (_event) (setq count (1+ count))))
        (agent-shell--start-idle-timer :event 'permission-request)
        (sit-for 0.02)
        (agent-shell--start-idle-timer :event 'permission-request)
        (sit-for 0.08)
        (should (= count 1))))))

(ert-deftest agent-shell-idle-event-defaults-to-30-when-nil-test ()
  "Test that idle timer falls back to 30 seconds when timeout is nil."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell--start-idle-timer :event 'permission-request)
        (should (timerp (map-elt agent-shell--state :idle-timer)))))))

(ert-deftest agent-shell-idle-event-per-event-timeout-test ()
  "Test that idle timer uses per-event timeout from alist."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout '((permission-request . 0.01)
                                      (turn-complete . 999)))
          (fired nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (_event) (setq fired t)))
        (agent-shell--start-idle-timer :event 'permission-request)
        (sit-for 0.05)
        (should fired)))))

(ert-deftest agent-shell-idle-event-includes-trigger-and-buffer-test ()
  "Test that idle event data includes the trigger event and buffer."
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :buffer (current-buffer))
                                    (cons :event-subscriptions nil)
                                    (cons :idle-timer nil)))
          (agent-shell-idle-timeout 0.01)
          (buf (current-buffer))
          (received nil))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state)))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'idle
         :on-event (lambda (event) (setq received event)))
        (agent-shell--start-idle-timer :event 'turn-complete)
        (sit-for 0.05)
        (should (equal (map-nested-elt received '(:data :idle-event))
                       'turn-complete))
        (should (equal (map-nested-elt received '(:data :buffer))
                       buf))))))

(ert-deftest agent-shell-dwim-carries-context-to-first-viewport-open-test ()
  "Test `agent-shell--dwim' carries context into deferred viewport open."
  (let ((agent-shell-prefer-viewport-interaction t))
    (with-temp-buffer
      (let ((source-buffer (current-buffer))
            (show-buffer-args nil)
            (shell-buffer (generate-new-buffer " *agent-shell shell*")))
        (unwind-protect
            (progn
              (with-current-buffer shell-buffer
                (setq-local agent-shell-session-strategy 'prompt)
                (setq-local agent-shell--state
                            (agent-shell--make-state :buffer shell-buffer)))
              (cl-letf (((symbol-function 'derived-mode-p)
                         (lambda (&rest modes)
                           (and (eq (current-buffer) shell-buffer)
                                (memq 'agent-shell-mode modes))))
                        ((symbol-function 'agent-shell--shell-buffer)
                         (lambda (&rest _) shell-buffer))
                        ((symbol-function 'agent-shell--context)
                         (lambda (&key shell-buffer)
                           (ignore shell-buffer)
                           (when (eq (current-buffer) source-buffer)
                             "context from source")))
                        ((symbol-function 'agent-shell-viewport--show-buffer)
                         (lambda (&rest args)
                           (setq show-buffer-args args))))
                (with-current-buffer source-buffer
                  (agent-shell--dwim))
                (should-not show-buffer-args)
                (with-current-buffer shell-buffer
                  (agent-shell--emit-event :event 'session-selected))
                (should (equal (plist-get show-buffer-args :shell-buffer) shell-buffer))
                (should (equal (plist-get show-buffer-args :append)
                               "context from source"))))
          (kill-buffer shell-buffer))))))


(ert-deftest agent-shell-send-dwim-with-prefix-appends-context-once-test ()
  "Test `agent-shell-send-dwim' with a prefix arg appends context once.

With \\[universal-argument] \\[universal-argument], the command picks an
existing shell via `agent-shell--dwim' and must append the DWIM context to
the viewport exactly once.  `agent-shell--dwim' already performs the append,
so the command must not append a second time."
  (let ((agent-shell-prefer-viewport-interaction t))
    (with-temp-buffer
      (let ((source-buffer (current-buffer))
            (shell-buffer (generate-new-buffer " *agent-shell shell*"))
            (appends nil))
        (unwind-protect
            (progn
              (with-current-buffer shell-buffer
                (setq-local agent-shell-session-strategy 'reuse)
                (setq-local agent-shell--state
                            (agent-shell--make-state :buffer shell-buffer))
                (map-put! (map-elt agent-shell--state :session) :id "session-1"))
              (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                         (lambda (&rest _) shell-buffer))
                        ((symbol-function 'agent-shell--read-shell-buffer)
                         (lambda (&rest _) shell-buffer))
                        ((symbol-function 'agent-shell--context)
                         (lambda (&key shell-buffer)
                           (ignore shell-buffer)
                           "context from source"))
                        ((symbol-function 'shell-maker-busy)
                         (lambda (&rest _) nil))
                        ((symbol-function 'agent-shell-viewport--show-buffer)
                         (lambda (&rest args)
                           (push (plist-get args :append) appends))))
                (with-current-buffer source-buffer
                  (agent-shell-send-dwim '(16)))
                (should (equal appends '("context from source")))))
          (kill-buffer shell-buffer))))))

(ert-deftest agent-shell-send-dwim-without-prefix-appends-context-once-test ()
  "Test `agent-shell-send-dwim' without a prefix arg appends context once."
  (let ((agent-shell-prefer-viewport-interaction t))
    (with-temp-buffer
      (let ((source-buffer (current-buffer))
            (shell-buffer (generate-new-buffer " *agent-shell shell*"))
            (appends nil))
        (unwind-protect
            (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                       (lambda (&rest _) shell-buffer))
                      ((symbol-function 'agent-shell--context)
                       (lambda (&key shell-buffer)
                         (ignore shell-buffer)
                         "context from source"))
                      ((symbol-function 'shell-maker-busy)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-viewport--show-buffer)
                       (lambda (&rest args)
                         (push (plist-get args :append) appends))))
              (with-current-buffer source-buffer
                (agent-shell-send-dwim))
              (should (equal appends '("context from source"))))
          (kill-buffer shell-buffer))))))
(ert-deftest agent-shell--on-request-emits-permission-request-event-test ()
  "Test `agent-shell--on-request' emits permission-request event."
  (let ((received-events nil)
        (agent-shell--state (list (cons :buffer (current-buffer))
                                  (cons :event-subscriptions nil)
                                  (cons :tool-calls nil)
                                  (cons :last-entry-type nil)
                                  (cons :idle-timer nil))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest _))))
      (agent-shell-subscribe-to
       :shell-buffer (current-buffer)
       :event 'permission-request
       :on-event (lambda (event)
                   (push event received-events)))
      (agent-shell--on-request
       :state agent-shell--state
       :acp-request `((id . "req-123")
                      (method . "session/request_permission")
                      (params . ((toolCall . ((toolCallId . "tc-456")
                                              (title . "Run command")
                                              (status . "pending")
                                              (kind . "bash")))))))
      (should (= (length received-events) 1))
      (let ((data (map-elt (car received-events) :data)))
        (should (equal (map-elt data :request-id) "req-123"))
        (should (equal (map-elt data :tool-call-id) "tc-456"))
        (should (equal (map-elt (map-elt data :tool-call) :title)
                       "Run command"))))))

(ert-deftest agent-shell-mode-hook-subscriptions-survive-state-init ()
  "Subscriptions registered via `agent-shell-mode-hook' should persist."
  (let ((test-buffer nil)
        (hook-fn (lambda ()
                   (agent-shell-subscribe-to
                    :shell-buffer (current-buffer)
                    :event 'turn-complete
                    :on-event #'ignore)))
        (fake-process (start-process "fake-agent" nil "cat"))
        (config (list (cons :buffer-name "test-agent")
                      (cons :client-maker
                            (lambda (_buf)
                              (list (cons :command "cat")))))))
    (unwind-protect
        (progn
          (add-hook 'agent-shell-mode-hook hook-fn)
          (cl-letf (((symbol-function 'shell-maker-start-v2)
                     (lambda (&rest _args)
                       (setq test-buffer (get-buffer-create "*test-agent-shell*"))
                       (with-current-buffer test-buffer
                         (setq major-mode 'agent-shell-mode)
                         (run-hooks 'agent-shell-mode-hook))
                       test-buffer))
                    ((symbol-function 'shell-maker--process) (lambda () fake-process))
                    ((symbol-function 'agent-shell--finish-output) #'ignore)
                    ((symbol-function 'agent-shell--handle) #'ignore)
                    (agent-shell-file-completion-enabled nil))
            (let* ((shell-buffer (agent-shell--start :config config
                                                     :no-focus t
                                                     :new-session t))
                   (subs (map-elt (buffer-local-value 'agent-shell--state shell-buffer)
                                  :event-subscriptions)))
              (should (seq-find (lambda (sub)
                                  (eq 'turn-complete (map-elt sub :event)))
                                subs)))))
      (remove-hook 'agent-shell-mode-hook hook-fn)
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (when (and test-buffer (buffer-live-p test-buffer))
        (kill-buffer test-buffer)))))

(cl-defun agent-shell-tests--started-scroll-conservatively (&key mode-hook)
  "Return a new shell's `scroll-conservatively', with MODE-HOOK run in it."
  (let ((test-buffer nil)
        (fake-process (start-process "fake-agent" nil "cat")))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _args)
                     (setq test-buffer (generate-new-buffer "*test-agent-shell*"))
                     (with-current-buffer test-buffer
                       (setq major-mode 'agent-shell-mode)
                       (when mode-hook
                         (funcall mode-hook)))
                     test-buffer))
                  ((symbol-function 'shell-maker--process) (lambda () fake-process))
                  ((symbol-function 'agent-shell--finish-output) #'ignore)
                  ((symbol-function 'agent-shell--handle) #'ignore)
                  (agent-shell-file-completion-enabled nil))
          (buffer-local-value
           'scroll-conservatively
           (agent-shell--start :config `((:buffer-name . "test-agent")
                                         (:client-maker . ,(lambda (_buffer)
                                                             '((:command . "cat")))))
                               :no-focus t
                               :new-session t)))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (when (buffer-live-p test-buffer)
        (kill-buffer test-buffer)))))

(ert-deftest agent-shell--start-never-recenters-point-test ()
  "A shell scrolls just enough to keep point visible.
Emacs never recenters for values above 100."
  (should (> (agent-shell-tests--started-scroll-conservatively) 100)))

(ert-deftest agent-shell--start-keeps-mode-hook-scroll-conservatively-test ()
  "A value set from `agent-shell-mode-hook' wins."
  (should (= (agent-shell-tests--started-scroll-conservatively
              :mode-hook (lambda ()
                           (setq-local scroll-conservatively 7)))
             7)))

(ert-deftest agent-shell-viewport-view-mode-never-recenters-point-test ()
  "The viewport scrolls just enough to keep point visible.
Emacs never recenters for values above 100."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
      (agent-shell-viewport-view-mode)
      (should (> scroll-conservatively 100)))))

(ert-deftest agent-shell--start-snapshots-dynamic-session-strategy ()
  "Starting a shell should localize the effective session strategy."
  (let ((test-buffer nil)
        (shell-buffer nil)
        (fake-process (start-process "fake-agent" nil "cat"))
        (config (list (cons :buffer-name "test-agent")
                      (cons :client-maker
                            (lambda (_buf)
                              (list (cons :command "cat")))))))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _args)
                     (setq test-buffer (get-buffer-create "*test-agent-shell*"))
                     (with-current-buffer test-buffer
                       (setq major-mode 'agent-shell-mode))
                     test-buffer))
                  ((symbol-function 'shell-maker--process) (lambda () fake-process))
                  ((symbol-function 'agent-shell--finish-output) #'ignore)
                  ((symbol-function 'agent-shell--handle) #'ignore)
                  (agent-shell-file-completion-enabled nil))
          (let ((agent-shell-session-strategy 'latest))
            (let ((agent-shell-session-strategy 'prompt))
              (setq shell-buffer (agent-shell--start :config config
                                                    :no-focus t
                                                    :new-session t))))
          (should (local-variable-p 'agent-shell-session-strategy shell-buffer))
          (should (eq (buffer-local-value 'agent-shell-session-strategy shell-buffer)
                      'prompt))
          ;; Startup also routes dropped files to the shell.
          (should (rassq 'agent-shell--dnd-handle-file-url
                         (buffer-local-value 'dnd-protocol-alist shell-buffer))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (when (and shell-buffer (buffer-live-p shell-buffer))
        (kill-buffer shell-buffer))
      (when (and test-buffer (buffer-live-p test-buffer))
        (kill-buffer test-buffer)))))

(ert-deftest agent-shell--start-function-strategy-kills-shell-on-cancel ()
  "Cancelling a function strategy's session selection should kill the shell."
  (let ((test-buffer nil)
        (fake-process (start-process "fake-agent" nil "cat"))
        (config (list (cons :buffer-name "test-agent")
                      (cons :client-maker
                            (lambda (_buf)
                              (list (cons :command "cat")))))))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _args)
                     (setq test-buffer (get-buffer-create "*test-agent-shell*"))
                     (with-current-buffer test-buffer
                       (setq major-mode 'agent-shell-mode))
                     test-buffer))
                  ((symbol-function 'shell-maker--process) (lambda () fake-process))
                  ((symbol-function 'agent-shell--finish-output) #'ignore)
                  ((symbol-function 'agent-shell--handle) #'ignore)
                  (agent-shell-file-completion-enabled nil))
          (let* ((agent-shell-session-strategy (lambda (_context) 'prompt))
                 (shell-buffer (agent-shell--start :config config
                                                   :no-focus t
                                                   :new-session t)))
            (with-current-buffer shell-buffer
              (agent-shell--emit-event :event 'session-selection-cancelled))
            (should-not (buffer-live-p shell-buffer))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (when (and test-buffer (buffer-live-p test-buffer))
        (kill-buffer test-buffer)))))

(ert-deftest agent-shell--list-sessions-fetches-all-pages-test ()
  "Test `agent-shell--list-sessions' follows cursors through empty pages."
  (let ((agent-shell-session-list-page-limit nil)
        failure
        requests
        sessions)
    (cl-letf (((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (let* ((request (plist-get args :request))
                        (cursor (map-nested-elt request '(:params cursor))))
                   (push request requests)
                   (funcall
                    (plist-get args :on-success)
                    (cond
                     ((not cursor)
                      '((sessions . []) (nextCursor . "page-2")))
                     ((equal cursor "page-2")
                      '((sessions . [((sessionId . "session-1"))])
                        (nextCursor . "page-3")))
                     ((equal cursor "page-3")
                      '((sessions . [((sessionId . "session-2"))])))
                     (t (error "Unexpected cursor: %s" cursor))))))))
      (agent-shell--list-sessions
       :state '((:client . test-client))
       :cwd "/tmp"
       :buffer (current-buffer)
       :on-success (lambda (result) (setq sessions result))
       :on-failure (lambda (&rest args) (setq failure args))))
    (setq requests (nreverse requests))
    (should-not failure)
    (should (equal (mapcar (lambda (request)
                             (map-nested-elt request '(:params cursor)))
                           requests)
                   '(nil "page-2" "page-3")))
    (should (seq-every-p (lambda (request)
                           (equal (map-nested-elt request '(:params cwd)) "/tmp"))
                         requests))
    (should (equal (mapcar (lambda (session)
                             (map-elt session 'sessionId))
                           sessions)
                   '("session-1" "session-2")))))

(ert-deftest agent-shell--list-sessions-respects-page-limit-test ()
  "Test `agent-shell--list-sessions' stops silently at the page limit."
  (let ((agent-shell-session-list-page-limit 2)
        failure
        requests
        sessions)
    (cl-letf (((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (let* ((request (plist-get args :request))
                        (cursor (map-nested-elt request '(:params cursor))))
                   (push request requests)
                   (funcall
                    (plist-get args :on-success)
                    (if cursor
                        '((sessions . []) (nextCursor . "page-3"))
                      '((sessions . [((sessionId . "session-1"))])
                        (nextCursor . "page-2"))))))))
      (agent-shell--list-sessions
       :state '((:client . test-client))
       :cwd "/tmp"
       :buffer (current-buffer)
       :on-success (lambda (result) (setq sessions result))
       :on-failure (lambda (&rest args) (setq failure args))))
    (should-not failure)
    (should (equal (mapcar (lambda (request)
                             (map-nested-elt request '(:params cursor)))
                           (nreverse requests))
                   '(nil "page-2")))
    (should (equal (mapcar (lambda (session)
                             (map-elt session 'sessionId))
                           sessions)
                   '("session-1")))))

(ert-deftest agent-shell--list-sessions-rejects-invalid-page-limit-test ()
  "Test `agent-shell--list-sessions' rejects invalid page limits."
  (dolist (page-limit '(0 -1 1.5 "2"))
    (let ((agent-shell-session-list-page-limit page-limit)
          request-sent)
      (cl-letf (((symbol-function 'agent-shell--send-request)
                 (lambda (&rest _args) (setq request-sent t))))
        (should-error
         (agent-shell--list-sessions
          :state '((:client . test-client))
          :cwd "/tmp"
          :buffer (current-buffer)
          :on-success #'ignore
          :on-failure #'ignore)
         :type 'user-error))
      (should-not request-sent))))

(ert-deftest agent-shell--list-sessions-rejects-repeated-cursor-test ()
  "Test `agent-shell--list-sessions' stops when an agent repeats a cursor."
  (let ((request-count 0)
        failure
        sessions)
    (cl-letf (((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq request-count (1+ request-count))
                 (funcall (plist-get args :on-success)
                          '((sessions . []) (nextCursor . "same-cursor"))))))
      (agent-shell--list-sessions
       :state '((:client . test-client))
       :cwd "/tmp"
       :buffer (current-buffer)
       :on-success (lambda (result) (setq sessions result))
       :on-failure (lambda (&rest args) (setq failure args))))
    (should (= request-count 2))
    (should-not sessions)
    (should (equal (map-nested-elt (car failure) '(message))
                   "Agent repeated a session/list cursor"))))

(ert-deftest agent-shell--resume-failure-message-test ()
  "Test the resume failure message includes the agent's reason when given."
  (should (equal (agent-shell--resume-failure-message :session-id "abc"
                                                      :reason "Session not found")
                 "Couldn't resume session abc: Session not found"))
  (should (equal (agent-shell--resume-failure-message :session-id "abc")
                 "Couldn't resume session abc")))

(ert-deftest agent-shell--initiate-session-resume-by-id-failure-test ()
  "Test a failed resume marks the shell failed instead of offering another session."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-resume-failure-test*"))
        (fragments nil)
        (shutdown nil)
        (kill-ring nil)
        (agent-shell-session-strategy 'prompt))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buffer))
          (map-put! agent-shell--state :resume-session-id "abc")
          (map-put! agent-shell--state :supports-session-resume t)
          (insert "Welcome\n")
          (let ((prompt-start (point-marker)))
            (insert (propertize "Claude> " 'field 'prompt))
            (setq-local comint-last-prompt (cons prompt-start (point-marker))))
          (insert "typed early")
          (cl-letf (((symbol-function 'agent-shell--update-fragment)
                     (lambda (&rest args)
                       (push (cons (plist-get args :block-id) (plist-get args :body))
                             fragments)))
                    ((symbol-function 'agent-shell--shutdown)
                     (lambda () (setq shutdown t)))
                    ((symbol-function 'agent-shell--initiate-session-list-and-load)
                     (lambda (&rest _) (error "Should not fall back")))
                    ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                    ((symbol-function 'agent-shell--resolve-path) #'identity)
                    ((symbol-function 'agent-shell--mcp-servers) (lambda () []))
                    ((symbol-function 'acp-send-request)
                     (lambda (&rest args)
                       (funcall (plist-get args :on-failure)
                                '((code . -32603) (message . "Session not found"))
                                nil))))
            (agent-shell--initiate-session-resume-by-id
             :session-id "abc"
             :on-session-init #'ignore))
          (should (eq (agent-shell-status) 'failed))
          (should shutdown)
          (should (string-match-p
                   (regexp-quote "Couldn't resume session abc: Session not found")
                   (or (map-elt fragments "failed") "")))
          (should (equal (buffer-string) "Welcome\n"))
          (should buffer-read-only)
          (should (equal (substring-no-properties (car kill-ring)) "typed early"))
          (should (equal (cadr (should-error (agent-shell--user-error-if-failed)
                                             :type 'user-error))
                         "Couldn't resume session abc: Session not found.  \
Try M-x agent-shell-reload, or M-x agent-shell-restart for a new session")))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--initiate-handshake-failure-test ()
  "Test a failed initialize leaves the shell failed, without a prompt.

With no session to retry, only `agent-shell-restart' is offered."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-handshake-failure-test*"))
        (fragments nil)
        (reported nil)
        (shutdown nil))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buffer))
          (insert "Welcome\n")
          (let ((prompt-start (point-marker)))
            (insert (propertize "Claude> " 'field 'prompt))
            (setq-local comint-last-prompt (cons prompt-start (point-marker))))
          (cl-letf (((symbol-function 'agent-shell--update-fragment)
                     (lambda (&rest args)
                       (push (cons (plist-get args :block-id) (plist-get args :body))
                             fragments)))
                    ((symbol-function 'agent-shell--make-error-handler)
                     (lambda (&rest _)
                       (lambda (acp-error _raw-message) (setq reported acp-error))))
                    ((symbol-function 'agent-shell--shutdown)
                     (lambda () (setq shutdown t)))
                    ((symbol-function 'agent-shell--send-request)
                     (lambda (&rest args)
                       (funcall (plist-get args :on-failure)
                                '((code . -32603) (message . "Unsupported protocol version"))
                                nil))))
            (agent-shell--initiate-handshake :shell-buffer shell-buffer
                                             :on-initiated #'ignore))
          (should (equal (map-elt reported 'message) "Unsupported protocol version"))
          (should (eq (agent-shell-status) 'failed))
          (should (equal (map-elt agent-shell--state :failure)
                         "Couldn't initialize agent: Unsupported protocol version"))
          (should shutdown)
          (should (equal (buffer-string) "Welcome\n"))
          (should buffer-read-only)
          (should-not (string-match-p "agent-shell-reload"
                                      (or (map-elt fragments "failed") "")))
          (should (equal (cadr (should-error (agent-shell--user-error-if-failed)
                                             :type 'user-error))
                         "Couldn't initialize agent: Unsupported protocol version.  \
Try M-x agent-shell-restart for a new session")))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-failed-guards-test ()
  "Test a failed shell refuses submitting and inserting."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-failed-guards-test*")))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buffer))
          (map-put! agent-shell--state :resume-session-id "abc")
          (map-put! agent-shell--state :failure "Couldn't resume session abc")
          (should (eq (agent-shell-status) 'failed))
          (should-error (agent-shell-submit) :type 'user-error)
          (should (string-prefix-p "Couldn't resume session abc"
                                   (cadr (should-error (agent-shell-interrupt)
                                                       :type 'user-error))))
          (should-error (agent-shell--insert-to-shell-buffer :shell-buffer shell-buffer
                                                             :text "hello")
                        :type 'user-error))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-reload-retries-failed-resume-test ()
  "Test reloading a shell that couldn't resume retries its session."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-reload-retry-test*"))
        (restarted-with nil))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buffer))
          (map-put! agent-shell--state :resume-session-id "abc")
          (map-put! agent-shell--state :failure "Couldn't resume session abc")
          (cl-letf (((symbol-function 'agent-shell--current-shell)
                     (lambda () shell-buffer))
                    ((symbol-function 'agent-shell-restart)
                     (lambda (&rest args) (setq restarted-with args))))
            (agent-shell-reload))
          (should (equal restarted-with '(:session-id "abc"))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--initiate-session-fork-by-id-restore-history-test ()
  "Test forking loads the fork only when that restores its history.

A forked session is active as soon as the agent responds, so a
follow-up session/load is only sent when
`agent-shell-session-fork-restore-history' is non-nil and the
restore verbosity replays history.  session/resume is never sent.
A failed load stays on the fork."
  (dolist (case '(((:restore-history . nil)
                   (:verbosity . full)
                   (:load-succeeds . t)
                   (:methods . ("session/fork")))
                  ((:restore-history . t)
                   (:verbosity . minimal)
                   (:load-succeeds . t)
                   (:methods . ("session/fork")))
                  ((:restore-history . t)
                   (:verbosity . full)
                   (:load-succeeds . t)
                   (:methods . ("session/fork" "session/load")))
                  ((:restore-history . t)
                   (:verbosity . full)
                   (:load-succeeds . nil)
                   (:methods . ("session/fork" "session/load")))))
    (with-temp-buffer
      (let ((agent-shell-session-fork-restore-history (map-elt case :restore-history))
            (agent-shell-session-restore-verbosity (map-elt case :verbosity))
            (methods '())
            (session-init-called nil)
            (list-and-load-called nil)
            (forked-transcript nil))
        (setq-local agent-shell--state
                    (list (cons :buffer (current-buffer))
                          (cons :client 'test-client)
                          (cons :supports-session-load t)
                          (cons :supports-session-resume t)
                          (cons :pending-restore nil)))
        (cl-letf (((symbol-function 'agent-shell--state)
                   (lambda () agent-shell--state))
                  ((symbol-function 'agent-shell--update-bootstrapping-fragment)
                   #'ignore)
                  ((symbol-function 'agent-shell--emit-event) #'ignore)
                  ((symbol-function 'agent-shell--set-session-from-response) #'ignore)
                  ((symbol-function 'agent-shell--render-pending-restore) #'ignore)
                  ((symbol-function 'agent-shell--fork-transcript)
                   (lambda (&rest args)
                     (setq forked-transcript (plist-get args :session-id))))
                  ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                  ((symbol-function 'agent-shell--mcp-servers) (lambda () []))
                  ((symbol-function 'agent-shell--finalize-session-init)
                   (lambda (&rest args)
                     (funcall (plist-get args :on-session-init))))
                  ((symbol-function 'agent-shell--initiate-session-list-and-load)
                   (lambda (&rest _args) (setq list-and-load-called t)))
                  ((symbol-function 'agent-shell--send-request)
                   (lambda (&rest args)
                     (let ((method (map-elt (plist-get args :request) :method)))
                       (push method methods)
                       (if (or (equal method "session/fork")
                               (map-elt case :load-succeeds))
                           (funcall (plist-get args :on-success)
                                    '((sessionId . "forked-id")))
                         (funcall (plist-get args :on-failure) nil nil))))))
          (let ((inhibit-message t))
            (agent-shell--initiate-session-fork-by-id
             :session-id "parent-id"
             :shell-buffer (current-buffer)
             :on-session-init (lambda () (setq session-init-called t))))
          (should (equal (nreverse methods) (map-elt case :methods)))
          (should session-init-called)
          (should (equal forked-transcript "parent-id"))
          (should-not list-and-load-called))))))

(ert-deftest agent-shell--initiate-session-list-and-load-failure-test ()
  "Test failing to load the picked session fails the shell.

It doesn't fall back to a new session, and records the session so
`agent-shell-reload' can retry it."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((agent-shell-session-strategy 'latest)
          (failed-with nil))
      (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
      (map-put! agent-shell--state :client 'test-client)
      (map-put! agent-shell--state :supports-session-list t)
      (map-put! agent-shell--state :supports-session-load t)
      (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
                ((symbol-function 'agent-shell--update-header-and-mode-line) #'ignore)
                ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path) #'identity)
                ((symbol-function 'agent-shell--mcp-servers) (lambda () []))
                ((symbol-function 'agent-shell--initiate-new-session)
                 (lambda (&rest _) (error "Should not start a new session")))
                ((symbol-function 'agent-shell--fail-shell)
                 (lambda (failure) (setq failed-with failure)))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (pcase (map-elt (plist-get args :request) :method)
                     ("session/list"
                      (funcall (plist-get args :on-success)
                               '((sessions . [((sessionId . "session-123")
                                               (cwd . "/tmp"))]))))
                     ("session/load"
                      (funcall (plist-get args :on-failure)
                               '((code . -32603) (message . "Resource not found"))
                               nil))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda () (error "Should not init a session"))))
      (should (equal failed-with "Couldn't resume session session-123: Resource not found"))
      (should (equal (map-elt agent-shell--state :resume-session-id) "session-123")))))

(ert-deftest agent-shell--initiate-session-prefers-list-and-load-when-supported ()
  "Test `agent-shell--initiate-session' prefers session/list + session/load."
  (with-temp-buffer
    (let* ((agent-shell-session-strategy 'latest)
           (requests '())
           (session-init-called nil)
           ;; Build the state with `list'/`cons' (not backquote) so the
           ;; alist cells are fresh and `map-put!' can mutate in place.
           ;; Literal cells from a backquoted template signal
           ;; `map-not-inplace' on the first put.  `:pending-restore'
           ;; must be present (initialized to nil) because
           ;; `agent-shell--initiate-session-list-and-load' calls
           ;; `map-put!' on it after a successful list response.
           (state (list (cons :buffer (current-buffer))
                        (cons :client 'test-client)
                        (cons :session (list (cons :id nil)
                                             (cons :mode-id nil)
                                             (cons :modes nil)))
                        (cons :supports-session-list t)
                        (cons :supports-session-load t)
                        (cons :pending-restore nil)
                        (cons :active-requests nil)
                        (cons :event-subscriptions nil))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 (lambda () nil))
                ((symbol-function 'agent-shell-cwd)
                 (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers)
                 (lambda () []))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (push args requests)
                   (let* ((request (plist-get args :request))
                          (method (map-elt request :method)))
                     (pcase method
                       ("session/list"
                        (funcall
                         (plist-get args :on-success)
                         (if (map-nested-elt request '(:params cursor))
                             '((sessions . [((sessionId . "session-123")
                                             (cwd . "/tmp")
                                             (title . "Recent session"))]))
                           '((sessions . []) (nextCursor . "next-page")))))
                       ("session/load"
                        (funcall (plist-get args :on-success)
                                 '((modes (currentModeId . "default")
                                          (availableModes . [((id . "default")
                                                              (name . "Default")
                                                              (description . "Default mode"))]))
                                   (models (currentModelId . "gpt-5")
                                           (availableModels . [((modelId . "gpt-5")
                                                                (name . "GPT-5")
                                                                (description . "Test model"))])))))
                       (_ (error "Unexpected method: %s" method)))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (setq session-init-called t)))
        (let ((ordered-requests (nreverse requests)))
          (should (equal (mapcar (lambda (req)
                                   (map-elt (plist-get req :request) :method))
                                 ordered-requests)
                         '("session/list" "session/list" "session/load")))
          (should-not (map-nested-elt (plist-get (nth 0 ordered-requests) :request)
                                      '(:params cursor)))
          (should (equal (map-nested-elt (plist-get (nth 1 ordered-requests) :request)
                                         '(:params cursor))
                         "next-page"))
          (let* ((load-request (plist-get (nth 2 ordered-requests) :request))
                 (load-params (map-elt load-request :params)))
            (should (equal (map-elt load-params 'sessionId) "session-123"))
            (should (equal (map-elt load-params 'cwd) "/tmp"))))
        (should session-init-called)
        (should (equal (map-nested-elt agent-shell--state '(:session :id)) "session-123"))))))

(ert-deftest agent-shell--initiate-session-function-strategy-loads-chosen-id ()
  "Test a function `agent-shell-session-strategy' loads the session it names."
  (with-temp-buffer
    (let* ((received nil)
           (agent-shell-session-strategy
            (lambda (context)
              (setq received (map-elt context :sessions))
              '(session-id . "hidden-id")))
           (requests '())
           (session-init-called nil)
           (state (list (cons :buffer (current-buffer))
                        (cons :client 'test-client)
                        (cons :session (list (cons :id nil)
                                             (cons :mode-id nil)
                                             (cons :modes nil)))
                        (cons :supports-session-list t)
                        (cons :supports-session-load t)
                        (cons :pending-restore nil)
                        (cons :active-requests nil)
                        (cons :event-subscriptions nil))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 (lambda () nil))
                ((symbol-function 'agent-shell-cwd)
                 (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers)
                 (lambda () []))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (push args requests)
                   (pcase (map-elt (plist-get args :request) :method)
                     ("session/list"
                      (funcall (plist-get args :on-success)
                               '((sessions . [((sessionId . "listed-id")
                                               (cwd . "/tmp")
                                               (title . "Listed session"))]))))
                     ("session/load"
                      (funcall (plist-get args :on-success) nil))
                     (method (error "Unexpected method: %s" method))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (setq session-init-called t)))
        (should (equal (mapcar (lambda (session) (map-elt session 'sessionId))
                               received)
                       '("listed-id")))
        (let ((load-request (plist-get (car requests) :request)))
          (should (equal (map-elt load-request :method) "session/load"))
          (should (equal (map-nested-elt load-request '(:params sessionId))
                         "hidden-id")))
        (should session-init-called)))))

(ert-deftest agent-shell--initiate-session-falls-back-to-new-on-list-failure ()
  "Test `agent-shell--initiate-session' falls back to session/new on list failure."
  (with-temp-buffer
    (let* ((agent-shell-session-strategy 'latest)
           (requests '())
           (session-init-called nil)
           (state `((:buffer . ,(current-buffer))
                    (:client . test-client)
                    (:session . ((:id . nil)
                                 (:mode-id . nil)
                                 (:modes . nil)))
                    (:supports-session-list . t)
                    (:supports-session-load . t)
                    (:active-requests)
                    (:event-subscriptions . nil))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 (lambda () nil))
                ((symbol-function 'agent-shell-cwd)
                 (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers)
                 (lambda () []))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (push args requests)
                   (let* ((request (plist-get args :request))
                          (method (map-elt request :method)))
                     (pcase method
                       ("session/list"
                        (funcall (plist-get args :on-failure)
                                 '((code . -32601)
                                   (message . "Method not found"))
                                 nil))
                       ("session/new"
                        (funcall (plist-get args :on-success)
                                 '((sessionId . "new-session-456"))))
                       (_ (error "Unexpected method: %s" method)))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (setq session-init-called t)))
        (let ((ordered-requests (nreverse requests)))
          (should (equal (mapcar (lambda (req)
                                   (map-elt (plist-get req :request) :method))
                                 ordered-requests)
                         '("session/list" "session/new"))))
        (should session-init-called)
        (should (equal (map-nested-elt agent-shell--state '(:session :id)) "new-session-456"))))))

(ert-deftest agent-shell--format-session-date-test ()
  "Test `agent-shell--format-session-date' humanizes timestamps."
  ;; Pin timezone to UTC and the current time so assertions are deterministic.
  (let ((orig-tz (getenv "TZ"))
        (now (date-to-time "2026-06-15T12:00:00Z")))
    (unwind-protect
        (cl-letf (((symbol-function 'current-time) (lambda () now)))
          (set-time-zone-rule "UTC")
          ;; Today
          (should (equal (agent-shell--format-session-date "2026-06-15T10:30:00Z")
                         "Today, 10:30"))
          ;; Yesterday
          (should (equal (agent-shell--format-session-date "2026-06-14T15:45:00Z")
                         "Yesterday, 15:45"))
          ;; Same year, older
          (should (equal (agent-shell--format-session-date "2026-01-05T09:00:00Z")
                         "Jan 05, 09:00"))
          ;; Different year
          (should (equal (agent-shell--format-session-date "2025-06-15T12:00:00Z")
                         "Jun 15, 2025"))
          ;; Invalid input falls back gracefully
          (should (equal (agent-shell--format-session-date "not-a-date")
                         "not-a-date")))
      (set-time-zone-rule orig-tz))))

(ert-deftest agent-shell--prompt-select-session-test ()
  "Test `agent-shell--prompt-select-session' choices."
  (let* ((noninteractive t)
         (session-a '((sessionId . "session-1")
                      (title . "First")
                      (cwd . "/home/user/project-a")
                      (updatedAt . "2026-01-19T14:00:00Z")))
         (session-b '((sessionId . "session-2")
                      (title . "Second")
                      (cwd . "/home/user/project-b")
                      (updatedAt . "2026-01-20T16:00:00Z")))
         (sessions (list session-a session-b)))
    ;; noninteractive falls back to (car acp-sessions)
    (should (equal (agent-shell--prompt-select-session sessions)
                   session-a))))

(ert-deftest agent-shell--prompt-select-session-nil-sessions-test ()
  "Test `agent-shell--prompt-select-session' returns nil for empty sessions."
  (cl-letf (((symbol-function 'agent-shell-buffers)
             (lambda () nil)))
    (should-not (agent-shell--prompt-select-session nil))))

(ert-deftest agent-shell--apply-session-choices-test ()
  "Test `agent-shell--apply-session-choices'."
  (let ((choices '(("New shell" . :new-shell)
                   ("New Downloads shell" . :downloads-shell)
                   ("New temp shell" . :temp-shell))))
    ;; nil passes choices through unchanged.
    (let ((agent-shell-session-choices-function nil))
      (should (equal (agent-shell--apply-session-choices choices) choices)))
    ;; A filtering function returns the surviving subset.
    (let ((agent-shell-session-choices-function
           (lambda (candidates)
             (seq-remove (lambda (choice) (eq (cdr choice) :temp-shell))
                         candidates))))
      (should (equal (agent-shell--apply-session-choices choices)
                     '(("New shell" . :new-shell)
                       ("New Downloads shell" . :downloads-shell)))))
    ;; Relabeling a choice (same token, new label) is allowed.
    (let ((agent-shell-session-choices-function
           (lambda (candidates)
             (mapcar (lambda (choice)
                       (if (eq (cdr choice) :new-shell)
                           (cons "Start fresh" :new-shell)
                         choice))
                     candidates))))
      (should (equal (agent-shell--apply-session-choices choices)
                     '(("Start fresh" . :new-shell)
                       ("New Downloads shell" . :downloads-shell)
                       ("New temp shell" . :temp-shell)))))
    ;; A non-list return signals an error.
    (let ((agent-shell-session-choices-function (lambda (_candidates) "nope")))
      (should-error (agent-shell--apply-session-choices choices) :type 'user-error))
    ;; An empty return signals an error.
    (let ((agent-shell-session-choices-function (lambda (_candidates) nil)))
      (should-error (agent-shell--apply-session-choices choices) :type 'user-error))
    ;; A choice that was not offered signals an error.
    (let ((agent-shell-session-choices-function (lambda (_candidates) '(("Bogus" . :bogus)))))
      (should-error (agent-shell--apply-session-choices choices) :type 'user-error))))

(ert-deftest agent-shell--filter-notice-test ()
  "Test `agent-shell--filter-notice'."
  ;; nil displays notices unchanged, ending in a newline.
  (let ((agent-shell-notice-filter-function nil))
    (should (equal (agent-shell--filter-notice
                    :text "[idle-compaction] disarmed: prompt\n")
                   "[idle-compaction] disarmed: prompt\n"))
    (should (equal (agent-shell--filter-notice :text "Rate limited")
                   "Rate limited\n")))
  ;; The filter sees the text without its trailing newline.
  (let* ((seen nil)
         (agent-shell-notice-filter-function
          (lambda (notice)
            (setq seen (map-elt notice :text)))))
    (agent-shell--filter-notice :text "[idle-compaction] armed\n")
    (should (equal seen "[idle-compaction] armed")))
  ;; Returning nil drops the notice.
  (let ((agent-shell-notice-filter-function
         (lambda (notice)
           (unless (string-prefix-p "[idle-compaction]" (map-elt notice :text))
             (map-elt notice :text)))))
    (should-not (agent-shell--filter-notice
                 :text "[idle-compaction] disarmed: prompt\n"))
    (should (equal (agent-shell--filter-notice :text "Rate limited\n")
                   "Rate limited\n")))
  ;; Returning a string transforms the notice.
  (let ((agent-shell-notice-filter-function
         (lambda (notice)
           (upcase (map-elt notice :text)))))
    (should (equal (agent-shell--filter-notice
                    :text "[idle-compaction] disarmed: prompt\n")
                   "[IDLE-COMPACTION] DISARMED: PROMPT\n")))
  ;; Returning a non-string displays the notice unfiltered.
  (let ((agent-shell-notice-filter-function (lambda (_notice) 'nope))
        (inhibit-message t))
    (should (equal (agent-shell--filter-notice
                    :text "[idle-compaction] disarmed: prompt\n")
                   "[idle-compaction] disarmed: prompt\n")))
  ;; A signalling filter displays the notice unfiltered.
  (let ((agent-shell-notice-filter-function (lambda (_notice) (error "Boom")))
        (debug-on-error nil)
        (inhibit-message t))
    (should (equal (agent-shell--filter-notice
                    :text "[idle-compaction] disarmed: prompt\n")
                   "[idle-compaction] disarmed: prompt\n"))))

(ert-deftest agent-shell--prompt-select-session-new-shell-test ()
  "Test `agent-shell--prompt-select-session' returns nil for the new-shell choice."
  (let ((noninteractive nil)
        (other-buffer (get-buffer-create "*other-agent-shell*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list other-buffer)))
                  ((symbol-function 'agent-shell--emit-event) #'ignore)
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) "New shell")))
          (should-not (agent-shell--prompt-select-session nil)))
      (kill-buffer other-buffer))))

(ert-deftest agent-shell--prompt-select-session-single-choice-test ()
  "Test `agent-shell--prompt-select-session' skips the prompt for a lone choice."
  (let ((noninteractive nil)
        (other-buffer (get-buffer-create "*other-agent-shell*"))
        (agent-shell-session-choices-function
         (lambda (choices)
           (seq-filter (lambda (choice) (eq (cdr choice) :new-shell)) choices))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list other-buffer)))
                  ((symbol-function 'agent-shell--emit-event) #'ignore)
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (error "Should not have prompted"))))
          (should-not (agent-shell--prompt-select-session nil)))
      (kill-buffer other-buffer))))

(ert-deftest agent-shell--validate-session-strategy-test ()
  "Test `agent-shell--validate-session-strategy' against every input.
It accepts the supported values and rejects `new-deferred' along with
other unknown ones."
  (should-not (agent-shell--validate-session-strategy 'new))
  (should-not (agent-shell--validate-session-strategy 'latest))
  (should-not (agent-shell--validate-session-strategy 'prompt))
  (should-error (agent-shell--validate-session-strategy 'new-deferred)
                :type 'user-error)
  (should-not (agent-shell--validate-session-strategy (lambda (_context) 'new)))
  (should-error (agent-shell--validate-session-strategy 'bogus)
                :type 'user-error))

(ert-deftest agent-shell--select-session-via-function-test ()
  "Test `agent-shell--select-session-via-function' maps each return value."
  (let* ((noninteractive t)
         (session-a '((sessionId . "session-1") (title . "First")))
         (session-b '((sessionId . "session-2") (title . "Second")))
         (sessions (list session-a session-b))
         (received nil))
    ;; The function receives the sessions in its context.
    (let ((agent-shell-session-strategy
           (lambda (context) (setq received context) 'new)))
      (should-not (agent-shell--select-session-via-function :acp-sessions sessions))
      (should (equal received (list (cons :sessions sessions)))))
    (dolist (case `((latest . ,session-a)
                    ;; noninteractive prompt falls back to the first session.
                    (prompt . ,session-a)
                    ((session-id . "session-2") . ,session-b)
                    ;; Unlisted sessions resume by ID alone.
                    ((session-id . "hidden") . ((sessionId . "hidden")))))
      (let ((agent-shell-session-strategy (lambda (_context) (car case))))
        (should (equal (agent-shell--select-session-via-function :acp-sessions sessions)
                       (cdr case)))))
    (dolist (result '(nil bogus "session-1" (session-id . nil) (unknown . "x")))
      (let ((agent-shell-session-strategy (lambda (_context) result)))
        (should-error (agent-shell--select-session-via-function :acp-sessions sessions)
                      :type 'user-error)))))

(ert-deftest agent-shell--initiate-session-strategy-new-skips-list-load ()
  "Test `agent-shell--initiate-session' skips list/load when strategy is `new'."
  (with-temp-buffer
    (let* ((agent-shell-session-strategy 'new)
           (requests '())
           (session-init-called nil)
           (state `((:buffer . ,(current-buffer))
                    (:client . test-client)
                    (:session . ((:id . nil)
                                 (:mode-id . nil)
                                 (:modes . nil)))
                    (:supports-session-list . t)
                    (:supports-session-load . t)
                    (:active-requests)
                    (:event-subscriptions . nil))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 (lambda () nil))
                ((symbol-function 'agent-shell-cwd)
                 (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers)
                 (lambda () []))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (push args requests)
                   (let* ((request (plist-get args :request))
                          (method (map-elt request :method)))
                     (pcase method
                       ("session/new"
                        (funcall (plist-get args :on-success)
                                 '((sessionId . "new-session-789"))))
                       (_ (error "Unexpected method: %s" method)))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (setq session-init-called t)))
        (let ((ordered-requests (nreverse requests)))
          (should (equal (mapcar (lambda (req)
                                   (map-elt (plist-get req :request) :method))
                                 ordered-requests)
                         '("session/new"))))
        (should session-init-called)
        (should (equal (map-nested-elt agent-shell--state '(:session :id)) "new-session-789"))))))

(ert-deftest agent-shell--handle-finishes-init-when-restore-render-fails ()
  "Test a failure rendering a `session/load' replay still finishes init.

The replay renders from the load's success handler, whose errors the
ACP client only logs.  If one escaped, the shell would never stop its
busy indicator or emit `prompt-ready'.  It is reported in the shell
instead."
  (let* ((shell-buffer (generate-new-buffer " *agent-shell-restore-error-test*"))
         (heartbeat (agent-shell-heartbeat-make :on-heartbeat #'ignore))
         (events nil)
         (fragments nil)
         ;; ERT binds `debug-on-error', under which the error is
         ;; signaled for the debugger to catch.
         (debug-on-error nil)
         (agent-shell-session-restore-verbosity 'first-last))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq major-mode 'agent-shell-mode)
          ;; Built with `list'/`cons' so `map-put!' can mutate in place.
          (setq-local agent-shell--state
                      (list (cons :buffer shell-buffer)
                            (cons :client (list (cons :request-handlers '(ignore))
                                                (cons :notification-handlers '(ignore))
                                                (cons :error-handlers '(ignore))))
                            (cons :initialized t)
                            (cons :request-count 0)
                            (cons :last-activity-time nil)
                            (cons :heartbeat heartbeat)
                            (cons :session (list (cons :id nil)
                                                 (cons :mode-id nil)
                                                 (cons :modes nil)))
                            (cons :resume-session-id "session-123")
                            (cons :supports-session-load t)
                            (cons :pending-restore (agent-shell--make-pending-restore))
                            (cons :active-requests nil)
                            (cons :last-entry-type nil)
                            (cons :event-subscriptions nil)))
          (agent-shell-subscribe-to
           :shell-buffer shell-buffer
           :on-event (lambda (event)
                       (push (map-elt event :event) events)))
          (agent-shell-heartbeat-start :heartbeat heartbeat)
          (cl-letf (((symbol-function 'agent-shell--update-fragment)
                     (lambda (&rest args)
                       (push (cons (plist-get args :block-id) (plist-get args :body))
                             fragments)))
                    ((symbol-function 'agent-shell--update-header-and-mode-line)
                     #'ignore)
                    ((symbol-function 'agent-shell--finish-output) #'ignore)
                    ((symbol-function 'agent-shell-cwd) (lambda () "/tmp"))
                    ((symbol-function 'agent-shell--resolve-path) #'identity)
                    ((symbol-function 'agent-shell--mcp-servers) (lambda () []))
                    ((symbol-function 'agent-shell--replay-turn) #'ignore)
                    ;; Where the original failure surfaced: rendering a
                    ;; replayed table under a narrowing.
                    ((symbol-function 'agent-shell--render-deferred-markup)
                     (lambda () (signal 'args-out-of-range '(42160))))
                    ((symbol-function 'acp-send-request)
                     (lambda (&rest args)
                       (let ((method (map-elt (plist-get args :request) :method)))
                         (unless (equal method "session/load")
                           (error "Unexpected method: %s" method))
                         ;; The agent replays the conversation before it
                         ;; answers the request.
                         (agent-shell--on-notification
                          :state agent-shell--state
                          :acp-notification (agent-shell-tests--make-session-update
                                             "user_message_chunk" "Hello"))
                         (funcall (plist-get args :on-success)
                                  '((sessionId . "session-123")))))))
            (agent-shell--handle :shell-buffer shell-buffer))
          (should (eq (map-elt heartbeat :status) 'ended))
          (should (equal (map-nested-elt agent-shell--state '(:session :id)) "session-123"))
          (should (map-elt agent-shell--state :init-finished))
          (should-not (map-elt agent-shell--state :pending-restore))
          (should-not (map-elt agent-shell--state :active-requests))
          (should (equal (seq-filter (lambda (event)
                                       (memq event '(init-session session-restored
                                                                  prompt-ready init-finished)))
                                     (reverse events))
                         '(init-session session-restored prompt-ready init-finished)))
          (should (string-match-p
                   (regexp-quote "Warning: Couldn't render restored history: Args out of range: 42160")
                   (or (map-elt fragments "restore_failed") ""))))
      (agent-shell-heartbeat-stop :heartbeat heartbeat)
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--outgoing-request-decorator-reaches-client ()
  "Test that :outgoing-request-decorator from state reaches the ACP client."
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state
                               :agent-config nil
                               :buffer (current-buffer)
                               :client-maker (lambda (_buffer)
                                               (agent-shell--make-acp-client
                                                :command "cat"
                                                :context-buffer (current-buffer)))
                               :outgoing-request-decorator (lambda (acp-request)
                                                             (cons '(:decorated . t) acp-request)))))
      ;; setq-local needed for buffer-local-value in agent-shell--make-acp-client
      (setq-local agent-shell--state agent-shell--state)
      (let ((client (funcall (map-elt agent-shell--state :client-maker)
                             (current-buffer))))
        (should (equal (funcall (map-elt client :outgoing-request-decorator)
                                '((:method . "initialize")))
                       '((:decorated . t) (:method . "initialize"))))))))

(ert-deftest agent-shell--decorate-outgoing-request-test ()
  "Test hook decorators run in order, then the shell's decorator last.
A decorator returning nil or erroring leaves the request unchanged."
  (with-temp-buffer
    (let ((calls nil)
          (agent-shell-outgoing-request-decorator-functions nil))
      (setq-local agent-shell--state
                  (agent-shell--make-state
                   :agent-config nil
                   :buffer (current-buffer)
                   :outgoing-request-decorator
                   (lambda (acp-request)
                     (push 'single calls)
                     (should (map-elt acp-request :first))
                     (cons '(:single . t) acp-request))))
      (add-hook 'agent-shell-outgoing-request-decorator-functions
                (lambda (args)
                  (push 'first calls)
                  (should (eq (map-elt args :state) agent-shell--state))
                  (cons '(:first . t) (map-elt args :acp-request))))
      (add-hook 'agent-shell-outgoing-request-decorator-functions
                (lambda (_args)
                  (push 'nil-returning calls)
                  nil)
                90)
      ;; Buffer-local, with t running the global ones too.
      (add-hook 'agent-shell-outgoing-request-decorator-functions
                (lambda (_args)
                  (push 'erroring calls)
                  (error "Broken decorator"))
                95 t)
      (let ((inhibit-message t))
        (should (equal (agent-shell--decorate-outgoing-request
                        :shell-buffer (current-buffer)
                        :acp-request '((:method . "initialize")))
                       '((:single . t) (:first . t) (:method . "initialize")))))
      (should (equal (reverse calls) '(first nil-returning erroring single))))))

(ert-deftest agent-shell--decorate-outgoing-request-dead-buffer-test ()
  "Test a killed shell buffer leaves the request undecorated."
  (let ((buffer (generate-new-buffer " *dead-shell*"))
        (agent-shell-outgoing-request-decorator-functions
         (list (lambda (_args) '((:method . "decorated"))))))
    (kill-buffer buffer)
    (should (equal (agent-shell--decorate-outgoing-request
                    :shell-buffer buffer
                    :acp-request '((:method . "initialize")))
                   '((:method . "initialize"))))))

(ert-deftest agent-shell--outgoing-request-decorator-modifies-request ()
  "Test that :outgoing-request-decorator modifies the sent request."
  (with-temp-buffer
    (let* ((sent-json nil)
           (decorator (lambda (request)
                        (when (equal (map-elt request :method) "session/new")
                          (map-put! request :params
                                    (cons '(_meta . ((systemPrompt . ((append . "extra instructions")))))
                                          (map-elt request :params))))
                        request))
           (agent-shell--state (agent-shell--make-state
                                :agent-config nil
                                :buffer (current-buffer)
                                :client-maker (lambda (_buffer)
                                                (agent-shell--make-acp-client
                                                 :command "cat"
                                                 :context-buffer (current-buffer)))
                                :outgoing-request-decorator decorator)))
      (setq-local agent-shell--state agent-shell--state)
      (let ((client (funcall (map-elt agent-shell--state :client-maker)
                             (current-buffer))))
        ;; Give client a fake process so acp--request-sender proceeds
        (map-put! client :process (start-process "fake" nil "cat"))
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (_proc json)
                     (setq sent-json json))))
          (acp-send-request
           :client client
           :request (acp-make-session-new-request :cwd "/tmp")
           :on-success #'ignore))
        (delete-process (map-elt client :process))
        ;; Verify the decorator's modification is in the sent JSON
        (let ((parsed (json-parse-string (string-trim sent-json) :object-type 'alist)))
          (should (equal (map-nested-elt parsed '(params _meta systemPrompt append))
                         "extra instructions")))))))

(ert-deftest agent-shell--extract-tool-parameters-test ()
  "Test `agent-shell--extract-tool-parameters' function."
  ;; Test nil input
  (should (null (agent-shell--extract-tool-parameters nil)))

  ;; Test empty alist
  (should (null (agent-shell--extract-tool-parameters '())))

  ;; ACP rawInput may be a scalar, such as a patch string.
  (should (null (agent-shell--extract-tool-parameters
                 "*** Begin Patch\n*** Update File: example.el")))
  (should (null (agent-shell--extract-tool-parameters 42)))

  ;; Test with filePath parameter
  (should (equal (agent-shell--extract-tool-parameters
                  '((filePath . "/home/user/file.txt")))
                 "filePath: /home/user/file.txt"))

  ;; Test with multiple parameters
  (let ((result (agent-shell--extract-tool-parameters
                 '((filePath . "/home/user/file.txt")
                   (offset . 100)
                   (limit . 50)))))
    (should (string-match-p "filePath: /home/user/file.txt" result))
    (should (string-match-p "offset: 100" result))
    (should (string-match-p "limit: 50" result)))

  ;; Test that command and description are excluded
  (should (null (agent-shell--extract-tool-parameters
                 '((command . "ls -la")
                   (description . "List files")))))

  ;; Test that command/description are excluded but other params included
  (should (equal (agent-shell--extract-tool-parameters
                  '((command . "ls -la")
                    (description . "List files")
                    (workdir . "/tmp")))
                 "workdir: /tmp"))

  ;; Test with boolean value
  (should (equal (agent-shell--extract-tool-parameters
                  '((replaceAll . t)))
                 "replaceAll: true"))

  ;; Test with nil value (should be excluded)
  (should (null (agent-shell--extract-tool-parameters
                 '((filePath . nil)))))

  ;; Test with empty string (should be excluded)
  (should (null (agent-shell--extract-tool-parameters
                 '((pattern . "")))))

  ;; Test plan is excluded (shown separately)
  (should (null (agent-shell--extract-tool-parameters
                 '((plan . "Step 1: do something")))))

  ;; Ignore malformed entries without preventing valid parameters from rendering.
  (should (equal (agent-shell--extract-tool-parameters
                  '((filePath . "/home/user/file.txt") 42))
                 "filePath: /home/user/file.txt")))

(ert-deftest agent-shell--make-transcript-tool-call-entry-parameters-test ()
  "Test `agent-shell--make-transcript-tool-call-entry' with parameters."
  ;; Test basic entry without parameters
  (let ((entry (agent-shell--make-transcript-tool-call-entry
                :status "completed"
                :title "Read file"
                :kind "read"
                :output "file content here")))
    (should (string-match-p "### Tool Call \\[completed\\]: Read file" entry))
    (should (string-match-p "\\*\\*Tool:\\*\\* read" entry))
    (should (string-match-p "file content here" entry))
    (should-not (string-match-p "\\*\\*Parameters:\\*\\*" entry)))

  ;; Test entry with parameters
  (let ((entry (agent-shell--make-transcript-tool-call-entry
                :status "completed"
                :title "Read file"
                :kind "read"
                :parameters "filePath: /home/user/test.txt\noffset: 100"
                :output "file content here")))
    (should (string-match-p "\\*\\*Parameters:\\*\\*" entry))
    (should (string-match-p "filePath: /home/user/test.txt" entry))
    (should (string-match-p "offset: 100" entry))))

(ert-deftest agent-shell--session-column-value-test ()
  "Test `agent-shell--session-column-value' extracts correct values."
  (let ((session '((sessionId . "abc-123")
                   (title . "My session")
                   (cwd . "/home/user/project")
                   (updatedAt . "2026-01-19T14:00:00Z"))))
    ;; directory extracts last path component
    (should (equal (agent-shell--session-column-value 'directory session)
                   "project"))
    ;; title returns session title
    (should (equal (agent-shell--session-column-value 'title session)
                   "My session"))
    ;; session-id returns full sessionId
    (should (equal (agent-shell--session-column-value 'session-id session)
                   "abc-123"))
    ;; date returns formatted date string
    (should (stringp (agent-shell--session-column-value 'date session)))
    ;; unknown column returns empty string
    (should (equal (agent-shell--session-column-value 'unknown session)
                   ""))))

(ert-deftest agent-shell--session-column-value-missing-fields-test ()
  "Test `agent-shell--session-column-value' handles missing fields."
  (let ((session '((sessionId . "s1"))))
    ;; missing cwd
    (should (equal (agent-shell--session-column-value 'directory session)
                   ""))
    ;; missing title
    (should (equal (agent-shell--session-column-value 'title session)
                   "Untitled"))
    ;; missing sessionId
    (should (equal (agent-shell--session-column-value 'session-id '())
                   ""))))

(ert-deftest agent-shell--session-column-face-test ()
  "Test `agent-shell--session-column-face' returns correct faces."
  (should (eq (agent-shell--session-column-face 'directory)
              'agent-shell-session-directory))
  (should (eq (agent-shell--session-column-face 'title)
              'agent-shell-session-title))
  (should (eq (agent-shell--session-column-face 'date)
              'agent-shell-session-date))
  (should (eq (agent-shell--session-column-face 'session-id)
              'agent-shell-session-id))
  ;; unknown has no face
  (should-not (agent-shell--session-column-face 'unknown)))

(ert-deftest agent-shell--session-choice-label-default-columns-test ()
  "Test `agent-shell--session-choice-label' with default columns."
  (let ((agent-shell-show-session-id nil)
        (session '((sessionId . "s1")
                   (title . "My session")
                   (cwd . "/home/user/project")
                   (updatedAt . "2026-01-19T14:00:00Z")))
        (max-widths '((directory . 10) (title . 15) (date . 20))))
    (let ((label (substring-no-properties
                  (agent-shell--session-choice-label
                   :acp-session session
                   :max-widths max-widths))))
      ;; All three columns present
      (should (string-match-p "project" label))
      (should (string-match-p "My session" label))
      ;; Directory and title are padded, date is not (last column)
      (should (string-match-p "project   " label))
      (should (string-match-p "My session      " label)))))

(ert-deftest agent-shell--session-choice-label-with-session-id-test ()
  "Test `agent-shell--session-choice-label' includes session-id column."
  (let ((agent-shell-show-session-id t)
        (session '((sessionId . "abc-123")
                   (title . "My session")
                   (cwd . "/home/user/project")
                   (updatedAt . "2026-01-19T14:00:00Z")))
        (max-widths '((directory . 10) (title . 15) (date . 20) (session-id . 10))))
    (let ((label (substring-no-properties
                  (agent-shell--session-choice-label
                   :acp-session session
                   :max-widths max-widths))))
      (should (string-match-p "abc-123" label))
      (should (string-match-p "project" label))
      (should (string-match-p "My session" label)))))

(ert-deftest agent-shell--session-id-indicator-disabled-test ()
  "Test `agent-shell--session-id-indicator' returns nil when disabled."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:session . ((:id . "test-session-id")))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-session-id nil))
        (should-not (agent-shell--session-id-indicator))))))

(ert-deftest agent-shell--session-id-indicator-enabled-test ()
  "Test `agent-shell--session-id-indicator' returns formatted ID when enabled."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:session . ((:id . "test-session-id")))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-session-id t))
        (let ((indicator (agent-shell--session-id-indicator)))
          (should indicator)
          (should (equal (substring-no-properties indicator)
                         "test-session-id")))))))

(ert-deftest agent-shell--session-id-indicator-no-session-test ()
  "Test `agent-shell--session-id-indicator' returns nil without active session."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:session . ((:id . nil)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-session-id t))
        (should-not (agent-shell--session-id-indicator))))))

(ert-deftest agent-shell-copy-session-id-test ()
  "Test `agent-shell-copy-session-id' copies ID to kill ring."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:session . ((:id . "test-session-id")))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'derived-mode-p)
               (lambda (&rest _) t)))
      (agent-shell-copy-session-id)
      (should (equal (current-kill 0) "test-session-id")))))

(ert-deftest agent-shell-copy-session-id-no-session-test ()
  "Test `agent-shell-copy-session-id' errors without active session."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:session . ((:id . nil)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'derived-mode-p)
               (lambda (&rest _) t)))
      (should-error (agent-shell-copy-session-id)
                    :type 'user-error))))

(ert-deftest agent-shell-last-activity-time-test ()
  "Test `agent-shell-last-activity-time' reads current or given buffer."
  (let ((time (encode-time '(0 0 12 29 9 2026 nil -1 t))))
    (with-temp-buffer
      (setq-local agent-shell--state
                  `((:last-activity-time . ,time)))
      (let ((shell-buffer (current-buffer)))
        (should (equal (agent-shell-last-activity-time) time))
        (with-temp-buffer
          (setq-local agent-shell--state
                      '((:last-activity-time . nil)))
          (should-not (agent-shell-last-activity-time))
          (should (equal (agent-shell-last-activity-time
                          :shell-buffer shell-buffer)
                         time)))))))

(ert-deftest agent-shell--make-header-model-includes-session-id-test ()
  "Test `agent-shell--make-header-model' includes :session-id field."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Claude Code")
                                    (:icon-name . nil)))
                  (:session . ((:id . "test-session-id")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil)))
      ;; Enabled
      (let ((agent-shell-show-session-id t))
        (let ((model (agent-shell--make-header-model agent-shell--state)))
          (should (assq :session-id model))
          (should (equal (substring-no-properties (map-elt model :session-id))
                         "test-session-id"))))
      ;; Disabled
      (let ((agent-shell-show-session-id nil))
        (let ((model (agent-shell--make-header-model agent-shell--state)))
          (should (assq :session-id model))
          (should-not (map-elt model :session-id)))))))

;; Session title and custom header style

(ert-deftest agent-shell--make-header-model-includes-session-title-test ()
  "Test `agent-shell--make-header-model' includes :session-title."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Claude Code")
                                    (:icon-name . nil)))
                  (:session . ((:id . "test-session-id")
                               (:title . "Fix flaky tests")))))
    (cl-letf (((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil)))
      (should (equal (map-elt (agent-shell--make-header-model agent-shell--state)
                              :session-title)
                     "Fix flaky tests")))))

(ert-deftest agent-shell--make-header-function-style-test ()
  "Test a function `agent-shell-header-style' renders a copy of the model."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Claude Code")
                                    (:icon-name . nil)))
                  (:session . ((:id . "test-session-id")
                               (:title . "Fix flaky tests")))))
    (cl-letf (((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil))
              ((symbol-function 'agent-shell--session-id-indicator)
               (lambda () nil)))
      (let ((model (agent-shell--make-header-model agent-shell--state))
            (agent-shell--header-cache nil)
            (agent-shell-header-style
             (lambda (header-model)
               (setf (map-elt header-model :project-name) "changed")
               (concat (map-elt header-model :buffer-name) " ➤ "
                       (map-elt header-model :session-title)))))
        (should (equal "Claude Code ➤ Fix flaky tests"
                       (substring-no-properties
                        (agent-shell--render-header-model model))))
        ;; The caller's model is left untouched.
        (should-not (equal (map-elt model :project-name) "changed"))))))

(ert-deftest agent-shell--make-header-text-includes-session-id-test ()
  "Test `agent-shell--make-header' text mode includes session ID."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Claude Code")
                                    (:icon-name . nil)))
                  (:session . ((:id . "test-session-id")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil)))
      (let ((agent-shell-header-style 'text)
            (agent-shell-show-session-id t))
        (let ((header (agent-shell--make-header agent-shell--state)))
          (should (string-match-p "test-session-id"
                                  (substring-no-properties header)))))
      ;; Disabled: session ID absent
      (let ((agent-shell-header-style 'text)
            (agent-shell-show-session-id nil))
        (let ((header (agent-shell--make-header agent-shell--state)))
          (should-not (string-match-p "test-session-id"
                                      (substring-no-properties header))))))))

(ert-deftest agent-shell--make-header-graphical-status-fg-test ()
  "Test graphical header honors a propertized `:status' foreground."
  (skip-unless (image-type-available-p 'svg))
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Test")
                                    (:icon-name . nil)))
                  (:session . ((:id . "abc")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil))
              ((symbol-function 'agent-shell--session-id-indicator)
               (lambda () nil)))
      (let* ((agent-shell-header-style 'graphical)
             (agent-shell--header-cache nil)
             (header (agent-shell--make-header
                      agent-shell--state
                      :position "1/3"
                      :status (propertize "Edit" 'face '(:foreground "#00ff00"))))
             (svg-data (plist-get (cdr (get-text-property 1 'display header))
                                  :data)))
        (should (string-match-p ">1/3</tspan>" svg-data))
        (should (string-match-p "<tspan[^>]*fill=\"#00ff00\"[^>]*>Edit"
                                svg-data))))))

;;; Tests for agent-shell--global-file

(ert-deftest agent-shell--global-file-test ()
  "Test COMPONENTS are joined under `shell-maker-root-path'."
  (let ((shell-maker-root-path "/state/"))
    (should (equal (agent-shell--global-file "sessions.eld")
                   (expand-file-name "/state/agent-shell/sessions.eld")))
    (should (equal (agent-shell--global-file "links" "opened.eld")
                   (expand-file-name "/state/agent-shell/links/opened.eld")))))

(ert-deftest agent-shell-welcome-message-tracks-links-under-root-path-test ()
  "Test the welcome message tracks opened links under `shell-maker-root-path'."
  (let ((shell-maker-root-path "/state/")
        (tracking-files nil))
    (cl-letf (((symbol-function 'agent-shell-markdown-convert)
               (lambda (markdown &rest args)
                 (push (plist-get args :tracking-file) tracking-files)
                 markdown)))
      (agent-shell-welcome-message nil)
      (should (equal tracking-files
                     (list (expand-file-name
                            "/state/agent-shell/markdown-links.eld")))))))

;;; Tests for agent-shell--migrate-history

(ert-deftest agent-shell--migrate-history-test ()
  "Test history moves next to other global files, never overwriting one."
  (let* ((shell-maker-root-path (make-temp-file "root" t))
         (old (expand-file-name "agent/history" shell-maker-root-path))
         (new (shell-maker-history-file-path
               (agent-shell--make-shell-maker-config)))
         (noninteractive nil))
    (should (equal new (agent-shell--global-file "history")))
    ;; Nothing to move.
    (agent-shell--migrate-history)
    (should-not (file-exists-p new))
    (make-directory (file-name-directory old))
    (write-region "old" nil old nil 'silent)
    (let ((noninteractive t))
      (agent-shell--migrate-history))
    (should-not (file-exists-p new))
    (agent-shell--migrate-history)
    (should-not (file-exists-p old))
    (should (equal (with-temp-buffer
                     (insert-file-contents new)
                     (buffer-string))
                   "old"))
    (write-region "older" nil old nil 'silent)
    (agent-shell--migrate-history)
    (should (file-exists-p old))
    (should (equal (with-temp-buffer
                     (insert-file-contents new)
                     (buffer-string))
                   "old"))))

;;; Tests for agent-shell-cache-dir

(ert-deftest agent-shell-cache-dir-falls-back-to-root-path-test ()
  "Test systems without a cache location use `shell-maker-root-path'."
  (let ((shell-maker-root-path "/state/")
        (system-type 'haiku)
        (process-environment (cons "XDG_CACHE_HOME" process-environment)))
    (cl-letf (((symbol-function 'make-directory) #'ignore))
      (should (equal (agent-shell-cache-dir "content")
                     (expand-file-name "/state/cache/agent-shell/content"))))))

;;; Tests for agent-shell--dot-subdir-in-repo

(ert-deftest agent-shell--dot-subdir-in-repo-returns-path-test ()
  "Test that `agent-shell--dot-subdir-in-repo' returns the correct path."
  (cl-letf (((symbol-function 'agent-shell-cwd)
             (lambda () "/home/user/myproject")))
    (should (equal (agent-shell--dot-subdir-in-repo "screenshots")
                   "/home/user/myproject/.agent-shell/screenshots"))))

;;; Tests for agent-shell--dot-subdir

(ert-deftest agent-shell--dot-subdir-creates-directory-test ()
  "Test that `agent-shell--dot-subdir' creates the directory."
  (let* ((temp-dir (make-temp-file "agent-shell-test" t))
         (expected-dir (expand-file-name ".agent-shell/screenshots" temp-dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () temp-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore) #'ignore))
          (let ((agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo))
            (agent-shell--dot-subdir "screenshots")
            (should (file-directory-p expected-dir))))
      (delete-directory temp-dir t))))

(ert-deftest agent-shell--dot-subdir-returns-path-test ()
  "Test that `agent-shell--dot-subdir' returns the resolved path."
  (let* ((temp-dir (make-temp-file "agent-shell-test" t))
         (expected-dir (expand-file-name ".agent-shell/screenshots" temp-dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () temp-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore) #'ignore))
          (let ((agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo))
            (should (equal (agent-shell--dot-subdir "screenshots") expected-dir))))
      (delete-directory temp-dir t))))

(ert-deftest agent-shell--dot-subdir-ensures-gitignore-for-in-repo-directory-test ()
  "Test that `agent-shell--dot-subdir' ensures gitignore for in-repo data."
  (let* ((temp-dir (make-temp-file "agent-shell-test" t))
         (ensure-gitignore-called-with nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () temp-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore)
                   (lambda (project-root)
                     (setq ensure-gitignore-called-with project-root))))
          (let ((agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo))
            (agent-shell--dot-subdir "screenshots")
            (should (equal ensure-gitignore-called-with temp-dir))))
      (delete-directory temp-dir t))))

(ert-deftest agent-shell--dot-subdir-skips-gitignore-for-external-directory-test ()
  "Test that `agent-shell--dot-subdir' skips gitignore for external data."
  (let ((project-dir (make-temp-file "agent-shell-project" t))
        (data-dir (make-temp-file "agent-shell-data" t))
        (ensure-gitignore-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () project-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore)
                   (lambda (_project-root)
                     (setq ensure-gitignore-called t))))
          (let ((agent-shell-dot-subdir-function
                 (lambda (subdir)
                   (expand-file-name subdir data-dir))))
            (agent-shell--dot-subdir "screenshots")
            (should-not ensure-gitignore-called)))
      (delete-directory project-dir t)
      (delete-directory data-dir t))))

(ert-deftest agent-shell--dot-subdir-noop-if-directory-exists-test ()
  "Test that `agent-shell--dot-subdir' does not error if the directory already exists."
  (let* ((temp-dir (make-temp-file "agent-shell-test" t))
         (expected-dir (expand-file-name ".agent-shell/screenshots" temp-dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () temp-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore) #'ignore))
          (let ((agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo))
            (make-directory expected-dir t)
            (should (equal (agent-shell--dot-subdir "screenshots") expected-dir))
            (should (file-directory-p expected-dir))))
      (delete-directory temp-dir t))))

(ert-deftest agent-shell--dot-subdir-uses-configured-function-test ()
  "Test that `agent-shell--dot-subdir' delegates to `agent-shell-dot-subdir-function'."
  (let* ((temp-dir (make-temp-file "agent-shell-test" t))
         (custom-called-with nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () temp-dir))
                  ((symbol-function 'agent-shell--ensure-gitignore) #'ignore))
          (let ((agent-shell-dot-subdir-function
                 (lambda (subdir)
                   (setq custom-called-with subdir)
                   (expand-file-name subdir temp-dir))))
            (agent-shell--dot-subdir "screenshots")
            (should (equal custom-called-with "screenshots"))))
      (delete-directory temp-dir t))))

(ert-deftest agent-shell--dot-subdir-errors-if-function-not-callable-test ()
  "Test that `agent-shell--dot-subdir' errors when `agent-shell-dot-subdir-function' is not a function."
  (let ((agent-shell-dot-subdir-function "not-a-function"))
    (should-error (agent-shell--dot-subdir "screenshots") :type 'error)))

(ert-deftest agent-shell--dot-subdir-errors-if-function-returns-non-string-test ()
  "Test that `agent-shell--dot-subdir' errors when `agent-shell-dot-subdir-function' returns a non-string."
  (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () "/tmp")))
    (let ((agent-shell-dot-subdir-function (lambda (_subdir) nil)))
      (should-error (agent-shell--dot-subdir "screenshots") :type 'error))
    (let ((agent-shell-dot-subdir-function (lambda (_subdir) 42)))
      (should-error (agent-shell--dot-subdir "screenshots") :type 'error))))

(ert-deftest agent-shell--dot-subdir-errors-if-function-returns-blank-string-test ()
  "Test that `agent-shell--dot-subdir' errors when `agent-shell-dot-subdir-function' returns a blank string."
  (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () "/tmp")))
    (let ((agent-shell-dot-subdir-function (lambda (_subdir) "  ")))
      (should-error (agent-shell--dot-subdir "screenshots") :type 'error))))

(ert-deftest agent-shell--ensure-gitignore-writes-to-git-exclude-test ()
  "Test that `agent-shell--ensure-gitignore' writes /.agent-shell/ to .git/info/exclude."
  (let ((temp-dir (make-temp-file "agent-shell-test" t)))
    (unwind-protect
        (let ((default-directory temp-dir))
          (process-file "git" nil nil nil "init")
          (agent-shell--ensure-gitignore temp-dir)
          (should (string-match-p
                   (regexp-quote "/.agent-shell/")
                   (with-temp-buffer
                     (insert-file-contents
                      (expand-file-name ".git/info/exclude" temp-dir))
                     (buffer-string)))))
      (delete-directory temp-dir t))))


(ert-deftest agent-shell--ensure-gitignore-noop-when-already-ignored-test ()
  "Test that `agent-shell--ensure-gitignore' does not add a duplicate entry."
  (let ((temp-dir (make-temp-file "agent-shell-test" t)))
    (unwind-protect
        (let* ((default-directory temp-dir)
               (exclude-file (expand-file-name ".git/info/exclude" temp-dir)))
          (process-file "git" nil nil nil "init")
          (make-directory (expand-file-name ".agent-shell" temp-dir) t)
          (write-region "/.agent-shell/\n" nil exclude-file t 'no-message)
          (agent-shell--ensure-gitignore temp-dir)
          (should (= 1 (with-temp-buffer
                         (insert-file-contents exclude-file)
                         (count-matches (regexp-quote "/.agent-shell/")
                                        (point-min) (point-max))))))
      (delete-directory temp-dir t))))

;;; Tests for screenshot and clipboard image directories

(defun agent-shell-test--image-command-buffers (command)
  "Return the buffers COMMAND used, when invoked from a non-shell buffer.

Returns an alist with :dot-subdir, the buffer `agent-shell--dot-subdir'
ran in, and :inserted, the shell buffer the image was inserted into."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-test-shell*"))
        (dot-subdir-buffer nil)
        (inserted-buffer nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                   (lambda (&rest _) shell-buffer))
                  ((symbol-function 'agent-shell--read-shell-buffer)
                   (lambda (&rest _) shell-buffer))
                  ((symbol-function 'agent-shell--dot-subdir)
                   (lambda (_subdir)
                     (setq dot-subdir-buffer (current-buffer))
                     "/tmp/screenshots"))
                  ((symbol-function 'agent-shell--capture-screenshot)
                   (lambda (&rest _) "/tmp/screenshots/shot.png"))
                  ((symbol-function 'agent-shell--save-clipboard-image)
                   (lambda (&rest _) "/tmp/screenshots/clip.png"))
                  ((symbol-function 'agent-shell--get-files-context)
                   (lambda (&rest _) "context"))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (setq inserted-buffer (plist-get args :shell-buffer))))
                  ((symbol-function 'window-system)
                   (lambda (&rest _) t)))
          (with-temp-buffer
            (funcall command))
          (list (cons :shell shell-buffer)
                (cons :dot-subdir dot-subdir-buffer)
                (cons :inserted inserted-buffer)))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-send-screenshot-resolves-directory-in-shell-test ()
  "The screenshot directory comes from the target shell, not the invoking buffer."
  (dolist (pick-shell '(nil t))
    (let ((buffers (agent-shell-test--image-command-buffers
                    (lambda () (agent-shell-send-screenshot pick-shell)))))
      (should (eq (map-elt buffers :dot-subdir) (map-elt buffers :shell)))
      (should (eq (map-elt buffers :inserted) (map-elt buffers :shell))))))

(ert-deftest agent-shell-send-clipboard-image-resolves-directory-in-shell-test ()
  "The clipboard image directory comes from the target shell, not the invoking buffer."
  (dolist (pick-shell '(nil t))
    (let ((buffers (agent-shell-test--image-command-buffers
                    (lambda () (agent-shell-send-clipboard-image pick-shell)))))
      (should (eq (map-elt buffers :dot-subdir) (map-elt buffers :shell)))
      (should (eq (map-elt buffers :inserted) (map-elt buffers :shell))))))

;; Not valid UTF-8, so saving it with any conversion would alter it.
(defconst agent-shell-test--png-bytes (unibyte-string #x89 ?P ?N ?G ?\r ?\n #x1a ?\n 0 #xff)
  "Leading PNG bytes, as read off the clipboard.")

(defun agent-shell-test--save-clipboard-image (targets)
  "Save a clipboard image with TARGETS on offer and pngpaste installed.

TARGETS is what the clipboard returns for `TARGETS', or the symbol
`error' to signal an error instead.

Return the saved bytes, or nil if no image was saved.  The fake pngpaste
saves \"pngpaste\".

For example:

  [TARGETS image/png] => `agent-shell-test--png-bytes'
  [TARGETS STRING]    => \"pngpaste\"
  error               => \"pngpaste\""
  (let ((destination-dir (make-temp-file "agent-shell-clipboard" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'gui-get-selection)
                   (lambda (_selection type)
                     (cond ((and (eq type 'TARGETS) (eq targets 'error))
                            (error "Timed out"))
                           ((eq type 'TARGETS)
                            targets)
                           ((eq type 'image/png)
                            agent-shell-test--png-bytes))))
                  ((symbol-function 'executable-find)
                   (lambda (command &rest _)
                     (equal command "pngpaste")))
                  ((symbol-function 'call-process)
                   (lambda (_program _infile _destination _display file-path)
                     (write-region "pngpaste" nil file-path nil 'silent)
                     0)))
          (when-let* ((file-path (agent-shell--save-clipboard-image
                                  :destination-dir destination-dir
                                  :no-error t)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file-path)
              (buffer-string))))
      (delete-directory destination-dir t))))

(ert-deftest agent-shell--save-clipboard-image-prefers-emacs-test ()
  "Emacs saves a clipboard PNG itself, bytes intact, over external utilities."
  (should (equal (agent-shell-test--save-clipboard-image [TARGETS image/png image/tiff])
                 agent-shell-test--png-bytes)))

(ert-deftest agent-shell--save-clipboard-image-falls-back-to-command-test ()
  "External utilities are used when Emacs can't get a PNG off the clipboard."
  (dolist (targets '(nil STRING [TARGETS STRING] [TARGETS image/tiff] error))
    (should (equal (agent-shell-test--save-clipboard-image targets)
                   "pngpaste"))))

(ert-deftest agent-shell--save-clipboard-image-no-handler-test ()
  "The error lists external utilities only."
  (let ((agent-shell-clipboard-image-handlers
         (list (list (cons :available-p #'ignore)
                     (cons :save #'ignore))
               (list (cons :command "agent-shell-missing-a")
                     (cons :save #'ignore))
               (list (cons :command "agent-shell-missing-b")
                     (cons :save #'ignore)))))
    (should (equal (cadr (should-error (agent-shell--save-clipboard-image
                                        :destination-dir temporary-file-directory)))
                   "No clipboard image utility found (tried: agent-shell-missing-a, agent-shell-missing-b)"))
    (should-not (agent-shell--save-clipboard-image
                 :destination-dir temporary-file-directory
                 :no-error t))))

(ert-deftest agent-shell-copy-dwim-copies-element-or-region-test ()
  (with-temp-buffer
    (insert "| A | B |
|---|---|
| 1 | [docs](https://example.com) |

> quoted

plain text
")
    (agent-shell-markdown-replace-markup)
    (let ((kill-ring nil)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (goto-char (point-min))
        (search-forward "1")
        (agent-shell-copy-dwim)
        (should (equal (current-kill 0) "1"))
        (should (equal (car messages) "Table cell copied"))
        ;; A link inside a cell copies its URL rather than the cell.
        (search-forward "docs")
        (backward-char)
        (agent-shell-copy-dwim)
        (should (equal (current-kill 0) "https://example.com"))
        (should (equal (car messages) "Link copied: https://example.com"))
        (search-forward "quoted")
        (agent-shell-copy-dwim)
        (should (equal (current-kill 0) "quoted"))
        (should (equal (car messages) "Blockquote copied")))
      ;; An active region wins over the element at point.
      (let ((transient-mark-mode t))
        (goto-char (point-min))
        (search-forward "plain")
        (set-mark (match-beginning 0))
        (activate-mark)
        (agent-shell-copy-dwim)
        (should (equal (current-kill 0) "plain"))))))

(ert-deftest agent-shell-yank-dwim-resolves-directory-in-shell-test ()
  "Yanking an image from a viewport uses its shell's image directory."
  (let ((buffers (agent-shell-test--image-command-buffers
                  #'agent-shell-yank-dwim)))
    (should (eq (map-elt buffers :dot-subdir) (map-elt buffers :shell)))
    (should (eq (map-elt buffers :inserted) (map-elt buffers :shell)))))

(ert-deftest agent-shell--on-request-calls-permission-request-handler-test ()
  "Test `agent-shell--on-request' calls handler and :respond auto-approves."
  (with-temp-buffer
    (let* ((responded-option-id nil)
           (received-events nil)
           (handler-received nil)
           (agent-shell-permission-responder-function
            (lambda (request)
              (setq handler-received request)
              (when-let* ((opt (seq-find
                                (lambda (o) (equal (map-elt o :kind) "allow_once"))
                                (map-elt request :options))))
                (funcall (map-elt request :respond)
                         (map-elt opt :option-id)))))
           (state `((:buffer . ,(current-buffer))
                    (:client . test-client)
                    (:tool-calls . nil)
                    (:last-entry-type . nil)
                    (:event-subscriptions . nil)
                    (:idle-timer . nil))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row)
                 (lambda ()))
                ((symbol-function 'agent-shell--make-tool-call-permission-text)
                 (lambda (&rest _) "mock"))
                ((symbol-function 'agent-shell-viewport--buffer)
                 (lambda (&rest _) nil))
                ((symbol-function 'agent-shell--send-permission-response)
                 (lambda (&rest args)
                   (setq responded-option-id (plist-get args :option-id)))))
        (agent-shell-subscribe-to
         :shell-buffer (current-buffer)
         :event 'permission-request
         :on-event (lambda (event)
                     (push event received-events)))
        (agent-shell--on-request
         :state state
         :acp-request `((id . "req-1")
                        (method . "session/request_permission")
                        (params . ((toolCall . ((toolCallId . "tc-1")
                                                (title . "Read file")
                                                (status . "pending")
                                                (kind . "read")))
                                   (options . [((kind . "allow_once")
                                                (name . "Allow")
                                                (optionId . "opt-allow"))
                                               ((kind . "reject_once")
                                                (name . "Reject")
                                                (optionId . "opt-reject"))])))))
        (should handler-received)
        (should (equal (map-elt (map-elt handler-received :tool-call) :kind) "read"))
        (should (equal (map-elt (map-elt handler-received :tool-call) :title) "Read file"))
        (should (= (length (map-elt handler-received :options)) 2))
        (should (equal responded-option-id "opt-allow"))
        (should-not received-events)
        (should-not (map-elt state :idle-timer))))))

(ert-deftest agent-shell--on-request-handler-nil-leaves-prompt-test ()
  "Test `agent-shell--on-request' leaves interactive prompt when handler returns nil."
  (with-temp-buffer
    (let* ((responded nil)
           (agent-shell-permission-responder-function
            (lambda (_request) nil))
           (state `((:buffer . ,(current-buffer))
                    (:client . test-client)
                    (:tool-calls . nil)
                    (:last-entry-type . nil)
                    (:event-subscriptions . nil)
                    (:idle-timer . nil))))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row)
                 (lambda ()))
                ((symbol-function 'agent-shell--make-tool-call-permission-text)
                 (lambda (&rest _) "mock"))
                ((symbol-function 'agent-shell-viewport--buffer)
                 (lambda (&rest _) nil))
                ((symbol-function 'agent-shell--send-permission-response)
                 (lambda (&rest _)
                   (setq responded t))))
        (agent-shell--on-request
         :state state
         :acp-request `((id . "req-1")
                        (method . "session/request_permission")
                        (params . ((toolCall . ((toolCallId . "tc-1")
                                                (title . "Run command")
                                                (status . "pending")
                                                (kind . "execute")))
                                   (options . [((kind . "allow_once")
                                                (name . "Allow")
                                                (optionId . "opt-allow"))])))))
        (should-not responded)
        (should (equal (map-elt state :last-entry-type) "session/request_permission"))))))

(ert-deftest agent-shell--on-request-sends-error-for-unhandled-method-test ()
  "Test `agent-shell--on-request' responds with an error for unknown methods."
  (with-temp-buffer
    (let* ((captured-response nil)
           (state `((:buffer . ,(current-buffer))
                    (:client . test-client)
                    (:event-subscriptions . nil)
                    (:last-entry-type . "previous-entry"))))
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _)))
                ((symbol-function 'acp-send-response)
                 (lambda (&rest args)
                   (setq captured-response (plist-get args :response))))
                ((symbol-function 'acp-make-error)
                 (lambda (&rest args)
                   `((:code . ,(plist-get args :code))
                     (:message . ,(plist-get args :message))))))
        (agent-shell--on-request
         :state state
         :acp-request '((id . "req-404")
                        (method . "unknown/method")))
        (should (equal (map-elt captured-response :request-id) "req-404"))
        (let ((error (map-elt captured-response :error)))
          (should (equal (map-elt error :code) -32601))
          (should (equal (map-elt error :message)
                         "Method not found: unknown/method")))
        (should-not (map-elt state :last-entry-type))))))

;;; Tests for agent-shell-show-context-usage-indicator

(ert-deftest agent-shell--context-usage-indicator-bar-test ()
  "Test `agent-shell--context-usage-indicator' bar mode."
  (let ((agent-shell--state
         (list (cons :buffer (current-buffer))
               (cons :usage (list (cons :context-used 50000)
                                  (cons :context-size 200000)
                                  (cons :total-tokens 50000))))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-context-usage-indicator t))
        (let ((result (agent-shell--context-usage-indicator)))
          (should result)
          (should (= (length (substring-no-properties result)) 1))
          (should (eq (get-text-property 0 'face result) 'agent-shell-success)))))))

(ert-deftest agent-shell--context-usage-indicator-detailed-test ()
  "Test `agent-shell--context-usage-indicator' detailed mode."
  (let ((agent-shell--state
         (list (cons :buffer (current-buffer))
               (cons :usage (list (cons :context-used 30000)
                                  (cons :context-size 200000)
                                  (cons :total-tokens 30000))))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-context-usage-indicator 'detailed))
        (let ((result (agent-shell--context-usage-indicator)))
          (should result)
          (should (string-match-p "30k/200k" (substring-no-properties result)))
          (should (string-match-p "15%%" (substring-no-properties result)))
          (should (eq (get-text-property 0 'face result) 'agent-shell-success)))))))

(ert-deftest agent-shell--context-usage-indicator-detailed-warning-test ()
  "Test `agent-shell--context-usage-indicator' detailed mode with warning face."
  (let ((agent-shell--state
         (list (cons :buffer (current-buffer))
               (cons :usage (list (cons :context-used 140000)
                                  (cons :context-size 200000)
                                  (cons :total-tokens 140000))))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-context-usage-indicator 'detailed))
        (let ((result (agent-shell--context-usage-indicator)))
          (should (eq (get-text-property 0 'face result) 'agent-shell-warning)))))))

(ert-deftest agent-shell--context-usage-indicator-nil-test ()
  "Test `agent-shell--context-usage-indicator' returns nil when disabled."
  (let ((agent-shell--state
         (list (cons :buffer (current-buffer))
               (cons :usage (list (cons :context-used 50000)
                                  (cons :context-size 200000)
                                  (cons :total-tokens 50000))))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-context-usage-indicator nil))
        (should-not (agent-shell--context-usage-indicator))))))

;;; Tests for agent-shell--cost-indicator

(ert-deftest agent-shell--format-cost-test ()
  "Test `agent-shell--format-cost' renders USD as $ and keeps other codes."
  (should (equal "$0.43" (agent-shell--format-cost
                          '((:cost-amount . 0.4237) (:cost-currency . "USD")))))
  (should (equal "$1.50" (agent-shell--format-cost '((:cost-amount . 1.5)))))
  (should (equal "CHF 0.42" (agent-shell--format-cost
                             '((:cost-amount . 0.42) (:cost-currency . "CHF")))))
  (should (equal "$0.00" (agent-shell--format-cost nil))))

(ert-deftest agent-shell--format-cost-rounds-up-test ()
  "Test `agent-shell--format-cost' rounds any spend up to the next cent."
  (should (equal "$0.01" (agent-shell--format-cost '((:cost-amount . 0.000597)))))
  (should (equal "$0.01" (agent-shell--format-cost '((:cost-amount . 0.004)))))
  (should (equal "$0.02" (agent-shell--format-cost '((:cost-amount . 0.011847)))))
  (should (equal "$29.65" (agent-shell--format-cost '((:cost-amount . 29.64120499999999)))))
  (should (equal "CHF 0.01" (agent-shell--format-cost
                             '((:cost-amount . 0.0001) (:cost-currency . "CHF")))))
  (should (equal "$0.00" (agent-shell--format-cost '((:cost-amount . 0))))))

(ert-deftest agent-shell--format-cost-exact-cent-test ()
  "Test `agent-shell--format-cost' leaves exact cents alone.

Scaling an exact cent overshoots it, for example (* 0.07 100) is
7.00000000000000089, so rounding up must not gain a spurious cent."
  (should (equal "$0.07" (agent-shell--format-cost '((:cost-amount . 0.07)))))
  (should (equal "$0.14" (agent-shell--format-cost '((:cost-amount . 0.14)))))
  (should (equal "$0.55" (agent-shell--format-cost '((:cost-amount . 0.55)))))
  (should (equal "$1.10" (agent-shell--format-cost '((:cost-amount . 1.10)))))
  (should (equal "$2.18" (agent-shell--format-cost '((:cost-amount . 2.18))))))

(ert-deftest agent-shell--cost-indicator-test ()
  "Test `agent-shell--cost-indicator' shows the cost in the secondary face."
  (let ((agent-shell--state
         (list (cons :buffer (current-buffer))
               (cons :usage (list (cons :cost-amount 0.4237)
                                  (cons :cost-currency "USD"))))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-cost-indicator t))
        (let ((result (agent-shell--cost-indicator)))
          (should (equal "$0.43" (substring-no-properties result)))
          (should (eq (get-text-property 0 'face result) 'agent-shell-secondary))
          (should (get-text-property 0 'help-echo result)))))))

(ert-deftest agent-shell--cost-indicator-nil-test ()
  "Test `agent-shell--cost-indicator' is nil when disabled or without cost."
  (cl-letf (((symbol-function 'agent-shell--state)
             (lambda () agent-shell--state)))
    (let ((agent-shell-show-cost-indicator nil)
          (agent-shell--state (list (cons :usage (list (cons :cost-amount 0.4237))))))
      (should-not (agent-shell--cost-indicator)))
    (let ((agent-shell-show-cost-indicator t)
          (agent-shell--state (list (cons :usage (list (cons :cost-amount 0.0))))))
      (should-not (agent-shell--cost-indicator)))
    (let ((agent-shell-show-cost-indicator t)
          (agent-shell--state (list (cons :usage nil))))
      (should-not (agent-shell--cost-indicator)))))

(ert-deftest agent-shell--make-header-text-includes-cost-test ()
  "Test `agent-shell--make-header' text mode includes the cost indicator."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Claude Code")
                                    (:icon-name . nil)))
                  (:session . ((:id . "abc")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))
                  (:usage . ((:cost-amount . 0.4237)
                             (:cost-currency . "USD")))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil)))
      (let ((agent-shell-header-style 'text)
            (agent-shell--header-cache nil)
            (agent-shell-show-cost-indicator t))
        (should (string-match-p "➤ \\$0\\.43"
                                (substring-no-properties
                                 (agent-shell--make-header agent-shell--state)))))
      ;; Disabled: cost absent
      (let ((agent-shell-header-style 'text)
            (agent-shell--header-cache nil)
            (agent-shell-show-cost-indicator nil))
        (should-not (string-match-p "\\$0\\.43"
                                    (substring-no-properties
                                     (agent-shell--make-header agent-shell--state))))))))

(ert-deftest agent-shell--make-header-graphical-includes-cost-test ()
  "Test graphical header draws the cost in the secondary face color."
  (skip-unless (image-type-available-p 'svg))
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Test")
                                    (:icon-name . nil)))
                  (:session . ((:id . "abc")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))
                  (:usage . ((:cost-amount . 0.4237)
                             (:cost-currency . "USD")))))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil))
              ((symbol-function 'agent-shell--session-id-indicator)
               (lambda () nil)))
      (let* ((agent-shell-header-style 'graphical)
             (agent-shell--header-cache nil)
             (agent-shell-show-cost-indicator t)
             (header (agent-shell--make-header agent-shell--state))
             (svg-data (plist-get (cdr (get-text-property 1 'display header))
                                  :data)))
        (should (string-match-p
                 (format "<tspan[^>]*fill=\"%s\"[^>]*>\\$0\\.43</tspan>"
                         (agent-shell--svg-fill-color 'agent-shell-secondary))
                 svg-data))))))

(ert-deftest agent-shell--make-header-graphical-without-image-display-test ()
  "Test graphical header falls back to text if the frame can't display images."
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Test")
                                    (:icon-name . "test.png")))
                  (:session . ((:id . "abc")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))))
    (cl-letf (((symbol-function 'display-images-p) #'ignore)
              ((symbol-function 'agent-shell--fetch-agent-icon)
               (lambda (_name) (error "Icon should not be fetched")))
              ((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil))
              ((symbol-function 'agent-shell--session-id-indicator)
               (lambda () nil)))
      (let* ((agent-shell-header-style 'graphical)
             (agent-shell--header-cache nil)
             (header (agent-shell--make-header agent-shell--state)))
        (should (string-match-p "Test" header))
        (should-not (text-property-not-all 0 (length header) 'display nil header))))))

(ert-deftest agent-shell--make-header-graphical-ignores-image-scaling-factor-test ()
  "Test graphical header image is not scaled by `image-scaling-factor'.

The header SVG is already sized in pixels, so automatic scaling on
displays with wide default fonts would make it overflow the header line."
  (skip-unless (image-type-available-p 'svg))
  (with-temp-buffer
    (setq-local agent-shell--state
                `((:agent-config . ((:buffer-name . "Test")
                                    (:icon-name . nil)))
                  (:session . ((:id . "abc")
                               (:model-id . nil)
                               (:models . nil)
                               (:mode-id . nil)
                               (:modes . nil)))))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state))
              ((symbol-function 'agent-shell--context-usage-indicator)
               (lambda () nil))
              ((symbol-function 'agent-shell--busy-indicator-frame)
               (lambda () nil))
              ((symbol-function 'agent-shell--session-id-indicator)
               (lambda () nil)))
      (let* ((agent-shell-header-style 'graphical)
             (agent-shell--header-cache nil)
             (image-scaling-factor 2.0)
             (header (agent-shell--make-header agent-shell--state))
             (image (get-text-property 1 'display header)))
        (should (eq (car-safe image) 'image))
        (should (equal (image-property image :scale) 1))))))

(ert-deftest agent-shell--config-icon-skips-fetch-without-image-display-test ()
  "Don't fetch a picker icon if the selected frame cannot display it."
  (cl-letf (((symbol-function 'display-images-p) #'ignore)
            ((symbol-function 'agent-shell--fetch-agent-icon)
             (lambda (_name) (throw 'fetch 'icon-fetched))))
    (should-not (catch 'fetch
                  (agent-shell--config-icon :config '((:icon-name . "test.png")))))))

(ert-deftest agent-shell--config-icon-ignores-image-scaling-factor-test ()
  "Test `agent-shell--config-icon' is not scaled by `image-scaling-factor'.

The icon is sized to `frame-char-height', which is already in pixels, so
automatic scaling on displays with wide default fonts would make it
taller than a line."
  (skip-unless (image-type-available-p 'svg))
  (let ((icon-file (make-temp-file "agent-shell-icon" nil ".svg"
                                   "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\"/>")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell--make-agent-fallback-icon)
                   (lambda (_name _width) icon-file)))
          (let* ((image-scaling-factor 2.0)
                 (icon (agent-shell--config-icon
                        :config '((:buffer-name . "Test"))))
                 (image (get-text-property 0 'display icon)))
            (should (eq (car-safe image) 'image))
            (should (equal (image-property image :scale) 1))))
      (delete-file icon-file))))

;;; Tests for agent-shell--permission-title

(ert-deftest agent-shell--permission-title-read-shows-filename-test ()
  "Test `agent-shell--permission-title' includes filename for read permission.
Based on ACP traffic from https://github.com/xenodium/agent-shell/issues/415."
  (should (equal
           "external_directory (_event.rs)"
           (agent-shell--permission-title
            :tool-call
            '((:title . "external_directory")
              (:raw-input . ((filepath . "/home/pmw/.cargo/registry/src/index.crates.io-1949cf8c6b5b557f/aws-sdk-s3-1.112.0/src/types/_event.rs")
                             (parentDir . "/home/pmw/.cargo/registry/src/index.crates.io-1949cf8c6b5b557f/aws-sdk-s3-1.112.0/src/types")))
              (:kind . "other"))))))

(ert-deftest agent-shell--permission-title-edit-shows-filename-test ()
  "Test `agent-shell--permission-title' includes filename for edit permission.
Based on ACP traffic from https://github.com/xenodium/agent-shell/issues/415."
  (should (equal
           "edit (s3notifications.rs)"
           (agent-shell--permission-title
            :tool-call
            '((:title . "edit")
              (:raw-input . ((filepath . "/home/pmw/Repos/warmup-s3-archives/src/s3notifications.rs")
                             (diff . "Index: /home/pmw/Repos/warmup-s3-archives/src/s3notifications.rs\n")))
              (:kind . "edit"))))))

(ert-deftest agent-shell--permission-title-no-duplicate-filename-test ()
  "Test `agent-shell--permission-title' does not duplicate filename already in title."
  (should (equal
           "Read s3notifications.rs"
           (agent-shell--permission-title
            :tool-call
            '((:title . "Read s3notifications.rs")
              (:raw-input . ((filepath . "/home/user/src/s3notifications.rs")))
              (:kind . "read"))))))

(ert-deftest agent-shell--permission-title-non-string-path-test ()
  "Test `agent-shell--permission-title' ignores a non-string `path'.
Some tools use `path' for a non-filesystem value (e.g. an HTTP
API's path params), so it must not be fed to `file-name-nondirectory'."
  (should (equal
           "some_tool"
           (agent-shell--permission-title
            :tool-call
            '((:title . "some_tool")
              (:raw-input . ((path . ((id . "abc")))
                             (body . ((value . 1)))))
              (:kind . "other"))))))

(ert-deftest agent-shell--permission-title-fetch-shows-url-test ()
  "Test `agent-shell--permission-title' surfaces the full URL for fetch tools.
Based on OpenCode webfetch traffic from
https://github.com/xenodium/agent-shell/issues/745, where a later
`tool_call_update' clobbers the descriptive title back to
\"webfetch\", so the URL must be recovered from `rawInput.url'."
  (should (equal
           "webfetch (https://en.wikipedia.org/wiki/Emacs)"
           (agent-shell--permission-title
            :tool-call
            '((:title . "webfetch")
              (:raw-input . ((url . "https://en.wikipedia.org/wiki/Emacs")
                             (format . "markdown")))
              (:kind . "fetch"))))))

(ert-deftest agent-shell--permission-title-no-duplicate-url-test ()
  "Test `agent-shell--permission-title' does not duplicate a URL already in title.
The `session/request_permission' title is often the URL itself."
  (should (equal
           "https://en.wikipedia.org/wiki/Emacs"
           (agent-shell--permission-title
            :tool-call
            '((:title . "https://en.wikipedia.org/wiki/Emacs")
              (:raw-input . ((url . "https://en.wikipedia.org/wiki/Emacs")
                             (format . "markdown")))
              (:kind . "fetch"))))))

(ert-deftest agent-shell--permission-title-execute-fenced-test ()
  "Test `agent-shell--permission-title' fences execute commands."
  (should (equal
           "```console\nls -la\n```"
           (agent-shell--permission-title
            :tool-call
            '((:title . "Bash")
              (:raw-input . ((command . "ls -la")))
              (:kind . "execute"))))))

(ert-deftest agent-shell--permission-title-execute-command-line-fenced-test ()
  "Test `agent-shell--permission-title' fences Antigravity's `CommandLine'.
Unfenced, the \"# \" comment would render as a markdown header."
  (should (equal
           "```console\n# List files\nls *.el\n```"
           (agent-shell--permission-title
            :tool-call
            '((:title . "# List files\nls *.el")
              (:raw-input . ((CommandLine . "# List files\nls *.el")
                             (WaitMsBeforeAsync . 5000)
                             (toolSummary . "List files")))
              (:kind . "execute"))))))

(ert-deftest agent-shell--permission-title-content-folded-test ()
  "Append ACP `content' text after the title.
Based on Jane Street AIDE permission requests from
https://github.com/xenodium/agent-shell-js/issues/27 where
structured `content' carries the user-facing detail and there
is no `rawInput'."
  (should (equal
           "Link Feature\n\nAllow linking to this session?"
           (agent-shell--permission-title
            :tool-call
            `((:title . "Link Feature")
              (:kind . "other")
              (:content . [((type . "content")
                            (content (type . "text")
                                     (text . "Allow linking to this session?")))]))))))

(ert-deftest agent-shell--permission-title-content-dedup-against-title-test ()
  "Skip `content' text already mentioned in the title.
Claude populates `content' with the same string as
`rawInput.description'; we should not duplicate the description
when it is already in the rendered text."
  (should (equal
           "```console\nping -c 4 localhost\n```\n\nPing localhost 4 times"
           (agent-shell--permission-title
            :tool-call
            `((:title . "ping -c 4 localhost")
              (:kind . "execute")
              (:raw-input . ((command . "ping -c 4 localhost")
                             (description . "Ping localhost 4 times")))
              (:content . [((type . "content")
                            (content (type . "text")
                                     (text . "Ping localhost 4 times")))]))))))

(ert-deftest agent-shell--permission-title-content-substring-skipped-test ()
  "Skip `content' text that is a substring of the existing title."
  (should (equal
           "Read foo.rs"
           (agent-shell--permission-title
            :tool-call
            `((:title . "Read foo.rs")
              (:kind . "read")
              (:content . [((type . "content")
                            (content (type . "text")
                                     (text . "Read foo.rs")))]))))))

(ert-deftest agent-shell--permission-title-locations-appended-test ()
  "Append `locations' paths not already mentioned in the title."
  (should (equal
           "Search-url Fetch (https://google.com)"
           (agent-shell--permission-title
            :tool-call
            `((:title . "Search-url Fetch")
              (:kind . "other")
              (:locations . [((path . "https://google.com"))]))))))

(ert-deftest agent-shell--permission-title-locations-skipped-when-in-title-test ()
  "Skip `locations' paths already present in the title."
  (should (equal
           "`echo hi`"
           (agent-shell--permission-title
            :tool-call
            `((:title . "`echo hi`")
              (:kind . "execute")
              (:locations . [((path . "echo hi"))]))))))

(ert-deftest agent-shell--permission-title-locations-skipped-when-in-content-test ()
  "Skip `locations' paths already embedded inside `content' text.
AIDE's url_fetch request sends the URL in both `content' (inside
a JSON code block) and `locations'; only one copy should render."
  (should (equal
           "Search-url Fetch\n\nCall url_fetch with {\"url\": \"https://google.com\"}"
           (agent-shell--permission-title
            :tool-call
            `((:title . "Search-url Fetch")
              (:kind . "other")
              (:content . [((type . "content")
                            (content (type . "text")
                                     (text . "Call url_fetch with {\"url\": \"https://google.com\"}")))])
              (:locations . [((path . "https://google.com"))]))))))

(ert-deftest agent-shell--permission-title-locations-basename-skipped-test ()
  "Skip `locations' paths whose basename was already shown via `rawInput'.
Some agents populate both `rawInput.filepath' (which we render as
basename) and `locations' (which has the absolute path); only one
copy should render."
  (should (equal
           "edit (foo.rs)"
           (agent-shell--permission-title
            :tool-call
            `((:title . "edit")
              (:kind . "edit")
              (:raw-input . ((filepath . "/home/user/foo.rs")))
              (:locations . [((path . "/home/user/foo.rs"))]))))))

(ert-deftest agent-shell--permission-title-locations-skipped-after-fenced-command-test ()
  "Skip `locations' paths when the title ends in a fenced command.
OpenCode sends the command in `rawInput' and the working directory in
`locations'.  Appending to the closing fence line would leave the block
unterminated and render the fences verbatim.  See
https://github.com/xenodium/agent-shell/issues/767."
  (should (equal
           "```console\ngh issue list --limit 1\n```"
           (agent-shell--permission-title
            :tool-call
            `((:title . "gh issue list --limit 1")
              (:kind . "execute")
              (:raw-input . ((command . "gh issue list --limit 1")))
              (:locations . [((path . "/home/user/.config/emacs"))]))))))

(ert-deftest agent-shell--permission-title-locations-skipped-after-fenced-raw-input-test ()
  "Skip `locations' paths when the title ends in fenced `rawInput'."
  (should (equal
           "emacs_eval-elisp\n\n```\n(+ 1 2 3)\n```"
           (agent-shell--permission-title
            :tool-call
            `((:title . "emacs_eval-elisp")
              (:kind . "other")
              (:raw-input . ((expression . "(+ 1 2 3)")))
              (:locations . [((path . "/home/user/project"))]))))))

(ert-deftest agent-shell--permission-title-other-kind-single-stringy-raw-input-test ()
  "Surface single stringy `rawInput' value for `other'-kind tools.
OpenCode sends `emacs_eval-elisp' permission requests with the
expression in `rawInput' and no structured `content'."
  (should (equal
           "emacs_eval-elisp\n\n```\n(+ 1 2 3)\n```"
           (agent-shell--permission-title
            :tool-call
            '((:title . "emacs_eval-elisp")
              (:kind . "other")
              (:raw-input . ((expression . "(+ 1 2 3)"))))))))

(ert-deftest agent-shell--permission-title-other-kind-raw-input-dedup-against-content-test ()
  "Skip `rawInput' fence when its value already appears in `content'."
  (should (equal
           "emacs_eval-elisp\n\n(+ 1 2 3)"
           (agent-shell--permission-title
            :tool-call
            `((:title . "emacs_eval-elisp")
              (:kind . "other")
              (:raw-input . ((expression . "(+ 1 2 3)")))
              (:content . [((type . "content")
                            (content (type . "text")
                                     (text . "(+ 1 2 3)")))]))))))

(ert-deftest agent-shell--permission-title-empty-content-and-locations-test ()
  "Empty `content' / `locations' vectors should not affect the title.
Gemini sends these fields as empty arrays."
  (should (equal
           "git log --reverse | head -n 1"
           (agent-shell--permission-title
            :tool-call
            `((:title . "git log --reverse | head -n 1")
              (:kind . "execute")
              (:content . [])
              (:locations . []))))))

(ert-deftest agent-shell-restart-preserves-default-directory ()
  "Restart should use the shell's directory, not the fallback buffer's.

After `kill-buffer' happens during restart, Emacs falls back to another
buffer.  Without the fix, `default-directory' would be inherited from
that fallback buffer, potentially starting the new shell in the wrong project."
  ;; Requires `make-frame', which signals \"Unknown terminal type\" in
  ;; `--batch'.  Skip when no display is available so CI doesn't fail
  ;; on environments that can't host a frame.
  (skip-unless (display-graphic-p))
  (let ((shell-buffer nil)
        (other-buffer nil)
        (captured-dir nil)
        (frame (make-frame '((visibility . nil))))
        (project-a "/tmp/project-a/")
        (project-b "/tmp/project-b/")
        (config (list (cons :buffer-name "test-agent")
                      (cons :client-maker
                            (lambda (_buf)
                              (list (cons :command "cat")))))))
    (unwind-protect
        (progn
          ;; Create a buffer from "project B" that Emacs will fall back to
          ;; after the shell buffer is killed.
          (setq other-buffer (get-buffer-create "*project-b-file*"))
          (with-current-buffer other-buffer
            (setq default-directory project-b))
          ;; Create the shell buffer in "project A".
          (setq shell-buffer (get-buffer-create "*test-restart-shell*"))
          (with-current-buffer shell-buffer
            (setq major-mode 'agent-shell-mode)
            (setq default-directory project-a)
            (setq-local agent-shell-session-strategy 'new)
            (setq-local agent-shell--state
                        `((:agent-config . ,config)
                          (:active-requests))))
          ;; Use a hidden frame and swap buffers around
          ;; so that when kill-buffer happens it will fallback to project-b
          ;; rather than the last buffer in the user's frame.
          (with-selected-frame frame
            (switch-to-buffer other-buffer)
            (switch-to-buffer shell-buffer)
            ;; Mock agent-shell--start to capture default-directory
            ;; instead of actually starting a shell.
            (cl-letf (((symbol-function 'agent-shell--start)
                       (lambda (&rest _args)
                         (setq captured-dir default-directory)
                         (get-buffer-create "*test-restart-new-shell*")))
                      ((symbol-function 'shell-maker-set-buffer-name)
                       #'ignore)
                      ((symbol-function 'agent-shell--display-buffer)
                       #'ignore)
                      ((symbol-function 'agent-shell-viewport--show-buffer)
                       #'ignore))
              (agent-shell-restart)))
          (should (equal captured-dir project-a)))
      (when (and frame (frame-live-p frame))
        (delete-frame frame))
      (when (and shell-buffer (buffer-live-p shell-buffer))
        (kill-buffer shell-buffer))
      (when (and other-buffer (buffer-live-p other-buffer))
        (kill-buffer other-buffer))
      (when-let* ((buf (get-buffer "*test-restart-new-shell*")))
        (kill-buffer buf)))))

(ert-deftest agent-shell-sort-sessions-by-recency-test ()
  "Test `agent-shell--sort-sessions-by-recency' ordering."
  ;; Newest `updatedAt' first.
  (should (equal (agent-shell--sort-sessions-by-recency
                  '(((sessionId . "a") (updatedAt . "2024-01-01T00:00:00Z"))
                    ((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))
                    ((sessionId . "c") (updatedAt . "2024-01-15T00:00:00Z"))))
                 '(((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))
                   ((sessionId . "c") (updatedAt . "2024-01-15T00:00:00Z"))
                   ((sessionId . "a") (updatedAt . "2024-01-01T00:00:00Z")))))

  ;; Falls back to `createdAt' when `updatedAt' is missing.
  (should (equal (agent-shell--sort-sessions-by-recency
                  '(((sessionId . "a") (createdAt . "2024-01-01T00:00:00Z"))
                    ((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))))
                 '(((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))
                   ((sessionId . "a") (createdAt . "2024-01-01T00:00:00Z")))))

  ;; Sessions without either timestamp sort last.
  (should (equal (agent-shell--sort-sessions-by-recency
                  '(((sessionId . "a"))
                    ((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))))
                 '(((sessionId . "b") (updatedAt . "2024-02-01T00:00:00Z"))
                   ((sessionId . "a")))))

  ;; Empty input returns empty output.
  (should (equal (agent-shell--sort-sessions-by-recency '()) '())))

(ert-deftest agent-shell--display-attached-files-keeps-point-at-end-test ()
  "Attaching files leaves point at the end when it was already there.

The fragment renders while the submit command is still running, so
auto-scroll can read a stale answer for whether the buffer end is on
screen and leave point at the start of what it just inserted.  Point
elsewhere is left alone, so a user reading further up is not dragged
down."
  (let ((shell-buf (generate-new-buffer " *test-shell*")))
    (unwind-protect
        (with-current-buffer shell-buf
          ;; Enough of a shell for the fragment path: `comint-mode' for the
          ;; markers `shell-maker's' auto-scroll sets, and the mode symbol
          ;; the fragment writer checks.
          (comint-mode)
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buf))
          ;; Displayed, and taller than the window: that is when
          ;; `pos-visible-in-window-p' reports the end off screen and
          ;; auto-scroll leaves point behind.  Undisplayed, the check is
          ;; vacuous and this passes either way.
          (set-window-buffer (selected-window) shell-buf)
          (insert (make-string 200 ?\n))
          ;; The prompt the fragment renders above, which a shell always has
          ;; waiting for input (see `agent-shell-persistent-prompt-enabled').
          (let ((prompt-start (point-max)))
            (insert "Claude> ")
            (setq-local comint-last-prompt (cons (copy-marker prompt-start)
                                                 (copy-marker (point-max)))))
          (goto-char (point-max))
          (agent-shell--display-attached-files (list "/tmp/one.el"))
          (should (eobp))
          ;; Reading further up: point stays put.
          (goto-char (point-min))
          (agent-shell--display-attached-files (list "/tmp/two.el"))
          (should (equal (point) (point-min))))
      (kill-buffer shell-buf))))

(ert-deftest agent-shell--clean-up-tolerates-mode-change-test ()
  "Test `kill-buffer' succeeds after the major mode is manually changed.

`kill-buffer-hook' is permanent-local, so the buffer-local
`agent-shell--clean-up' entry survives a mode change,
and it must handle that cleanly."
  (let ((shell-buf (generate-new-buffer " *test-shell*")))
    (unwind-protect
        (progn
          (with-current-buffer shell-buf
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state
                        (agent-shell--make-state :buffer shell-buf))
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (text-mode))
          (kill-buffer shell-buf)
          (should-not (buffer-live-p shell-buf)))
      (when (buffer-live-p shell-buf)
        (with-current-buffer shell-buf
          (remove-hook 'kill-buffer-hook #'agent-shell--clean-up t))
        (kill-buffer shell-buf)))))

(ert-deftest agent-shell-filter-buffer-substring-copies-rendered-text ()
  "Copying yields the rendered text the in-place renderer left behind.
`agent-shell-markdown-replace-markup' removes markup as it renders, so
the copy path has nothing left to strip."
  (with-temp-buffer
    (insert "Use `foo-bar` and **bold** here.")
    (agent-shell-markdown-replace-markup :complete t)
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "Use foo-bar and bold here."))))

(ert-deftest agent-shell-filter-buffer-substring-drops-properties ()
  "Copying drops every property, so a paste gives plain characters.
Covers the chrome a shell buffer layers on: faces, indent
prefixes that would re-indent the text, mouse pointers, and the UI's own
markers."
  (with-temp-buffer
    (insert (propertize "rendered output"
                        'face 'font-lock-keyword-face
                        'line-prefix "    "
                        'wrap-prefix "    "
                        'pointer 'hand
                        'agent-shell-ui-section 'label-left))
    (let ((copied (agent-shell--filter-buffer-substring (point-min) (point-max)))
          (pos 0))
      (should (equal copied "rendered output"))
      (while (< pos (length copied))
        (should-not (text-properties-at pos copied))
        (setq pos (1+ pos))))))

(ert-deftest agent-shell-buffer-markdown-substring-nests-agent-headings ()
  "A tool call becomes a heading and the agent's headings sit under it.
An agent heading left at its own level would outrank the structure
around it, inverting the pasted document."
  (with-temp-buffer
    (insert "## Section\n\nfile contents\n")
    (agent-shell-markdown-replace-markup :complete t)
    (goto-char (point-min))
    (insert "Read README.org\n\n")
    (put-text-property (point-min) (+ (point-min) 15)
                       'agent-shell-ui-section 'label-left)
    (should (equal (agent-shell--buffer-markdown-substring (point-min) (point-max))
                   "### Read README.org\n\n##### Section\n\nfile contents"))))

(ert-deftest agent-shell-buffer-markdown-substring-keeps-deep-headings-put ()
  "Agent headings already near the floor are left where they are.
Pushing them past `######' would stop them being headings at all, and
flattening them together would silently merge levels."
  (with-temp-buffer
    (insert "###### Deep\n\nbody\n")
    (agent-shell-markdown-replace-markup :complete t)
    (should (equal (agent-shell--buffer-markdown-substring (point-min) (point-max))
                   "###### Deep\n\nbody"))))

(ert-deftest agent-shell-buffer-markdown-substring-marks-unselected-body ()
  "A fragment heading whose body is outside the region keeps its shape."
  (with-temp-buffer
    (insert "Read README.org\n\nfile contents\n")
    (put-text-property (point-min) (+ (point-min) 15)
                       'agent-shell-ui-section 'label-left)
    (should (equal (agent-shell--buffer-markdown-substring (point-min) (+ (point-min) 15))
                   "### Read README.org\n\n..."))))

(ert-deftest agent-shell-filter-buffer-substring-copies-what-chat-mode-shows ()
  "Copying a labelled turn yields the label, not the prompt it covers.
Chat mode renders \"Me\" over the shell prompt, so a copy that returned
the buffer text would carry terminal chrome the user never saw."
  (with-temp-buffer
    (setq-local agent-shell-chat-mode t)
    (let ((inhibit-read-only t))
      (insert "Pi> hello\n")
      (insert (propertize "<shell-maker-end-of-prompt>"
                          'shell-maker--marker t 'invisible t))
      (insert "\nworld\n"))
    (let ((overlay (make-overlay 1 5)))
      (overlay-put overlay 'agent-shell-chat--tag 'me)
      (overlay-put overlay 'display "")
      (overlay-put overlay 'before-string "Me\n\n"))
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "Me\n\nhello\n\nworld\n"))))

(ert-deftest agent-shell-filter-buffer-substring-strips-shell-maker-markers ()
  "Copying drops shell-maker's markers, invisible on screen.
A copy spanning a prompt would otherwise carry text the user never saw."
  (with-temp-buffer
    (let ((inhibit-read-only t))
      (insert "Claude> what is 2+2\n")
      (insert (propertize "<shell-maker-end-of-prompt>"
                          'shell-maker--marker t
                          'invisible t 'field 'output 'read-only t))
      (insert "\n4\n"))
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "Claude> what is 2+2\n\n4\n"))))

(ert-deftest agent-shell-filter-buffer-substring-keeps-marker-shaped-response ()
  "Copying keys on the marker property, not its text.
An agent asked about `<shell-maker-end-of-prompt>' writes those very
characters into its response, and they must survive the copy."
  (with-temp-buffer
    (insert "shell-maker writes <shell-maker-end-of-prompt> after input.")
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "shell-maker writes <shell-maker-end-of-prompt> after input."))))

(ert-deftest agent-shell-filter-buffer-substring-strips-block-quote-prefix ()
  "Copying quoted text drops the \"> \" `agent-shell--block-quote' added."
  (with-temp-buffer
    (insert (agent-shell--block-quote "hello\nworld"))
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "hello\nworld"))))

(ert-deftest agent-shell-filter-buffer-substring-strips-one-quote-level ()
  "Quoting already-quoted text keeps the inner \"> \" on copy."
  (with-temp-buffer
    (insert (agent-shell--block-quote "> hello"))
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "> hello"))))

(ert-deftest agent-shell-filter-buffer-substring-keeps-rendered-block-quote ()
  "Markdown blockquotes copy with their \"> \" so the source round-trips."
  (with-temp-buffer
    (insert "> hello\n")
    (agent-shell-markdown-replace-markup)
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "> hello\n"))))

(ert-deftest agent-shell-filter-buffer-substring-block-quote-copies-alike ()
  "A quoted reply copies the same whatever consumes it.
The `yank-handler' this replaced rewrote text for `yank' only, so the
system clipboard and isearch kept a \"> \" that `C-y' dropped."
  (with-temp-buffer
    (insert (agent-shell--block-quote "hello"))
    (let ((copied (agent-shell--filter-buffer-substring (point-min) (point-max))))
      (should (equal copied "hello"))
      (should (equal (with-temp-buffer
                       (insert-for-yank copied)
                       (buffer-substring-no-properties (point-min) (point-max)))
                     copied)))))

(ert-deftest agent-shell-filter-buffer-substring-handles-reversed-range ()
  "A reversed range yields the same text as the forward one.
START may be greater than END (e.g. a right-to-left mouse selection, or
a kill where mark > point).  Like the stock `buffer-substring', the
result must match the forward range rather than the empty string --
otherwise mouse copy silently yields nothing depending on selection
direction."
  (with-temp-buffer
    (insert "hello world")
    (let ((forward  (agent-shell--filter-buffer-substring (point-min) (point-max)))
          (reversed (agent-shell--filter-buffer-substring (point-max) (point-min))))
      (should (equal forward "hello world"))
      (should (equal reversed forward)))))

(ert-deftest agent-shell-filter-buffer-substring-expands-fold-indicators ()
  "Copying a collapsed section points its fold indicator down.
The hidden body is copied too, so a `▶' would claim the copy hides
content it actually carries."
  (with-temp-buffer
    (insert "▶ Thought\n")
    (put-text-property (point-min) (+ (point-min) 2)
                       'agent-shell-ui-section 'indicator)
    (let ((body-start (point)))
      (insert "So the user wants...")
      (put-text-property body-start (point) 'invisible t))
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "▼ Thought\nSo the user wants..."))))

(ert-deftest agent-shell-filter-buffer-substring-expands-rendered-fragment ()
  "A really rendered collapsed fragment copies the same as an expanded one.
Guards the render path rather than hand-placed properties: a rendered
indicator also carries `read-only', which travels with the copied text
and blocks a naive substitution."
  (let ((collapsed (with-temp-buffer
                     (agent-shell-ui-mode 1)
                     (agent-shell-ui-update-fragment
                      (agent-shell-ui-make-fragment-model
                       :namespace-id "ns" :block-id "1"
                       :label-left "Thought" :body "So the user wants...")
                      :expanded nil :navigation 'always)
                     (agent-shell--filter-buffer-substring (point-min) (point-max))))
        (expanded (with-temp-buffer
                    (agent-shell-ui-mode 1)
                    (agent-shell-ui-update-fragment
                     (agent-shell-ui-make-fragment-model
                      :namespace-id "ns" :block-id "1"
                      :label-left "Thought" :body "So the user wants...")
                     :expanded t :navigation 'always)
                    (agent-shell--filter-buffer-substring (point-min) (point-max)))))
    (should (string-match-p "▼ Thought" collapsed))
    (should (string-match-p "So the user wants\\.\\.\\." collapsed))
    (should (equal collapsed expanded))))

(ert-deftest agent-shell-filter-buffer-substring-keeps-agent-authored-triangles ()
  "Copying leaves a `▶' the agent wrote in its response alone.
Only glyphs the UI tagged as fold indicators are rewritten."
  (with-temp-buffer
    (insert "Press ▶ to play.")
    (should (equal (agent-shell--filter-buffer-substring (point-min) (point-max))
                   "Press ▶ to play."))))

(defvar agent-shell-tests--marked-from nil
  "Point at which the stubbed `shell-maker-mark-output' last ran.")

(defmacro agent-shell-tests--with-fake-output (prompt-pos &rest body)
  "Run BODY in a fake shell buffer whose process mark sits at PROMPT-POS.

Stubs the shell's process so `agent-shell-copy-last-output' can locate
the latest prompt, and stubs `shell-maker-mark-output' to mark from
point to `point-max', recording where point was when it ran in
`agent-shell-tests--marked-from'."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'get-buffer-process)
              (lambda (_buffer) 'fake-process))
             ((symbol-function 'process-mark)
              (lambda (_process) (copy-marker ,prompt-pos)))
             ((symbol-function 'shell-maker-mark-output)
              (lambda ()
                (setq agent-shell-tests--marked-from (point))
                (set-mark (point-max)))))
     ,@body))

(ert-deftest agent-shell-copy-last-output-copies-through-filter ()
  "Copying the last output routes through agent-shell's copy filter.
Asserted via a fold indicator, which the filter rewrites, so this holds
whichever markdown renderer is in use."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local filter-buffer-substring-function #'agent-shell--filter-buffer-substring)
    (insert "▶ Thought\n")
    (put-text-property (point-min) (+ (point-min) 2)
                       'agent-shell-ui-section 'indicator)
    (insert "So the user wants...")
    (agent-shell-tests--with-fake-output (point-min)
      (agent-shell-copy-last-output))
    (should (equal (current-kill 0) "▼ Thought\nSo the user wants..."))))

(ert-deftest agent-shell-copy-last-output-ignores-point ()
  "Copying the last output starts from the latest prompt, not from point.
Scrolling back to read an earlier response must not change which output
this command copies."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "old output\nlatest output")
    (goto-char 3)
    (agent-shell-tests--with-fake-output 12
      (agent-shell-copy-last-output))
    (should (equal agent-shell-tests--marked-from 12))
    (should (equal (current-kill 0) "latest output"))))

(ert-deftest agent-shell-copy-last-output-restores-point-and-mark ()
  "Copying the last output leaves point put and the mark inactive.
Marking the output is an implementation detail of the copy, so it must
not disturb the region the user had (or did not have) selected."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "hello world")
    (goto-char 3)
    (agent-shell-tests--with-fake-output (point-min)
      (agent-shell-copy-last-output))
    (should (equal (point) 3))
    (should-not mark-active)))

(ert-deftest agent-shell-copy-last-output-outside-shell-errors ()
  "Copying the last output outside a shell reports a `user-error'."
  (with-temp-buffer
    (text-mode)
    (should-error (agent-shell-copy-last-output) :type 'user-error)))

(ert-deftest agent-shell-copy-last-output-without-process-errors ()
  "Copying the last output in a shell with no process reports a `user-error'."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (insert "output")
    (should-error (agent-shell-copy-last-output) :type 'user-error)))

(ert-deftest agent-shell-trim-strips-untagged-whitespace ()
  ;; Plain `string-trim'-style behavior when nothing is tagged: outer
  ;; whitespace is removed.
  (should (equal "hello"
                 (agent-shell-trim "\n\n  hello  \n\n"))))

(ert-deftest agent-shell-trim-preserves-tagged-whitespace ()
  ;; A trailing `\\n' tagged with `agent-shell-non-trimmable'
  ;; survives the trim — the renderer's panel padding (top/bottom
  ;; vpad `\\n's around a source block) relies on this so the panel
  ;; doesn't get clipped on the first / last block of a response.
  (let* ((tail (propertize "\n" 'agent-shell-non-trimmable t))
         (s (concat "\n\nhello\n" tail "\n\n")))
    (should (equal "hello\n\n"
                   (substring-no-properties
                    (agent-shell-trim s))))))

(ert-deftest agent-shell-trim-handles-edge-cases ()
  ;; nil input, empty string, and all-whitespace strings.
  (should (null (agent-shell-trim nil)))
  (should (equal "" (agent-shell-trim "")))
  (should (equal "" (agent-shell-trim "\n\n  \t  \n\n"))))

(defun agent-shell-tests--make-session-update (kind text)
  "Build a fake `session/update' notification of KIND with TEXT.
KIND is a sessionUpdate string such as \"user_message_chunk\"."
  `((method . "session/update")
    (params . ((update . ((sessionUpdate . ,kind)
                          (content . ((type . "text")
                                      (text . ,text))))))))
)

(defun agent-shell-tests--pending-restore-prompt-turns (state)
  "Return STATE's pending-restore prompt turns in chronological order.

Each turn is a list of buffered notifications, oldest first.
Empty turns are filtered out."
  (seq-filter #'identity
              (nreverse
               (mapcar #'nreverse
                       (map-elt (map-elt state :pending-restore) :prompt-turns)))))

(ert-deftest agent-shell--pending-restore-groups-notifications-by-prompt-turn ()
  "Test buffered notifications split into per-turn lists.

A new turn begins when a `user_message_chunk' arrives after
agent activity; consecutive user chunks stay in the same turn."
  (let ((state (list (cons :pending-restore (agent-shell--make-pending-restore)))))
    (dolist (notif (list
                    (agent-shell-tests--make-session-update "user_message_chunk" "Hello ")
                    (agent-shell-tests--make-session-update "user_message_chunk" "world")
                    (agent-shell-tests--make-session-update "agent_message_chunk" "Hi ")
                    (agent-shell-tests--make-session-update "agent_message_chunk" "there")
                    (agent-shell-tests--make-session-update "user_message_chunk" "second prompt")
                    (agent-shell-tests--make-session-update "agent_message_chunk" "intermediate")
                    (agent-shell-tests--make-session-update "tool_call" "ignored")
                    (agent-shell-tests--make-session-update "user_message_chunk" "third prompt")
                    (agent-shell-tests--make-session-update "agent_message_chunk" "final answer")))
      (agent-shell--append-restore-notification state notif))
    (let ((prompt-turns (agent-shell-tests--pending-restore-prompt-turns state)))
      (should (= 3 (length prompt-turns)))
      (should (equal (mapcar (lambda (notif)
                               (map-nested-elt notif '(params update sessionUpdate)))
                             (nth 0 prompt-turns))
                     '("user_message_chunk" "user_message_chunk"
                       "agent_message_chunk" "agent_message_chunk")))
      (should (equal (mapcar (lambda (notif)
                               (map-nested-elt notif '(params update sessionUpdate)))
                             (nth 1 prompt-turns))
                     '("user_message_chunk" "agent_message_chunk" "tool_call")))
      (should (equal (mapcar (lambda (notif)
                               (map-nested-elt notif '(params update sessionUpdate)))
                             (nth 2 prompt-turns))
                     '("user_message_chunk" "agent_message_chunk"))))))

(ert-deftest agent-shell--pending-restore-keeps-single-prompt-turn-together ()
  "Test consecutive `user_message_chunk's stay in the same prompt turn."
  (let ((state (list (cons :pending-restore (agent-shell--make-pending-restore)))))
    (dolist (notif (list
                    (agent-shell-tests--make-session-update "user_message_chunk" "Hello ")
                    (agent-shell-tests--make-session-update "user_message_chunk" "world")))
      (agent-shell--append-restore-notification state notif))
    (should (= 1 (length (agent-shell-tests--pending-restore-prompt-turns state))))))

(cl-defun agent-shell-tests--render-pending-restore (&key last-entry-type typed-input undo kill-input)
  "Restore a single replayed turn ending in LAST-ENTRY-TYPE.

Drives `agent-shell--render-pending-restore' as a `session/load' whose
buffered history holds one turn: `agent-shell--replay-turn' is stubbed
to insert that turn's text and leave `:last-entry-type' at
LAST-ENTRY-TYPE, mimicking what the real notification dispatch leaves
behind.

TYPED-INPUT is type-ahead entered at the early prompt before the load
completes.  UNDO undoes once after the replay settles.  KILL-INPUT
runs `comint-kill-input' once it settles, which clears whatever comint
considers unsent input and leaves the rest of the buffer alone.

Returns the resulting buffer string, with the live prompt trailing."
  (let* ((buffer (generate-new-buffer " *agent-shell-restore-test*"))
         (fake-process (start-process "fake-agent" buffer "cat")))
    (set-process-query-on-exit-flag fake-process nil)
    (unwind-protect
        (with-current-buffer buffer
          (comint-mode)
          (setq-local comint-prompt-regexp "^Claude> ")
          (buffer-enable-undo)
          (let ((state (list (cons :buffer (current-buffer))
                             (cons :active-requests nil)
                             (cons :last-entry-type nil)
                             (cons :pending-restore
                                   (agent-shell--make-pending-restore)))))
            (agent-shell--append-restore-notification
             state (agent-shell-tests--make-session-update "user_message_chunk" "Hello"))
            (cl-letf (((symbol-function 'shell-maker--process) (lambda () fake-process))
                      ((symbol-function 'agent-shell--create-bootstrapping-placeholders)
                       #'ignore)
                      ;; Emitting reads shell state, which this bare
                      ;; comint buffer has no business carrying.
                      ((symbol-function 'agent-shell--emit-event) #'ignore)
                      ((symbol-function 'agent-shell--effective-restore-verbosity)
                       (lambda (_state) 'last))
                      ((symbol-function 'agent-shell--replay-turn)
                       (lambda (state turn)
                         ;; An empty turn dispatches nothing, as the real
                         ;; replay of a skipped turn's session state may.
                         (when turn
                           (should-not (shell-maker--should-auto-scroll-p))
                           (let ((inhibit-read-only t))
                             (goto-char (point-max))
                             (insert "Claude> replayed"))
                           (map-put! state :last-entry-type last-entry-type)))))
              ;; A live prompt awaiting input, emitted the way shell-maker
              ;; emits it before the load completes, so `comint-last-prompt'
              ;; and the process mark start out where a real shell leaves
              ;; them: replayed history lands above the prompt and
              ;; type-ahead after it, with the mark in between.
              (shell-maker--output-filter fake-process "Claude> ")
              (goto-char (point-max))
              (when typed-input
                (insert typed-input)
                (undo-boundary))
              (agent-shell--render-pending-restore state)
              (when undo
                ;; Stands in for the command loop, which boundaries the
                ;; undo list before running the undo command.
                (undo-boundary)
                (undo))
              (when kill-input
                (comint-kill-input)))
            (buffer-substring-no-properties (point-min) (point-max))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (kill-buffer buffer))))

(ert-deftest agent-shell--render-pending-restore-closes-trailing-user-prompt-test ()
  "Test a replay ending on a user prompt is closed above the live prompt.
Regression: restoring a session whose last turn is a user message (an
interrupted request, whose final entry is the interruption notice) left
the turn open.  The live prompt then rendered on the same line as the
restored user text, and the next unrelated notification emitted the
end-of-prompt marker unnarrowed, landing it after the live prompt."
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "user_message_chunk")
                 (concat "Claude> replayed<shell-maker-end-of-prompt>\n\n"
                         "Claude> ")))
  ;; A replay ending on agent output was already closed while replaying,
  ;; so nothing is appended.
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "agent_message_chunk")
                 "Claude> replayedClaude> ")))

(ert-deftest agent-shell--render-pending-restore-undoes-type-ahead-only-test ()
  "Test undo after a restore removes type-ahead and nothing else.
Regression: replay lands above the early prompt, pushing type-ahead
down without adjusting the undo entries recorded for it (Emacs doesn't
adjust the absolute positions they hold).  Undo deleted a stretch of
restored history instead of what was typed."
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "agent_message_chunk"
                  :typed-input "hi there")
                 "Claude> replayedClaude> hi there"))
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "agent_message_chunk"
                  :typed-input "hi there"
                  :undo t)
                 "Claude> replayedClaude> ")))

(ert-deftest agent-shell--render-pending-restore-keeps-type-ahead-editable-test ()
  "Test type-ahead is still comint's input after a restore.
A replay ending on a user turn closes it with shell-maker's
end-of-prompt marker, emitted under the narrowing that ends before the
live prompt.  The process mark must come back to the prompt's end: at
the prompt's start the `PROMPT> ' text joins the next message, and past
the type-ahead comint reads what was typed as output, so
`comint-kill-input' deletes nothing and submitting sends an empty
message."
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "user_message_chunk"
                  :typed-input "hi there"
                  :kill-input t)
                 (concat "Claude> replayed<shell-maker-end-of-prompt>\n\n"
                         "Claude> ")))
  ;; With an empty input area the mark still lands past the `PROMPT> '
  ;; text, so it's never captured as input.
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "user_message_chunk"
                  :kill-input t)
                 (concat "Claude> replayed<shell-maker-end-of-prompt>\n\n"
                         "Claude> ")))
  ;; A replay ending on agent output emits no marker, so nothing moves
  ;; the mark off the prompt to begin with.
  (should (equal (agent-shell-tests--render-pending-restore
                  :last-entry-type "agent_message_chunk"
                  :typed-input "hi there"
                  :kill-input t)
                 "Claude> replayedClaude> ")))

(ert-deftest agent-shell--use-session-load-p-modes ()
  "Test `agent-shell--use-session-load-p' across verbosity/protocol combinations."
  ;; `last' mode forces session/load when supported
  (let ((agent-shell-session-restore-verbosity 'last))
    (should (agent-shell--use-session-load-p
             '((:supports-session-load . t)
               (:supports-session-resume . t))))
    ;; `last' falls back to resume when load unsupported
    (should-not (agent-shell--use-session-load-p
                 '((:supports-session-load . nil)
                   (:supports-session-resume . t)))))
  ;; `full' mode forces session/load when supported
  (let ((agent-shell-session-restore-verbosity 'full))
    (should (agent-shell--use-session-load-p
             '((:supports-session-load . t)
               (:supports-session-resume . t)))))
  ;; `minimal' mode prefers resume when available
  (let ((agent-shell-session-restore-verbosity 'minimal))
    (should-not (agent-shell--use-session-load-p
                 '((:supports-session-load . t)
                   (:supports-session-resume . t))))
    ;; `minimal' falls back to load when resume unavailable
    (should (agent-shell--use-session-load-p
             '((:supports-session-load . t)
               (:supports-session-resume . nil))))))

(ert-deftest agent-shell--initiate-session-summary-mode-uses-session-load ()
  "Test that `last' verbosity bypasses `session/resume' in favor of `session/load'."
  (with-temp-buffer
    (let* ((agent-shell-session-strategy 'latest)
           (agent-shell-session-restore-verbosity 'last)
           (requests '())
           (session-init-called nil)
           (state (list (cons :buffer (current-buffer))
                        (cons :client 'test-client)
                        (cons :session (list (cons :id nil)
                                             (cons :mode-id nil)
                                             (cons :modes nil)))
                        (cons :supports-session-list t)
                        (cons :supports-session-load t)
                        (cons :supports-session-resume t)
                        (cons :pending-restore nil)
                        (cons :active-requests nil)
                        (cons :event-subscriptions nil))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest _args) nil))
                ((symbol-function 'agent-shell--update-header-and-mode-line)
                 (lambda () nil))
                ((symbol-function 'agent-shell-cwd)
                 (lambda () "/tmp"))
                ((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'agent-shell--mcp-servers)
                 (lambda () []))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (push args requests)
                   (let* ((request (plist-get args :request))
                          (method (map-elt request :method)))
                     (pcase method
                       ("session/list"
                        (funcall (plist-get args :on-success)
                                 '((sessions . [((sessionId . "session-abc")
                                                 (cwd . "/tmp")
                                                 (title . "Some session"))]))))
                       ("session/load"
                        (funcall (plist-get args :on-success) '()))
                       (_ (error "Unexpected method: %s" method)))))))
        (agent-shell--initiate-session
         :shell-buffer (current-buffer)
         :on-session-init (lambda ()
                            (setq session-init-called t)))
        (should (equal (mapcar (lambda (req)
                                 (map-elt (plist-get req :request) :method))
                               (nreverse requests))
                       '("session/list" "session/load")))
        (should session-init-called)
        (should-not (map-elt agent-shell--state :pending-restore))))))

(ert-deftest agent-shell-viewport-next-page-navigates-from-current-prompt-begin-test ()
  "Test `agent-shell-viewport-next-page' navigates from the current prompt.

When the shell point sits mid-interaction (e.g. after switching to the
viewport without repositioning), navigation must start from the current
interaction's prompt begin, otherwise a backward step lands on the
current interaction instead of the previous one."
  (let ((shell-buffer (generate-new-buffer " *agent-shell shell*"))
        (viewport-buffer (generate-new-buffer " *agent-shell shell* [viewport]"))
        (navigated-from nil)
        (prompt-begin nil))
    (unwind-protect
        (progn
          (with-current-buffer shell-buffer
            (insert "line one\nprompt two line\nresponse line three\nmore content")
            (goto-char (point-min))
            (forward-line 1)
            (setq prompt-begin (point))
            ;; Point sits mid/after the interaction, not at the prompt begin.
            (goto-char (point-max)))
          (with-current-buffer viewport-buffer
            (cl-letf (((symbol-function 'agent-shell-viewport--update-header)
                       (lambda () nil)))
              (agent-shell-viewport-view-mode)))
          (with-current-buffer viewport-buffer
            (cl-letf (((symbol-function 'agent-shell-viewport--busy-p)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-viewport--shell-buffer)
                       (lambda (&rest _) shell-buffer))
                      ((symbol-function 'agent-shell-viewport--position)
                       (lambda (&rest _) '((:current . 2) (:total . 2))))
                      ((symbol-function 'shell-maker--prompt-begin-position)
                       (lambda () prompt-begin))
                      ((symbol-function 'comint-previous-prompt)
                       (lambda (&rest _) (forward-line -1)))
                      ((symbol-function 'shell-maker-next-command-and-response)
                       (lambda (_backwards &rest _)
                         (setq navigated-from (point))
                         '("prompt two" . "response")))
                      ((symbol-function 'agent-shell-viewport--initialize)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-viewport--update-header)
                       (lambda () nil)))
              (agent-shell-viewport-next-page :backwards t)
              (should (equal navigated-from prompt-begin)))))
      (kill-buffer viewport-buffer)
      (kill-buffer shell-buffer))))

(cl-defun agent-shell-viewport-tests--with-page-steps
    (&key entries position snapshot body)
  "Run BODY in a view-mode viewport that can step through ENTRIES.
Each step hands out the next of ENTRIES, a list of (prompt . response),
and returns nil once they run out, the way
`shell-maker-next-command-and-response' does at the end of history.
POSITION is the stubbed `agent-shell-viewport--position' alist, and
SNAPSHOT the compose snapshot parked before BODY runs.  Returns an alist
of :steps (how many steps were taken), :directions (the BACKWARDS
argument each step saw), :initialized (the keyword plist passed to
`agent-shell-viewport--initialize'), :entered-edit (whether the compose
page was opened) and :snapshot-after (the snapshot left behind)."
  (let ((shell-buffer (generate-new-buffer " *agent-shell shell*"))
        (viewport-buffer (generate-new-buffer " *agent-shell shell* [viewport]"))
        (remaining entries)
        (directions nil)
        (steps 0)
        (initialized nil)
        (entered-edit nil))
    (unwind-protect
        (progn
          (with-current-buffer shell-buffer
            (insert "page one\npage two\npage three\npage four\n")
            ;; Mid-buffer, so the stubbed comint prompt motion below has
            ;; somewhere to move in either direction.
            (goto-char (point-min))
            (forward-line 2))
          (with-current-buffer viewport-buffer
            (cl-letf (((symbol-function 'agent-shell-viewport--update-header)
                       (lambda () nil)))
              (agent-shell-viewport-view-mode)))
          (with-current-buffer viewport-buffer
            (setq-local agent-shell-viewport--compose-snapshot snapshot)
            (cl-letf (((symbol-function 'agent-shell-viewport--busy-p)
                       (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-viewport--shell-buffer)
                       (lambda (&rest _) shell-buffer))
                      ((symbol-function 'agent-shell-viewport--position)
                       (lambda (&rest _)
                         (or position '((:current . 2) (:total . 4)))))
                      ((symbol-function 'shell-maker--prompt-begin-position)
                       (lambda () (line-beginning-position)))
                      ((symbol-function 'comint-next-prompt)
                       (lambda (&rest _) (forward-line 1)))
                      ((symbol-function 'comint-previous-prompt)
                       (lambda (&rest _) (forward-line -1)))
                      ((symbol-function 'shell-maker-next-command-and-response)
                       (lambda (step-backwards &rest _)
                         (push step-backwards directions)
                         (when remaining
                           (setq steps (1+ steps))
                           (pop remaining))))
                      ((symbol-function 'agent-shell-viewport-edit-mode)
                       (lambda ()
                         (setq entered-edit t)
                         ;; Real edit mode makes the buffer writable, which
                         ;; the snapshot restore below relies on.
                         (setq-local buffer-read-only nil)))
                      ((symbol-function 'agent-shell-viewport--initialize)
                       (lambda (&rest args) (setq initialized args)))
                      ((symbol-function 'agent-shell-viewport--update-header)
                       (lambda () nil)))
              (funcall body)
              `((:steps . ,steps)
                (:directions . ,(nreverse directions))
                (:initialized . ,initialized)
                (:entered-edit . ,entered-edit)
                (:snapshot-after . ,agent-shell-viewport--compose-snapshot)))))
      (kill-buffer viewport-buffer)
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-viewport-next-page-jumps-n-pages-test ()
  "Test `agent-shell-viewport-next-page' moves N interactions.

N=2 takes two forward steps and shows the interaction reached last, not
the one after a single step."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three") ("page four" . "four"))
                 :body (lambda () (agent-shell-viewport-next-page :n 2)))))
    (should (equal (map-elt result :steps) 2))
    (should (equal (map-elt result :directions) '(nil nil)))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page four" :response "four")))))

(ert-deftest agent-shell-viewport-previous-page-jumps-n-pages-test ()
  "Test `agent-shell-viewport-previous-page' moves N interactions back.

N=2 takes two backward steps.  A numeric prefix argument supplies the
same N."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page two" . "two") ("page one" . "one"))
                 :body (lambda () (agent-shell-viewport-previous-page 2)))))
    (should (equal (map-elt result :steps) 2))
    (should (equal (map-elt result :directions) '(t t)))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page one" :response "one"))))
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page two" . "two") ("page one" . "one"))
                 :body (lambda ()
                         (let ((current-prefix-arg 2))
                           (call-interactively
                            #'agent-shell-viewport-previous-page))))))
    (should (equal (map-elt result :steps) 2))))

(ert-deftest agent-shell-viewport-next-page-without-n-moves-one-page-test ()
  "Test paging with no prefix argument still moves a single interaction."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three") ("page four" . "four"))
                 :body (lambda () (agent-shell-viewport-next-page)))))
    (should (equal (map-elt result :steps) 1))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page three" :response "three")))))

(ert-deftest agent-shell-viewport-next-page-n-stops-at-last-reachable-page-test ()
  "Test an N larger than the remaining history pages as far as it can.

Two interactions remain and N=5, so with no draft parked it stops on
the last one rather than refusing to move."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three") ("page four" . "four"))
                 :body (lambda () (agent-shell-viewport-next-page :n 5)))))
    (should (equal (map-elt result :steps) 2))
    (should-not (map-elt result :entered-edit))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page four" :response "four")))))

(ert-deftest agent-shell-viewport-next-page-n-past-last-enters-compose-test ()
  "Test a prefix jump running past the newest interaction opens the draft.

Pressing the key three times from page 2 of 4 would show pages 3 and 4
and then restore the parked draft, so C-u 3 must land there too."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three") ("page four" . "four"))
                 :snapshot '((:content . "draft") (:location . 1))
                 :body (lambda () (agent-shell-viewport-next-page :n 3)))))
    (should (equal (map-elt result :steps) 2))
    (should (map-elt result :entered-edit))
    (should-not (map-elt result :snapshot-after))))

(ert-deftest agent-shell-viewport-next-page-n-from-last-page-enters-compose-test ()
  "Test a prefix jump from the newest interaction opens the draft.

Already being on the last page, there is nothing to step through, so
any N restores the parked draft the way a plain step does."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three"))
                 :position '((:current . 4) (:total . 4))
                 :snapshot '((:content . "draft") (:location . 1))
                 :body (lambda () (agent-shell-viewport-next-page :n 3)))))
    (should (equal (map-elt result :steps) 0))
    (should (map-elt result :entered-edit))
    (should-not (map-elt result :snapshot-after))))

(ert-deftest agent-shell-viewport-next-page-negative-n-moves-backwards-test ()
  "Test a negative N reverses `agent-shell-viewport-next-page'.

Emacs motion commands read a negative prefix argument as the same
motion the other way, so C-u -2 f steps back twice."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page one" . "one") ("page zero" . "zero"))
                 :body (lambda () (agent-shell-viewport-next-page :n -2)))))
    (should (equal (map-elt result :steps) 2))
    (should (equal (map-elt result :directions) '(t t)))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page zero" :response "zero")))))

(ert-deftest agent-shell-viewport-previous-page-negative-n-moves-forwards-test ()
  "Test a negative N reverses `agent-shell-viewport-previous-page'.

C-u -2 b steps forward twice, mirroring the forward command."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three") ("page four" . "four"))
                 :body (lambda () (agent-shell-viewport-previous-page -2)))))
    (should (equal (map-elt result :steps) 2))
    (should (equal (map-elt result :directions) '(nil nil)))
    (should (equal (map-elt result :initialized)
                   '(:prompt "page four" :response "four")))))

(ert-deftest agent-shell-viewport-next-page-zero-n-does-nothing-test ()
  "Test a zero N leaves the viewport where it is.

Sitting on the newest interaction with a draft parked, C-u 0 f must not
step, re-render, or consume the snapshot the way a plain step would."
  (let ((result (agent-shell-viewport-tests--with-page-steps
                 :entries '(("page three" . "three"))
                 :position '((:current . 4) (:total . 4))
                 :snapshot '((:content . "draft") (:location . 1))
                 :body (lambda () (agent-shell-viewport-next-page :n 0)))))
    (should (equal (map-elt result :steps) 0))
    (should-not (map-elt result :initialized))
    (should-not (map-elt result :entered-edit))
    (should (equal (map-elt result :snapshot-after)
                   '((:content . "draft") (:location . 1))))))

(ert-deftest agent-shell-viewport-initialize-rerenders-header-position-test ()
  "Test `agent-shell-viewport--initialize' re-renders the header position.

A stale cached position must not survive a content refresh, otherwise
the header shows a position that doesn't match the displayed
interaction (e.g. \"1/2\" after switching to the latest interaction)."
  (let ((viewport-buffer (generate-new-buffer " *agent-shell shell* [viewport]"))
        (shell-buffer (generate-new-buffer " *agent-shell shell*"))
        (rendered-position nil))
    (unwind-protect
        (with-current-buffer viewport-buffer
          (cl-letf (((symbol-function 'agent-shell-viewport--update-header)
                     (lambda () nil)))
            (agent-shell-viewport-view-mode))
          ;; Seed a stale cached position.
          (setq agent-shell-viewport--position-cache '((:current . 1) (:total . 2)))
          (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
                     (lambda (&rest _) shell-buffer))
                    ((symbol-function 'shell-maker-history-position)
                     (lambda () '((:current . 2) (:total . 2))))
                    ((symbol-function 'agent-shell-viewport--update-header)
                     (lambda ()
                       (setq rendered-position (agent-shell-viewport--position)))))
            (agent-shell-viewport--initialize :prompt "p" :response "r")
            (should (equal rendered-position '((:current . 2) (:total . 2))))))
      (kill-buffer viewport-buffer)
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-viewport--position-without-shell-buffer-test ()
  "Test `agent-shell-viewport--position' returns nil without a shell buffer."
  (let ((viewport-buffer (generate-new-buffer " *agent-shell killed shell* [viewport]")))
    (unwind-protect
        (with-current-buffer viewport-buffer
          (cl-letf (((symbol-function 'agent-shell-viewport--update-header)
                     (lambda () nil)))
            (agent-shell-viewport-view-mode))
          (should-not (agent-shell-viewport--shell-buffer))
          (should-not (agent-shell-viewport--position :force-refresh t)))
      (kill-buffer viewport-buffer))))

(ert-deftest agent-shell-viewport-initialize-restores-running-command-preview-test ()
  "Restore the preview on viewport reopen and refresh only while the command runs."
  (let* ((shell (generate-new-buffer " *preview shell*"))
         (state (agent-shell--make-state :buffer shell))
         viewport response)
    (unwind-protect
        (progn
          (map-put! state :request-count 1)
          (map-put! state :active-requests '(prompt))
          (agent-shell--save-tool-call
           state "cmd" '((:group-id . "g") (:kind . "execute")
                           (:status . "in_progress") (:command . "sleep 3")))
          (with-current-buffer shell
            (setq-local agent-shell--state state
                        agent-shell-activity-group-expand-by-default 'preview)
            (agent-shell-ui-mode 1)
            (agent-shell-ui-update-fragment
             (agent-shell-ui-make-fragment-model
              :namespace-id 1 :block-id "cmd" :group-id "g" :group-label "Run a command"
              :group-expanded nil :label-left "Command" :body "sleep 3"))
            (setq response (buffer-string)))
          (cl-letf (((symbol-function 'agent-shell-viewport--position) #'ignore)
                    ((symbol-function 'agent-shell-viewport--update-header) #'ignore))
            (setq viewport (agent-shell-viewport--buffer :shell-buffer shell))
            (with-current-buffer viewport
              (agent-shell-viewport-view-mode)
              (cl-flet ((reopen ()
                          (agent-shell-viewport--initialize :response response)
                          (agent-shell-ui--group-preview-overlay
                           (map-elt (agent-shell-ui--group-header-range "1-g") :start))))
                (dotimes (_ 2)
                  (should (equal (overlay-get (reopen) 'after-string) " · sleep 3")))
                ;; A cancelled turn can retain an unfinished tool's record.
                (map-put! state :active-requests nil)
                (should-not (reopen))
                (map-put! state :active-requests '(prompt))
                (agent-shell--save-tool-call state "cmd" '((:status . "completed")))
                (should-not (reopen))))))
      (when (buffer-live-p viewport)
        (kill-buffer viewport))
      (kill-buffer shell))))

(ert-deftest agent-shell-viewport--initialize-overrides-prompt-font-lock-face-test ()
  "The echoed viewport prompt must override copied input font-lock faces."
  (let ((agent-shell-header-style 'text)
        (agent-shell-file-completion-enabled nil)
        (prompt (propertize "Claude> inspect"
                            'font-lock-face 'comint-highlight-input)))
    (with-temp-buffer
      (let ((viewport-buffer (current-buffer)))
        (cl-letf (((symbol-function 'agent-shell-viewport--position)
                   (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell-viewport--shell-buffer)
                   (lambda (&rest _) viewport-buffer))
                  ((symbol-function 'agent-shell-viewport--update-header)
                   (lambda (&rest _))))
          (agent-shell-viewport-view-mode)
          (agent-shell-viewport--initialize :prompt prompt)
          (let ((prompt-start (agent-shell-viewport--prompt-start)))
            (should (eq (get-text-property prompt-start 'face)
                        'agent-shell-viewport-prompt))
            (should (eq (get-text-property prompt-start 'font-lock-face)
                        'agent-shell-viewport-prompt))))))))

(ert-deftest agent-shell-viewport-edit-mode-starts-with-empty-undo-history-test ()
  "Undo in compose must not bring back pages shown in view mode.

Major-mode changes keep `buffer-undo-list', so each view page's
`erase-buffer' and insert stayed undoable after switching to compose."
  (let ((agent-shell-file-completion-enabled nil)
        (viewport-buffer (generate-new-buffer "*agent-shell undo test* [viewport]")))
    (unwind-protect
        (with-current-buffer viewport-buffer
          (cl-letf (((symbol-function 'agent-shell-viewport--position)
                     (lambda (&rest _) nil))
                    ((symbol-function 'agent-shell-viewport--update-header)
                     (lambda (&rest _))))
            (buffer-enable-undo)
            (agent-shell-viewport-view-mode)
            (agent-shell-viewport--initialize :prompt "page 1\n" :response "one")
            (undo-boundary)
            (agent-shell-viewport--initialize :prompt "page 2\n" :response "two")
            (undo-boundary)
            (agent-shell-viewport-edit-mode)
            (agent-shell-viewport--initialize)
            (undo-boundary)
            (setq last-command nil)
            (should-error (undo) :type 'user-error)
            (should (string-empty-p (buffer-string)))
            ;; Typing in compose stays undoable.
            (insert "draft")
            (undo-boundary)
            (setq last-command nil)
            (undo)
            (should (string-empty-p (buffer-string)))))
      (kill-buffer viewport-buffer))))

(ert-deftest agent-shell-viewport--show-buffer-displays-after-populating-test ()
  "The display action sees the viewport's compose content, not stale content.

Display actions sizing the window to its buffer (e.g. a `window-height'
function calling `fit-window-to-buffer') otherwise measure a page left
over from view mode."
  (let* ((agent-shell-file-completion-enabled nil)
         (shell-buffer (generate-new-buffer "*agent-shell display test*"))
         (viewport-buffer (generate-new-buffer "*agent-shell display test* [viewport]"))
         (seen nil)
         (agent-shell-display-action
          `(display-buffer-at-bottom
            (window-height
             . ,(lambda (window)
                  (with-current-buffer (window-buffer window)
                    (setq seen `((:mode . ,major-mode)
                                 (:content . ,(buffer-string))))))))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
                   (lambda (&rest _) viewport-buffer))
                  ((symbol-function 'agent-shell-viewport--busy-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell-viewport--position)
                   (lambda (&rest _) nil))
                  ((symbol-function 'agent-shell-viewport--update-header)
                   (lambda (&rest _))))
          (with-current-buffer viewport-buffer
            (agent-shell-viewport-view-mode)
            (agent-shell-viewport--initialize :prompt "old prompt\n" :response "old response"))
          (save-window-excursion
            (agent-shell-viewport--show-buffer :append "some context"
                                               :shell-buffer shell-buffer))
          (should (eq (map-elt seen :mode) 'agent-shell-viewport-edit-mode))
          (should (string-match-p "some context" (map-elt seen :content)))
          (should-not (string-match-p "old response" (map-elt seen :content))))
      (kill-buffer viewport-buffer)
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--refresh-session-title-skips-when-list-unsupported ()
  "Test `agent-shell--refresh-session-title' sends no request without `list'.

Agents that don't advertise the `list' session capability (e.g. Cline)
would otherwise get a `session/list' request on every turn, failing
with \"Method not found\"."
  (with-temp-buffer
    (let ((request-sent nil)
          (state (list (cons :client 'test-client)
                       (cons :supports-session-list nil)
                       (cons :session (list (cons :id "session-123"))))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'acp-send-request)
                 (lambda (&rest _args)
                   (setq request-sent t))))
        (agent-shell--refresh-session-title)
        (should-not request-sent)))))

(ert-deftest agent-shell--refresh-session-title-fetches-when-list-supported ()
  "Test `agent-shell--refresh-session-title' sends `session/list' when supported."
  (with-temp-buffer
    (let ((sent-method nil)
          (state (list (cons :client 'test-client)
                       (cons :supports-session-list t)
                       (cons :session (list (cons :id "session-123"))))))
      (setq-local agent-shell--state state)
      (cl-letf (((symbol-function 'agent-shell--resolve-path)
                 (lambda (path) path))
                ((symbol-function 'acp-send-request)
                 (lambda (&rest args)
                   (setq sent-method (map-elt (plist-get args :request) :method)))))
        (agent-shell--refresh-session-title)
        (should (equal sent-method "session/list"))))))

;;; Tests for agent-shell--activity-group-id

(ert-deftest agent-shell--activity-group-id-groups-consecutive-runs-test ()
  "Consecutive tool calls share a group; an interruption starts a new one.
A tool's group is assigned once and reused, so a later update keeps it even
if a message streamed in between."
  (let ((state (list (cons :last-entry-type nil)
                     (cons :activity-group-count 0)
                     (cons :tool-calls nil))))
    ;; First tool call after a non-tool entry -> group 1.
    (should (equal "activity-1" (agent-shell--activity-group-id state "a")))
    (map-put! state :last-entry-type "tool_call")
    ;; A second consecutive tool call joins the same group.
    (should (equal "activity-1" (agent-shell--activity-group-id state "b")))
    (map-put! state :last-entry-type "tool_call_update")
    ;; A message interrupts the run...
    (map-put! state :last-entry-type "agent_message_chunk")
    ;; ...but an update to an existing tool reuses its stored group.
    (should (equal "activity-1" (agent-shell--activity-group-id state "a")))
    ;; A brand-new tool after the message starts a fresh group.
    (should (equal "activity-2" (agent-shell--activity-group-id state "c")))))

(cl-defun agent-shell-tests--message-chunk-fragments (&key chunks)
  "Drive `agent-shell--on-notification' with CHUNKS and return the fragments.

CHUNKS is a list of (MESSAGE-ID . TEXT) pairs (MESSAGE-ID may be nil).
Between successive chunks `:last-entry-type' is left as-is, reproducing an
interleaved entry that failed to advance it.  Returns a list of
\(BLOCK-ID . CREATE-NEW) as passed to `agent-shell--update-fragment'."
  (let ((agent-shell--stream-render-interval nil)
        (state (list (cons :last-entry-type nil)
                     (cons :last-agent-message-id nil)
                     (cons :chunked-group-count 0)
                     (cons :active-requests t)
                     (cons :pending-restore nil)
                     (cons :last-activity-time nil)
                     (cons :buffer nil)))
        (calls '()))
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args)
                 (push (cons (plist-get args :block-id) (plist-get args :create-new)) calls)))
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell--active-requests-p) (lambda (&rest _) t))
              ((symbol-function 'agent-shell--content-block-to-markdown)
               (lambda (block) (map-elt block 'text)))
              ((symbol-function 'agent-shell--indent-markdown-headers) #'identity))
      (dolist (chunk chunks)
        (agent-shell--on-notification
         :state state
         :acp-notification
         `((method . "session/update")
           (params (update (sessionUpdate . "agent_message_chunk")
                           (messageId . ,(car chunk))
                           (content (type . "text") (text . ,(cdr chunk)))))))))
    (nreverse calls)))

(ert-deftest agent-shell--message-chunk-distinct-message-ids-dont-coalesce-test ()
  "Distinct message ids form separate fragments.
They do so even when an interleaved entry left `:last-entry-type'
unadvanced.  Regression for glued messages like \"Emacs:The GUI Emacs\":
two turns whose text merged into one block."
  (let ((calls (agent-shell-tests--message-chunk-fragments
                :chunks '(("msg_A" . "user's Emacs:")
                          ("msg_B" . "The GUI Emacs")))))
    ;; Different messageIds -> different block-ids, each a new fragment.
    (should (equal "msg_A-agent_message_chunk" (car (nth 0 calls))))
    (should (equal "msg_B-agent_message_chunk" (car (nth 1 calls))))
    (should (cdr (nth 1 calls)))))

(ert-deftest agent-shell--message-chunk-same-message-id-appends-test ()
  "Chunks sharing a `messageId' stream into one fragment (append, not new)."
  (let ((calls (agent-shell-tests--message-chunk-fragments
                :chunks '(("msg_A" . "Hello ") ("msg_A" . "world")))))
    (should (equal "msg_A-agent_message_chunk" (car (nth 0 calls))))
    (should (equal "msg_A-agent_message_chunk" (car (nth 1 calls))))
    ;; First chunk creates the fragment; the second appends to it.
    (should (cdr (nth 0 calls)))
    (should-not (cdr (nth 1 calls)))))

(ert-deftest agent-shell--message-chunk-without-message-id-limitation-test ()
  "Document the `messageId' requirement for `agent_message_chunk' updates.

`messageId' is the only reliable message boundary.  When it is absent
\(older agents omit it) the handler falls back to `:last-entry-type': a
new fragment starts only when the previous rendered entry was not itself
a message chunk.  So two `agent_message_chunk' updates that are NOT
separated by a run-advancing entry -- e.g. only a `usage_update', which
does not touch `:last-entry-type', sits between them -- coalesce into one
fragment even if the agent meant them as distinct messages.  Agents that
emit `messageId' avoid this; those that omit it remain exposed."
  (let ((calls (agent-shell-tests--message-chunk-fragments
                ;; Two chunks the agent could mean as distinct messages;
                ;; with no `messageId' and nothing advancing the run
                ;; between them, they cannot be told apart.
                :chunks '((nil . "Hello ") (nil . "world")))))
    ;; Same block-id, second appends -> one merged fragment (the limitation).
    (should (equal "1-agent_message_chunk" (car (nth 0 calls))))
    (should (equal "1-agent_message_chunk" (car (nth 1 calls))))
    (should (cdr (nth 0 calls)))
    (should-not (cdr (nth 1 calls)))))

(ert-deftest agent-shell--activity-group-current-id-shares-run-with-thoughts-test ()
  "Thoughts and tool calls share one activity run; a message breaks it.
A thought between tool calls keeps the group open (it is part of the same
agent activity), while an `agent_message_chunk' starts a fresh group."
  (let ((state (list (cons :last-entry-type nil)
                     (cons :activity-group-count 0))))
    ;; First entry of a run -> group 1.
    (should (equal "activity-1" (agent-shell--activity-group-current-id state)))
    ;; A thought after a tool call stays in the same group.
    (map-put! state :last-entry-type "tool_call")
    (should (equal "activity-1" (agent-shell--activity-group-current-id state)))
    ;; Streamed thought chunks keep the same group.
    (map-put! state :last-entry-type "agent_thought_chunk")
    (should (equal "activity-1" (agent-shell--activity-group-current-id state)))
    ;; A tool call after a thought still shares the group.
    (should (equal "activity-1" (agent-shell--activity-group-current-id state)))
    ;; A message breaks the run -> fresh group.
    (map-put! state :last-entry-type "agent_message_chunk")
    (should (equal "activity-2" (agent-shell--activity-group-current-id state)))))

(ert-deftest agent-shell--activity-group-initial-expanded-test ()
  "The group expanded initial predicate."
  (dolist (case '((nil . nil)
                  (preview . nil)
                  (t . t)
                  (custom-non-nil . t)
                  ;; `latest' groups are born expanded and folded once done.
                  (latest . t)))
    (let ((agent-shell-activity-group-expand-by-default (car case)))
      (should (eq (cdr case)
                  (agent-shell--activity-group-initial-expanded-p))))))

(ert-deftest agent-shell--sync-activity-group-fold-test ()
  "`latest' keeps only the agent's current activity group expanded."
  (let ((collapsed '())
        (state (list (cons :activity-group-count 1)
                     (cons :request-count 3)
                     (cons :expanded-activity-group nil))))
    (cl-letf (((symbol-function 'agent-shell--collapse-fragment-group)
               (lambda (&rest args)
                 (push (cons (plist-get args :namespace-id)
                             (plist-get args :block-id))
                       collapsed))))
      ;; Other policies never fold anything.
      (dolist (policy '(nil preview t))
        (let ((agent-shell-activity-group-expand-by-default policy))
          (agent-shell--sync-activity-group-fold :state state :group-id "activity-1")
          (should-not collapsed)
          (should-not (map-elt state :expanded-activity-group))))
      (let ((agent-shell-activity-group-expand-by-default 'latest))
        ;; The current run is recorded, with nothing to fold yet.
        (agent-shell--sync-activity-group-fold :state state :group-id "activity-1")
        (should-not collapsed)
        (should (equal '((:namespace-id . 3) (:group-id . "activity-1"))
                       (map-elt state :expanded-activity-group)))
        ;; Further members of the same run leave it expanded.
        (agent-shell--sync-activity-group-fold :state state :group-id "activity-1")
        (should-not collapsed)
        ;; The agent moves on: the previous run folds away.
        (map-put! state :activity-group-count 2)
        (agent-shell--sync-activity-group-fold :state state :group-id "activity-2")
        (should (equal '((3 . "activity-1")) collapsed))
        (should (equal "activity-2"
                       (map-nested-elt state '(:expanded-activity-group :group-id))))
        ;; A late update to the earlier run neither re-expands it nor folds
        ;; the run the agent is currently in.
        (setq collapsed '())
        (agent-shell--sync-activity-group-fold :state state :group-id "activity-1")
        (should-not collapsed)
        (should (equal "activity-2"
                       (map-nested-elt state '(:expanded-activity-group :group-id))))
        ;; Turn end folds the last expanded run and forgets it.
        (agent-shell--collapse-expanded-activity-group state)
        (should (equal '((3 . "activity-2")) collapsed))
        (should-not (map-elt state :expanded-activity-group))
        (setq collapsed '())
        (agent-shell--collapse-expanded-activity-group state)
        (should-not collapsed)))))

(ert-deftest agent-shell--activity-grouping-latest-folds-previous-group-test ()
  "Driving notifications under `latest' folds each group as it is left.
Groups are created expanded, and a group folds as soon as the agent starts
answering rather than waiting for the next run to begin, so only the run
in flight shows its members."
  (let ((collapsed '())
        (expanded '())
        (agent-shell-activity-group-expand-by-default 'latest)
        (agent-shell--stream-render-interval nil)
        (state (list (cons :tool-calls nil)
                     (cons :last-entry-type nil)
                     (cons :last-agent-message-id nil)
                     (cons :activity-group-count 0)
                     (cons :chunked-group-count 0)
                     (cons :request-count 1)
                     (cons :expanded-activity-group nil)
                     (cons :active-requests t)
                     (cons :last-activity-time nil)
                     (cons :buffer nil))))
    (cl-letf (((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args)
                 (when-let* ((group-id (plist-get args :group-id)))
                   (push (cons group-id (plist-get args :group-expanded)) expanded))))
              ((symbol-function 'agent-shell--collapse-fragment-group)
               (lambda (&rest args)
                 (push (plist-get args :block-id) collapsed)))
              ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--make-transcript-tool-call-entry)
               (lambda (&rest _) ""))
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell-make-tool-call-label)
               (lambda (&rest _) '((:status . "s") (:title . "t")))))
      (cl-flet ((notify (update)
                  (agent-shell--on-notification
                   :state state
                   :acp-notification `((method . "session/update")
                                       (params (update . ,update))))))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "A")
                  (title . "A") (kind . "other") (status . "pending")))
        (should-not collapsed)
        ;; The agent starts answering: group 1 folds right away, without
        ;; waiting for the next group to open.
        (notify '((sessionUpdate . "agent_message_chunk")
                  (content (type . "text") (text . "msg"))))
        (should (equal '("activity-1") collapsed))
        ;; Further chunks of the same response have nothing left to fold.
        (notify '((sessionUpdate . "agent_message_chunk")
                  (content (type . "text") (text . " more"))))
        (should (equal '("activity-1") collapsed))
        ;; B lands in a fresh group, expanded, leaving group 1 folded.
        (notify '((sessionUpdate . "tool_call") (toolCallId . "B")
                  (title . "B") (kind . "other") (status . "pending")))
        (should (equal '("activity-1") collapsed)))
      ;; Both groups were created expanded.
      (should (equal '(("activity-1" . t) ("activity-2" . t)) (nreverse expanded)))
      ;; Turn end folds the group still in flight.
      (agent-shell--collapse-expanded-activity-group state)
      (should (equal '("activity-2" "activity-1") collapsed)))))

(ert-deftest agent-shell--activity-grouping-late-update-starts-new-group-test ()
  "A message between a tool call and the next starts a fresh group.
Regression for xenodium/agent-shell-js#31: a late in-place completion
update for an earlier tool must not clobber the run boundary an
interleaving message created, or the next tool call joins the earlier
group and renders above the message.  Drives the full notification
dispatch, since the defect is in the `tool_call_update' handler, not the
group-id helper alone."
  (let ((state (agent-shell--make-state)))
    (map-put! state :active-requests t)
    (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
              ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--make-transcript-tool-call-entry)
               (lambda (&rest _) ""))
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell-make-tool-call-label)
               (lambda (&rest _) '((:status . "s") (:title . "t")))))
      (cl-flet ((notify (update)
                  (agent-shell--on-notification
                   :state state
                   :acp-notification `((method . "session/update")
                                       (params (update . ,update))))))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "A")
                  (title . "A") (kind . "other") (status . "pending")))
        (notify '((sessionUpdate . "agent_message_chunk")
                  (content (type . "text") (text . "msg"))))
        (notify '((sessionUpdate . "tool_call_update") (toolCallId . "A")
                  (status . "completed")
                  (content . [((type . "content")
                               (content (type . "text") (text . "done")))])))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "B")
                  (title . "B") (kind . "other") (status . "pending"))))
      ;; B must land in a fresh group, not A's.
      (should (equal "activity-1" (map-nested-elt state '(:tool-calls "A" :group-id))))
      (should (equal "activity-2" (map-nested-elt state '(:tool-calls "B" :group-id)))))))

(ert-deftest agent-shell--activity-grouping-consecutive-share-group-test ()
  "Consecutive tool calls (no interleaving entry) share one group.
Guards that the #31 fix does not over-split: an in-place completion update
between two tool calls keeps them together."
  ;; Built through `agent-shell--make-state' so the notification handlers
  ;; find every field they write; a hand-rolled alist missing one fails
  ;; `map-put!' with `map-not-inplace'.
  (let ((state (agent-shell--make-state)))
    (map-put! state :active-requests t)
    (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
              ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--make-transcript-tool-call-entry)
               (lambda (&rest _) ""))
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell-make-tool-call-label)
               (lambda (&rest _) '((:status . "s") (:title . "t")))))
      (cl-flet ((notify (update)
                  (agent-shell--on-notification
                   :state state
                   :acp-notification `((method . "session/update")
                                       (params (update . ,update))))))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "A")
                  (title . "A") (kind . "other") (status . "pending")))
        (notify '((sessionUpdate . "tool_call_update") (toolCallId . "A")
                  (status . "completed")
                  (content . [((type . "content")
                               (content (type . "text") (text . "done")))])))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "B")
                  (title . "B") (kind . "other") (status . "pending"))))
      (should (equal "activity-1" (map-nested-elt state '(:tool-calls "A" :group-id))))
      (should (equal "activity-1" (map-nested-elt state '(:tool-calls "B" :group-id)))))))

(ert-deftest agent-shell--activity-grouping-permission-keeps-group-test ()
  "A tool call that required a permission prompt stays grouped with the next.
Regression: `session/request_permission' set `:last-entry-type', which
advanced the group counter and split the following tool call into its own
group even though the permission dialog is transient (deleted on
completion) and renders no lasting interleaved content."
  (let* ((buffer (generate-new-buffer " *permission-group-test*"))
         (state (agent-shell--make-state :buffer buffer)))
    (map-put! state :active-requests t)
    (unwind-protect
    (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
              ((symbol-function 'agent-shell--refresh-activity-group-header) #'ignore)
              ((symbol-function 'agent-shell--append-transcript) #'ignore)
              ((symbol-function 'agent-shell--make-transcript-tool-call-entry)
               (lambda (&rest _) ""))
              ((symbol-function 'agent-shell--delete-fragment) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell--make-permission-actions) (lambda (&rest _) nil))
              ((symbol-function 'agent-shell--make-tool-call-permission-text)
               (lambda (&rest _) ""))
              ((symbol-function 'agent-shell-make-tool-call-label)
               (lambda (&rest _) '((:status . "s") (:title . "t")))))
      (cl-flet ((notify (update)
                  (agent-shell--on-notification
                   :state state
                   :acp-notification `((method . "session/update")
                                       (params (update . ,update)))))
                (request (obj)
                  (agent-shell--on-request :state state :acp-request obj)))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "A")
                  (title . "A") (kind . "other") (status . "pending")))
        ;; A requires approval; the permission request arrives mid-flight.
        (request '((method . "session/request_permission") (id . 5)
                   (params (options . [])
                           (toolCall (toolCallId . "A") (title . "A") (kind . "other")))))
        (notify '((sessionUpdate . "tool_call_update") (toolCallId . "A")
                  (status . "completed")
                  (content . [((type . "content")
                               (content (type . "text") (text . "done")))])))
        (notify '((sessionUpdate . "tool_call") (toolCallId . "B")
                  (title . "B") (kind . "other") (status . "pending"))))
      ;; A and B are consecutive with no interleaved content — one group.
      (should (equal (map-nested-elt state '(:tool-calls "A" :group-id))
                     (map-nested-elt state '(:tool-calls "B" :group-id)))))
      (kill-buffer buffer))))

(ert-deftest agent-shell--activity-group-header-label-test ()
  "Header glyph is `completed' only when every member is.
Otherwise it shows the worst status present, and the completed/total
count lets a non-completed member lift the total only."
  (cl-flet ((label (statuses)
              (substring-no-properties
               (agent-shell--activity-group-header-label statuses))))
    ;; All completed: check glyph and full count.
    (should (string-prefix-p "✓" (label '("completed" "completed"))))
    (should (string-suffix-p "Activity 5/5"
                             (label '("completed" "completed" "completed"
                                      "completed" "completed"))))
    ;; A failure dominates and drops the numerator.
    (should (string-prefix-p "✗" (label '("failed" "in_progress" "completed"))))
    (should (string-suffix-p "Activity 3/5"
                             (label '("completed" "completed" "completed"
                                      "failed" "failed"))))
    ;; In-progress dominates when nothing failed.
    (should (string-prefix-p "◔" (label '("completed" "pending" "in_progress"))))
    (should (string-suffix-p "Activity 2/5"
                             (label '("completed" "completed" "in_progress"
                                      "pending" "in_progress"))))))

(ert-deftest agent-shell--tool-call-kind-phrase-test ()
  "Verbs conjugate by tense, nouns by count, unknown kinds fall back."
  (should (equal "ran 2 commands"
                 (agent-shell--tool-call-kind-phrase :kind "execute" :count 2)))
  (should (equal "run a command"
                 (agent-shell--tool-call-kind-phrase :kind "execute" :count 1 :unfinished t)))
  (should (equal "read a file"
                 (agent-shell--tool-call-kind-phrase :kind "read" :count 1)))
  ;; Unknown kinds fall back to the generic phrasing.
  (should (equal "ran 3 tool calls"
                 (agent-shell--tool-call-kind-phrase :kind "mystery" :count 3))))

(ert-deftest agent-shell--activity-group-descriptive-text-test ()
  "Kinds collapse into counted phrases in first-seen order.
Only the first word is capitalized, and the phrase stays in present
tense while any member is still unfinished."
  (cl-flet ((tc (id kind status)
              (cons id (list (cons :kind kind) (cons :status status))))
            (text (members &optional thought)
              (agent-shell--activity-group-descriptive-text
               :members members :thought thought)))
    ;; Multiple kinds, first-seen order, only the first word capitalized.
    (should (equal "Ran 3 commands, read a file"
                   (text (list (tc "a" "execute" "completed")
                               (tc "b" "execute" "completed")
                               (tc "c" "execute" "completed")
                               (tc "d" "read" "completed")))))
    ;; Present tense while pending, past once completed.
    (should (equal "Run a command" (text (list (tc "a" "execute" "pending")))))
    (should (equal "Ran a command" (text (list (tc "a" "execute" "completed")))))
    ;; A single unfinished member lifts the whole kind to present tense.
    (should (equal "Run 2 commands"
                   (text (list (tc "a" "execute" "completed")
                               (tc "b" "execute" "in_progress")))))
    ;; A failed member still reads past tense (it did run).
    (should (equal "Ran a command" (text (list (tc "a" "execute" "failed")))))
    ;; nil kind falls back to the generic phrasing.
    (should (equal "Ran a tool call" (text (list (tc "a" nil "completed")))))
    ;; A thought prefixes a leading (uncounted) "Thought" phrase.
    (should (equal "Thought, ran 2 commands"
                   (text (list (tc "a" "execute" "completed")
                               (tc "b" "execute" "completed"))
                         t)))
    ;; A thought with no tool calls reads just "Thought".
    (should (equal "Thought" (text nil t)))
    ;; A `think'-kind call folds into "Thought" like a chunk, not counted.
    (should (equal "Thought" (text (list (tc "a" "think" "completed")))))
    ;; It folds even alongside counted tool calls.
    (should (equal "Thought, ran a command"
                   (text (list (tc "a" "think" "completed")
                               (tc "b" "execute" "completed")))))
    ;; A `think'-kind call and a thought chunk still read a single "Thought".
    (should (equal "Thought" (text (list (tc "a" "think" "completed")) t)))))

(ert-deftest agent-shell--initial-tool-call-locations-test ()
  "Count files from locations in the initial tool notification."
  (let ((state (agent-shell--make-state
                :agent-config (agent-shell-make-agent-config :identifier 'test))))
    (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
              ((symbol-function 'agent-shell--emit-event) #'ignore)
              ((symbol-function 'agent-shell-make-tool-call-label) #'ignore)
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--active-requests-p) (lambda (_) t))
              ((symbol-function 'agent-shell--sync-activity-group-fold) #'ignore))
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "tool_call")
                             (toolCallId . "read-1")
                             (title . "Read files")
                             (kind . "read")
                             (status . "completed")
                             (locations . [((path . "a.el")) ((path . "b.el"))]))))))
    (should (equal "Read 2 files"
                   (agent-shell--activity-group-descriptive-text
                    :members (map-elt state :tool-calls))))))

(ert-deftest agent-shell--tool-call-file-paths-test ()
  "Ignore invalid paths and fall back to another reported source."
  (should (equal '("a.el")
                 (agent-shell--tool-call-file-paths
                  '((:diffs . (((:file . "")) ((:file . 42))))
                    (:locations . [((path . "")) ((path . 42)) ((path . "a.el"))])))))
  (should (equal '("b.el")
                 (agent-shell--tool-call-file-paths
                  '((:locations . [((path . "")) ((path . 42))])
                    (:raw-input . ((path . "") (file_path . "b.el")))))))
  (should-not (agent-shell--tool-call-file-paths
               '((:raw-input . ((path . 42) (file_path . ""))))))
  (dolist (key '(filepath fileName path file_path))
    (should (equal "a.el" (agent-shell--raw-input-file-path
                          (list (cons key "a.el")))))))

(ert-deftest agent-shell--raw-input-command-test ()
  "Read the command under either key and normalize argv vectors."
  (should (equal "ls -la" (agent-shell--raw-input-command
                           '((command . "ls -la")))))
  (should (equal "ls -la" (agent-shell--raw-input-command
                           '((command_line . "ls -la") (working_dir . "/tmp")))))
  (should (equal "ls -la" (agent-shell--raw-input-command
                           '((command . ["ls" "-la"])))))
  (should-not (agent-shell--raw-input-command '((path . "a.el")))))

(ert-deftest agent-shell--activity-group-edit-file-count-test ()
  "Edit summaries count distinct files and handle missing paths."
  (let ((call '((:kind . "edit") (:status . "completed")
                (:diffs . (((:file . "a.el")) ((:file . "b.el")))))))
    (should (equal "Edited 2 files"
                   (agent-shell--activity-group-descriptive-text
                    :members (list (cons "a" call)))))
    (should (equal "Edited 2 files"
                   (agent-shell--activity-group-descriptive-text
                    :members (list (cons "a" call) (cons "b" call)))))
    (should (equal "Edited a file"
                   (agent-shell--activity-group-descriptive-text
                    :members '(("a" . ((:kind . "edit") (:status . "completed")
                                       (:raw-input . ((file_path . "a.el")))))
                               ("b" . ((:kind . "edit") (:status . "completed")
                                       (:locations . (((path . "a.el"))))))))))
    (should (equal "Edited 2 files"
                   (agent-shell--activity-group-descriptive-text
                    :members (list (cons "a" call)
                                   '("b" . ((:kind . "edit") (:status . "completed")))))))
    (should (equal "Edit a file"
                   (agent-shell--activity-group-descriptive-text
                    :members '(("a" . ((:kind . "edit") (:status . "pending")))))))))

(ert-deftest agent-shell--activity-group-read-delete-file-count-test ()
  "Reads and deletes count distinct files, falling back to call counts."
  (dolist (kind '("read" "delete"))
    (let* ((verb (if (equal kind "read") "Read" "Deleted"))
           (call (list (cons :kind kind) (cons :status "completed")
                       '(:locations . [((path . "a.el")) ((path . "b.el"))])))
           (single (list (cons :kind kind) (cons :status "completed")
                         '(:raw-input . ((path . "a.el")))))
           (unknown (list (cons :kind kind) (cons :status "completed"))))
      (should (equal (concat verb " 2 files")
                     (agent-shell--activity-group-descriptive-text
                      :members (list (cons "a" call)))))
      (should (equal (concat verb " 2 files")
                     (agent-shell--activity-group-descriptive-text
                      :members (list (cons "a" call) (cons "b" single)))))
      (should (equal (concat verb " a file")
                     (agent-shell--activity-group-descriptive-text
                      :members (list (cons "a" single) (cons "b" single)))))
      (should (equal (concat verb " 2 files")
                     (agent-shell--activity-group-descriptive-text
                      :members (list (cons "a" single) (cons "b" unknown)))))
      (map-put! unknown :status "pending")
      (should (equal (if (equal kind "read") "Read a file" "Delete a file")
                     (agent-shell--activity-group-descriptive-text
                      :members (list (cons "a" unknown))))))))

(ert-deftest agent-shell--activity-group-thought-labels-test ()
  "Header labels reflect thoughts recorded on a group.
A thought-only group reads \"Thinking\" (count) / \"Thought\" (descriptive);
a mixed group counts its tools and, in descriptive style, mentions the
thought."
  (cl-flet ((state-with (tool-calls thought-counts)
              (list (cons :tool-calls tool-calls)
                    (cons :activity-thoughts thought-counts)))
            (count (state)
              (substring-no-properties
               (agent-shell-activity-group-count-label
                (list (cons :state state) (cons :group-id "g")))))
            (descriptive (state)
              (substring-no-properties
               (agent-shell-activity-group-descriptive-label
                (list (cons :state state) (cons :group-id "g"))))))
    ;; Counting accumulates and is queryable per group.
    (let ((state (state-with nil nil)))
      (agent-shell--count-group-thought state "g")
      (agent-shell--count-group-thought state "g")
      (should (= 2 (agent-shell--group-thought-count state "g")))
      (should (agent-shell--group-has-thought-p state "g"))
      (should-not (agent-shell--group-has-thought-p state "other"))
      (should (= 0 (agent-shell--group-thought-count state "other"))))
    ;; Thought-only group.
    (let ((state (state-with nil '(("g" . 1)))))
      (should (equal "✓ Activity 1/1" (count state)))
      (should (equal "Thought" (descriptive state))))
    ;; Mixed group: count tallies tools; descriptive mentions the thought.
    (let ((state (state-with '(("t1" (:group-id . "g") (:kind . "execute")
                                (:status . "completed")))
                             '(("g" . 1)))))
      (should (equal "✓ Activity 2/2" (count state)))
      (should (equal "Thought, ran a command" (descriptive state))))))

(ert-deftest agent-shell--activity-group-tally-label-test ()
  "Tally label counts tool calls by category plus thoughts, non-zero only.
Categories render in a fixed order; untyped/MCP calls fold into Other and
think-kind calls into Thinking."
  (cl-flet ((tc (id kind)
              (cons id (list (cons :group-id "g") (cons :kind kind)
                             (cons :status "completed"))))
            (tally (state)
              (when-let* ((s (agent-shell-activity-group-tally-label
                              (list (cons :state state) (cons :group-id "g")))))
                (substring-no-properties s))))
    ;; Full mix, fixed order (Commands, Reads, Edits, Moves, Deletes,
    ;; Thinking), thoughts from the count.
    (should (equal "Commands: 1 Reads: 2 Edits: 1 Thinking: 3"
                   (tally (list (cons :tool-calls
                                      (list (tc "a" "read") (tc "b" "read")
                                            (tc "c" "edit") (tc "d" "execute")))
                                (cons :activity-thoughts '(("g" . 3)))))))
    ;; Edits, moves and deletes are their own categories, in order.
    (should (equal "Edits: 1 Moves: 1 Deletes: 1"
                   (tally (list (cons :tool-calls
                                      (list (tc "a" "edit") (tc "b" "delete") (tc "c" "move")))
                                (cons :activity-thoughts nil)))))
    ;; Searches/Fetches; untyped + \"other\" fold into Other; think-kind
    ;; calls fold into Thinking alongside thought-chunk counts.
    (should (equal "Searches: 1 Fetches: 1 Other: 2 Thinking: 2"
                   (tally (list (cons :tool-calls
                                      (list (tc "a" "search") (tc "b" "fetch")
                                            (tc "c" "other") (tc "d" nil) (tc "e" "think")))
                                (cons :activity-thoughts '(("g" . 1)))))))
    ;; Thought-only group.
    (should (equal "Thinking: 1"
                   (tally (list (cons :tool-calls nil)
                                (cons :activity-thoughts '(("g" . 1)))))))
    ;; Nothing to count -> nil.
    (should-not (tally (list (cons :tool-calls nil) (cons :activity-thoughts nil))))
    ;; Two-tone: label uses the heading face, count uses the default face.
    (let ((s (agent-shell-activity-group-tally-label
              (list (cons :state (list (cons :tool-calls (list (tc "a" "execute")))
                                       (cons :activity-thoughts nil)))
                    (cons :group-id "g")))))
      (should (equal "Commands: 1" (substring-no-properties s)))
      (should (eq 'agent-shell-section-heading (get-text-property 0 'font-lock-face s)))
      (should (eq 'default (get-text-property (1- (length s)) 'font-lock-face s))))))

(ert-deftest agent-shell--on-notification-agent-thought-chunk-face-test ()
  "Test `agent_thought_chunk' rendering hands the body its base face.

Drives an ACP `session/update' notification through
`agent-shell--on-notification' and asserts the body reaching the renderer
carries `agent-shell-thought-body', and that markdown rendered on top of
such a body layers its own faces ahead of the base one."
  (let ((agent-shell--stream-render-interval nil)
        (state (list (cons :chunked-group-count 0)
                     (cons :activity-group-count 0)
                     ;; Pre-set so the new-thought branches (transcript
                     ;; header, group relabel) are skipped; the test only
                     ;; exercises content rendering.
                     (cons :last-entry-type "agent_thought_chunk")
                     (cons :last-activity-time nil)))
        (rendered nil))
    (cl-letf (((symbol-function 'agent-shell--active-requests-p)
               (lambda (_state) t))
              ((symbol-function 'agent-shell--append-transcript)
               #'ignore)
              ((symbol-function 'agent-shell--emit-event)
               #'ignore)
              ((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest args) (setq rendered (plist-get args :body)))))
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params
                            (update
                             (sessionUpdate . "agent_thought_chunk")
                             (content (type . "text")
                                      (text . "plain **bold** `code`"))))))
      (should (equal "plain **bold** `code`" (substring-no-properties rendered)))
      (should (eq 'agent-shell-thought-body (get-text-property 0 'face rendered)))
      ;; Also on `font-lock-face', the property that survives
      ;; fontification clearing `face' in a body the renderer never saw.
      (should (eq 'agent-shell-thought-body
                  (get-text-property 0 'font-lock-face rendered)))
      ;; Rendered, unstyled text keeps the base face alone; markup keeps
      ;; its own face ahead of the base one.
      (let ((markdown (agent-shell-markdown-convert rendered)))
        (should (equal "plain bold code" (substring-no-properties markdown)))
        (should (eq 'agent-shell-thought-body (get-text-property 0 'face markdown)))
        (should (equal '(agent-shell-markdown-bold agent-shell-thought-body)
                       (get-text-property 6 'face markdown)))
        (should (equal '(agent-shell-markdown-inline-code agent-shell-thought-body)
                       (get-text-property 11 'face markdown)))))))

(ert-deftest agent-shell--adapt-notification-test ()
  "Test `agent-shell--adapt-notification'."
  (let ((state (agent-shell--make-state
                :agent-config (agent-shell-make-agent-config :identifier 'test))))
    (should (equal (agent-shell--adapt-notification
                    :state state
                    :acp-notification '((some-key . "some-value")))
                  '((some-key . "some-value")))))
  (let* ((adapter (lambda (&key acp-notification)
                    (cons '(adapted . t) acp-notification)))
         (state (agent-shell--make-state
                 :agent-config (agent-shell-make-agent-config
                                :identifier 'test
                                :notification-adapter adapter))))
    (should (equal (agent-shell--adapt-notification
                    :state state
                    :acp-notification '((some-key . "some-value")))
                  '((adapted . t) (some-key . "some-value"))))))

(ert-deftest agent-shell--subscribe-to-client-events-notification-handler-test ()
  "Test adapter, provider handler and core run in order.
A handled notification skips core but still records activity."
  (dolist (handled '(nil t))
    (with-temp-buffer
      (let* ((calls nil)
             (handler-state nil)
             (state (agent-shell--make-state
                     :buffer (current-buffer)
                     :agent-config
                     (agent-shell-make-agent-config
                      :identifier 'test
                      :notification-adapter
                      (lambda (&rest args)
                        (push 'adapter calls)
                        (cons '(adapted . t) (plist-get args :acp-notification)))
                      :notification-handler
                      (lambda (args)
                        (setq handler-state (map-elt args :state))
                        (should (map-nested-elt args '(:acp-notification adapted)))
                        (push 'handler calls)
                        handled)))))
        (map-put! state :client (acp-make-client
                                :command "unused"
                                :context-buffer (current-buffer)))
        ;; Notifications only count as activity once prompted.
        (map-put! state :request-count 1)
        (cl-letf (((symbol-function 'agent-shell--on-notification)
                   (lambda (&rest args)
                     (should (map-elt (plist-get args :acp-notification) 'adapted))
                     (push 'core calls))))
          (agent-shell--subscribe-to-client-events :state state)
          (dolist (handler (map-nested-elt state '(:client :notification-handlers)))
            (funcall handler '((method . "_example/status")))))
        (should (eq handler-state state))
        (should (map-elt state :last-activity-time))
        (should (equal (reverse calls)
                       (if handled
                           '(adapter handler)
                         '(adapter handler core))))))))

(ert-deftest agent-shell--subscribe-to-client-events-incoming-notification-functions-test ()
  "Test claiming hooks run after the adapter, before the provider handler.
A claim skips the provider handler and core but still records activity."
  (dolist (claimed '(nil t))
    (with-temp-buffer
      (let* ((calls nil)
             (hook-state nil)
             (agent-shell-incoming-notification-functions
              (list (lambda (args)
                      (setq hook-state (map-elt args :state))
                      (should (map-nested-elt args '(:acp-notification adapted)))
                      (push 'hook calls)
                      claimed)))
             (state (agent-shell--make-state
                     :buffer (current-buffer)
                     :agent-config
                     (agent-shell-make-agent-config
                      :identifier 'test
                      :notification-adapter
                      (lambda (&rest args)
                        (push 'adapter calls)
                        (cons '(adapted . t) (plist-get args :acp-notification)))
                      :notification-handler
                      (lambda (_args)
                        (push 'handler calls)
                        nil)))))
        (map-put! state :client (acp-make-client
                                :command "unused"
                                :context-buffer (current-buffer)))
        ;; Notifications only count as activity once prompted.
        (map-put! state :request-count 1)
        (cl-letf (((symbol-function 'agent-shell--on-notification)
                   (lambda (&rest _args)
                     (push 'core calls))))
          (agent-shell--subscribe-to-client-events :state state)
          (dolist (handler (map-nested-elt state '(:client :notification-handlers)))
            (funcall handler '((method . "_example/status")))))
        (should (eq hook-state state))
        (should (map-elt state :last-activity-time))
        (should (equal (reverse calls)
                       (if claimed
                           '(adapter hook)
                         '(adapter hook handler core))))))))

(ert-deftest agent-shell--subscribe-to-client-events-incoming-request-functions-test ()
  "Test claiming hooks run before core, and a claim skips core."
  (dolist (claimed '(nil t))
    (with-temp-buffer
      (let* ((calls nil)
             (hook-args nil)
             (agent-shell-incoming-request-functions
              (list (lambda (args)
                      (setq hook-args args)
                      (push 'hook calls)
                      claimed)))
             (state (agent-shell--make-state
                     :buffer (current-buffer)
                     :agent-config (agent-shell-make-agent-config
                                    :identifier 'test))))
        (map-put! state :client (acp-make-client
                                :command "unused"
                                :context-buffer (current-buffer)))
        (cl-letf (((symbol-function 'agent-shell--on-request)
                   (lambda (&rest _args)
                     (push 'core calls))))
          (agent-shell--subscribe-to-client-events :state state)
          (dolist (handler (map-nested-elt state '(:client :request-handlers)))
            (funcall handler '((method . "_example/ask") (id . 1)))))
        (should (eq (map-elt hook-args :state) state))
        (should (equal (map-elt hook-args :acp-request)
                       '((method . "_example/ask") (id . 1))))
        (should (equal (reverse calls)
                       (if claimed
                           '(hook)
                         '(hook core))))))))

(ert-deftest agent-shell--buffer-name-prefix-test ()
  "Test `agent-shell--buffer-name-prefix' across formats."
  (let ((agent-shell-buffer-name-format 'default))
    (should (equal (agent-shell--buffer-name-prefix "Claude")
                   "Claude Agent @ ")))
  (let ((agent-shell-buffer-name-format 'kebab-case))
    (should (equal (agent-shell--buffer-name-prefix "Claude Code")
                   "claude-code-agent @ ")))
  (let ((agent-shell-buffer-name-format 'agent-shell-buffer-name-with-title))
    (should (equal (agent-shell--buffer-name-prefix "Claude")
                   "Claude @ ")))
  ;; A custom formatter cannot be decomposed into a prefix.
  (let ((agent-shell-buffer-name-format (lambda (agent-name project-name)
                                          (format "%s: %s" agent-name project-name))))
    (should (equal (agent-shell--buffer-name-prefix "Claude") nil))))

(ert-deftest agent-shell--format-buffer-name-test ()
  "Test `agent-shell--format-buffer-name' across formats."
  (let ((agent-shell-buffer-name-format 'default))
    (should (equal (agent-shell--format-buffer-name "Claude" "agent-shell")
                   "Claude Agent @ agent-shell")))
  (let ((agent-shell-buffer-name-format 'kebab-case))
    (should (equal (agent-shell--format-buffer-name "Claude Code" "agent-shell")
                   "claude-code-agent @ agent-shell")))
  (let ((agent-shell-buffer-name-format (lambda (agent-name project-name)
                                          (format "%s: %s" agent-name project-name))))
    (should (equal (agent-shell--format-buffer-name "Claude" "agent-shell")
                   "Claude: agent-shell")))
  ;; A new shell has no name to keep yet, so it's named as with `default'.
  (let ((agent-shell-buffer-name-format 'fixed))
    (should (equal (agent-shell--format-buffer-name "Claude" "agent-shell")
                   "Claude Agent @ agent-shell"))))

(ert-deftest agent-shell--format-buffer-name-runs-in-shell-buffer-test ()
  "A custom format runs in the given shell, else outside any shell."
  (let ((agent-shell-buffer-name-format (lambda (_agent-name project-name)
                                          (format "%s %s" project-name (buffer-name))))
        (shell-buffer (generate-new-buffer "shell")))
    (unwind-protect
        (with-current-buffer shell-buffer
          (should (equal (agent-shell--format-buffer-name "Claude" "proj" shell-buffer)
                         "proj shell"))
          (should-not (equal (agent-shell--format-buffer-name "Claude" "proj")
                             "proj shell")))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--short-session-title-test ()
  "Test session titles shorten to their first line, at most 50 characters."
  (should-not (agent-shell--short-session-title nil))
  (should-not (agent-shell--short-session-title " \nmore"))
  (should (equal (agent-shell--short-session-title " Fix flaky tests \nmore")
                 "Fix flaky tests"))
  (should (equal (agent-shell--short-session-title (make-string 60 ?a))
                 (concat (make-string 47 ?a) "..."))))

(defun agent-shell-tests--make-named-shell (name &optional base-name title)
  "Return an `agent-shell-mode' buffer NAME with BASE-NAME and session TITLE."
  (with-current-buffer (generate-new-buffer name)
    (setq major-mode 'agent-shell-mode)
    (setq default-directory "/tmp/")
    (setq-local agent-shell--state
                (agent-shell--make-state
                 :agent-config '((:buffer-name . "Claude")
                                 (:identifier . claude))))
    (map-put! agent-shell--state :base-buffer-name (or base-name name))
    (map-put! (map-elt agent-shell--state :session) :title title)
    (current-buffer)))

(ert-deftest agent-shell-buffer-name-with-title-test ()
  "Test titled names drop the base name's <N>, which untitled names keep."
  (should (equal (agent-shell-buffer-name-with-title "Claude" "proj")
                 "Claude @ proj"))
  (let ((untitled (agent-shell-tests--make-named-shell
                   "untitled" "Claude @ proj<2>"))
        (titled (agent-shell-tests--make-named-shell
                 "titled" "Claude @ proj<3>" "Fix flaky tests\nmore")))
    (unwind-protect
        (progn
          (with-current-buffer untitled
            (should (equal (agent-shell-buffer-name-with-title "Claude" "proj")
                           "Claude @ proj<2>")))
          (with-current-buffer titled
            (should (equal (agent-shell-buffer-name-with-title "Claude" "proj")
                           "Claude @ proj: Fix flaky tests"))))
      (kill-buffer untitled)
      (kill-buffer titled))))

(ert-deftest agent-shell--refresh-buffer-name-same-title-test ()
  "Test shells in one project with the same title still get unique names."
  (let ((agent-shell-buffer-name-format 'agent-shell-buffer-name-with-title)
        (first (agent-shell-tests--make-named-shell
                "Claude @ proj: Fix tests" "Claude @ proj" "Fix tests"))
        (second (agent-shell-tests--make-named-shell
                 "Claude @ proj<2>" "Claude @ proj<2>" "Fix tests")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--project-name)
                   (lambda () "proj")))
          (with-current-buffer second
            (agent-shell--refresh-buffer-name))
          (should (equal (buffer-name second) "Claude @ proj: Fix tests<2>"))
          (with-current-buffer second
            (agent-shell--refresh-buffer-name))
          (should (equal (buffer-name second) "Claude @ proj: Fix tests<2>")))
      (kill-buffer first)
      (kill-buffer second))))

(ert-deftest agent-shell--upgrade-base-buffer-name-test ()
  "Test only names with the `default' prefix take the titled one."
  (should (equal (agent-shell--upgrade-base-buffer-name
                  "Claude Agent @ proj<2>" "Claude")
                 "Claude @ proj<2>"))
  (should (equal (agent-shell--upgrade-base-buffer-name "Claude @ proj" "Claude")
                 "Claude @ proj"))
  (should (equal (agent-shell--upgrade-base-buffer-name "work" "Claude")
                 "work")))

(ert-deftest agent-shell--unique-base-buffer-name-test ()
  "Test base names avoid both buffer names and other shells' base names."
  (should (equal (agent-shell--unique-base-buffer-name "Claude @ proj")
                 "Claude @ proj"))
  (let ((shell (agent-shell-tests--make-named-shell
                "Claude @ proj: Fix flaky tests" "Claude @ proj"))
        (other (generate-new-buffer "Claude @ proj<2>")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell))))
          (should (equal (agent-shell--unique-base-buffer-name "Claude @ proj")
                         "Claude @ proj<3>")))
      (kill-buffer shell)
      (kill-buffer other))))

(defun agent-shell-tests--picker-candidates (buffers)
  "Return the candidates `agent-shell--read-shell-buffer' offers for BUFFERS."
  (let ((candidates nil)
        (agent-shell-show-config-icons nil))
    (cl-letf (((symbol-function 'agent-shell-status) (lambda (&rest _) 'ready))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (setq candidates (funcall collection "" nil t))
                 (car candidates))))
      (agent-shell--read-shell-buffer :buffers buffers))
    candidates))

(ert-deftest agent-shell--read-shell-buffer-titled-names-test ()
  "Test titled names drop their <N> unless another shares name and title."
  (let* ((agent-shell-buffer-name-format 'agent-shell-buffer-name-with-title)
         (shells (list (agent-shell-tests--make-named-shell
                        "Claude @ proj: Fix flaky tests"
                        "Claude @ proj" "Fix flaky tests")
                       (agent-shell-tests--make-named-shell
                        "Claude @ proj: Add tests"
                        "Claude @ proj<2>" "Add tests")
                       (agent-shell-tests--make-named-shell
                        "Claude @ proj<3>")
                       (agent-shell-tests--make-named-shell
                        "Claude @ proj<4>"))))
    (unwind-protect
        (should (equal (mapcar #'substring-no-properties
                               (agent-shell-tests--picker-candidates shells))
                       '("proj    ready Fix flaky tests  /tmp"
                         "proj    ready Add tests  /tmp"
                         "proj<3> ready   /tmp"
                         "proj<4> ready   /tmp")))
      (seq-do #'kill-buffer shells))))

(ert-deftest agent-shell--read-shell-buffer-default-names-test ()
  "Test names in the `default' format list as their buffers are named."
  (let ((agent-shell-buffer-name-format 'default)
        (shells (list (agent-shell-tests--make-named-shell
                       "Claude Agent @ proj" nil "Fix flaky tests")
                      (agent-shell-tests--make-named-shell
                       "Claude Agent @ proj<2>" nil "Add tests"))))
    (unwind-protect
        (should (equal (mapcar #'substring-no-properties
                               (agent-shell-tests--picker-candidates shells))
                       '("proj    ready Fix flaky tests  /tmp"
                         "proj<2> ready Add tests  /tmp")))
      (seq-do #'kill-buffer shells))))

(ert-deftest agent-shell--format-relative-time-test ()
  "Test times read as their largest whole unit, and nil as nil."
  (should-not (agent-shell--format-relative-time nil))
  (dolist (case '((0 . "now")
                  (59 . "now")
                  (60 . "1m")
                  (3599 . "59m")
                  (3600 . "1h")
                  (7199 . "1h")
                  (86399 . "23h")
                  (86400 . "1d")
                  (604799 . "6d")
                  (604800 . "1w")
                  (2591999 . "4w")
                  (2592000 . "1mo")
                  (31535999 . "12mo")
                  (31536000 . "1y")
                  (94608000 . "3y")))
    (should (equal (agent-shell--format-relative-time
                    (time-subtract nil (car case)))
                   (cdr case)))))

(ert-deftest agent-shell--read-shell-buffer-active-test ()
  "Test candidates show how long ago each shell was active, right-aligned."
  (let ((agent-shell-buffer-name-format 'agent-shell-buffer-name-with-title)
        (shells (list (agent-shell-tests--make-named-shell
                       "Claude @ a" nil "First")
                      (agent-shell-tests--make-named-shell
                       "Claude @ b" nil "Second")
                      (agent-shell-tests--make-named-shell
                       "Claude @ c" nil "Third"))))
    (unwind-protect
        (progn
          (with-current-buffer (nth 0 shells)
            (map-put! agent-shell--state :last-activity-time
                      (time-subtract nil 180)))
          (with-current-buffer (nth 1 shells)
            (map-put! agent-shell--state :last-activity-time
                      (time-subtract nil (* 12 60))))
          (should (equal (mapcar #'substring-no-properties
                                 (agent-shell-tests--picker-candidates shells))
                         '("a ready  3m First  /tmp"
                           "b ready 12m Second  /tmp"
                           "c ready     Third  /tmp"))))
      (seq-do #'kill-buffer shells))))

(ert-deftest agent-shell--truncate-location-test ()
  "Test long locations keep their end, cut to the given width."
  (should (equal (agent-shell--truncate-location
                  :location "~/src/proj" :max-width 20)
                 "~/src/proj"))
  (should (equal (agent-shell--truncate-location
                  :location "~/src/worktrees/fix-flaky-tests" :max-width 20)
                 "…ees/fix-flaky-tests")))

(ert-deftest agent-shell--read-shell-buffer-location-test ()
  "Test candidates end with their location, flush right and matchable."
  (let ((agent-shell-buffer-name-format 'agent-shell-buffer-name-with-title)
        (shell (agent-shell-tests--make-named-shell
                "Claude @ proj" nil "Fix flaky tests")))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (setq default-directory "/src/worktrees/fix-flaky-tests/"))
          (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 60)))
            (let ((candidate (car (agent-shell-tests--picker-candidates
                                   (list shell)))))
              (should (equal (substring-no-properties candidate)
                             "proj ready Fix flaky tests  …ees/fix-flaky-tests"))
              (should (equal (get-text-property
                              (- (length candidate) (length "…ees/fix-flaky-tests") 1)
                              'display candidate)
                             '(space :align-to (- right 21)))))))
      (kill-buffer shell))))

(ert-deftest agent-shell--refresh-buffer-name-test ()
  "A function format renames the shell, until renamed by other means."
  (let* ((status 'busy)
         (agent-shell-buffer-name-format (lambda (_agent-name project-name)
                                           (format "%s [%s]" project-name status)))
         (shell-buffer (generate-new-buffer "proj [busy]")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--project-name)
                   (lambda () "proj")))
          (with-current-buffer shell-buffer
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state
                        (agent-shell--make-state
                         :agent-config '((:buffer-name . "Claude"))))
            (add-hook 'buffer-list-update-hook
                      (agent-shell--make-rename-handler shell-buffer) nil t)
            (setq status 'ready)
            (agent-shell--refresh-buffer-name)
            (should (equal (buffer-name) "proj [ready]"))
            (should-not (local-variable-p 'agent-shell-buffer-name-format))
            (rename-buffer "work")
            (should (eq agent-shell-buffer-name-format 'fixed))
            (setq status 'busy)
            (agent-shell--refresh-buffer-name)
            (should (equal (buffer-name) "work"))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--refresh-buffer-name-ignores-symbol-format-test ()
  "Built-in formats never rename the shell."
  (let ((agent-shell-buffer-name-format 'default)
        (shell-buffer (generate-new-buffer "work")))
    (unwind-protect
        (with-current-buffer shell-buffer
          (setq-local agent-shell--state
                      (agent-shell--make-state
                       :agent-config '((:buffer-name . "Claude"))))
          (agent-shell--refresh-buffer-name)
          (should (equal (buffer-name) "work")))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--sync-status-test ()
  "Only a status change emits `status-changed'."
  (let ((status 'busy)
        (emitted nil))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state (agent-shell--make-state))
      (cl-letf (((symbol-function 'agent-shell-status)
                 (lambda (&rest _) status))
                ((symbol-function 'agent-shell--emit-event)
                 (cl-function
                  (lambda (&key event data)
                    (push (cons event (map-elt data :status)) emitted)))))
        (agent-shell--sync-status)
        (agent-shell--sync-status)
        (setq status 'ready)
        (agent-shell--sync-status)
        (should (equal (reverse emitted)
                       '((status-changed . busy)
                         (status-changed . ready))))))))

(ert-deftest agent-shell--make-rename-handler-test ()
  "Renaming a shell renames its viewport and fixes the shell's name."
  (let* ((shell-buffer (agent-shell-tests--make-named-shell "shell"))
         (viewport-buffer (generate-new-buffer
                           (concat "shell" agent-shell-viewport--suffix)))
         (saved-sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--project-name)
                   (lambda () "proj"))
                  ((symbol-function 'agent-shell--schedule-save-sessions)
                   (lambda () (push (buffer-name) saved-sessions))))
          (with-current-buffer shell-buffer
            (add-hook 'buffer-list-update-hook
                      (agent-shell--make-rename-handler shell-buffer)
                      nil t)
            (rename-buffer "work"))
          ;; Saved sessions hold the new name.
          (should (equal saved-sessions '("work")))
          (should (eq (buffer-local-value 'agent-shell-buffer-name-format shell-buffer)
                      'fixed))
          (should (equal (buffer-name viewport-buffer)
                         (concat "work" agent-shell-viewport--suffix)))
          (should (eq (agent-shell-viewport--buffer :shell-buffer shell-buffer
                                                    :existing-only t)
                      viewport-buffer))
          (should (eq (agent-shell-viewport--shell-buffer viewport-buffer)
                      shell-buffer)))
      (kill-buffer shell-buffer)
      (kill-buffer viewport-buffer))))

(defun agent-shell-tests--make-renamable-pair (name)
  "Return (SHELL . VIEWPORT) buffers named after NAME, renaming in step."
  (let* ((shell-buffer (generate-new-buffer name))
         (viewport-buffer (generate-new-buffer
                           (concat name agent-shell-viewport--suffix))))
    (with-current-buffer shell-buffer
      (setq major-mode 'agent-shell-mode)
      (add-hook 'buffer-list-update-hook
                (agent-shell--make-rename-handler shell-buffer)
                nil t))
    (with-current-buffer viewport-buffer
      (add-hook 'buffer-list-update-hook
                (agent-shell-viewport--make-viewport-rename-handler viewport-buffer)
                nil t))
    (cons shell-buffer viewport-buffer)))

(ert-deftest agent-shell-viewport--make-viewport-rename-handler-test ()
  "Renaming a viewport renames its shell, with or without the suffix."
  (dolist (new-name (list (concat "work" agent-shell-viewport--suffix) "work"))
    (let ((pair (agent-shell-tests--make-renamable-pair "proj")))
      (unwind-protect
          (progn
            (with-current-buffer (cdr pair)
              (rename-buffer new-name))
            (should (equal (buffer-name (car pair)) "work"))
            (should (eq (buffer-local-value 'agent-shell-buffer-name-format (car pair))
                        'fixed))
            (should (equal (buffer-name (cdr pair))
                           (concat "work" agent-shell-viewport--suffix)))
            (should (eq (agent-shell-viewport--shell-buffer (cdr pair))
                        (car pair)))
            ;; Renaming the shell afterwards still carries the viewport.
            (with-current-buffer (car pair)
              (rename-buffer "later"))
            (should (equal (buffer-name (cdr pair))
                           (concat "later" agent-shell-viewport--suffix))))
        (kill-buffer (car pair))
        (kill-buffer (cdr pair))))))

(ert-deftest agent-shell-viewport--make-viewport-rename-handler-collision-test ()
  "A viewport renamed to a taken shell name follows the shell's unique name."
  (let ((pair (agent-shell-tests--make-renamable-pair "proj"))
        (other (generate-new-buffer "work")))
    (unwind-protect
        (progn
          (with-current-buffer (cdr pair)
            (rename-buffer (concat "work" agent-shell-viewport--suffix)))
          (should (equal (buffer-name (car pair)) "work<2>"))
          (should (equal (buffer-name (cdr pair))
                         (concat "work<2>" agent-shell-viewport--suffix)))
          (should (eq (agent-shell-viewport--shell-buffer (cdr pair))
                      (car pair))))
      (kill-buffer (car pair))
      (kill-buffer (cdr pair))
      (kill-buffer other))))

(ert-deftest agent-shell-viewport-modes-install-viewport-rename-handler-test ()
  "Both viewport modes keep renaming the shell after switching modes."
  (let ((shell-buffer (generate-new-buffer "proj"))
        (viewport-buffer (generate-new-buffer
                          (concat "proj" agent-shell-viewport--suffix))))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
          (with-current-buffer shell-buffer
            (setq major-mode 'agent-shell-mode))
          (with-current-buffer viewport-buffer
            (agent-shell-viewport-edit-mode)
            (agent-shell-viewport-view-mode)
            (rename-buffer "work"))
          (should (equal (buffer-name shell-buffer) "work")))
      (kill-buffer shell-buffer)
      (kill-buffer viewport-buffer))))

(ert-deftest agent-shell--live-input-prompt-p-test ()
  "Test `agent-shell--live-input-prompt-p' across buffer states."
  (with-temp-buffer
    ;; Prompt at the very end of the buffer with an empty input area is live.
    (insert "output\n")
    (let ((start (copy-marker (point) nil)))
      (insert "> ")
      ;; End marker stays pinned at the prompt end (insertion type nil)
      ;; so text appended after it does not drag it along, mirroring a
      ;; real `comint-last-prompt' cdr.
      (let ((prompt (cons start (copy-marker (point) nil))))
        (should (agent-shell--live-input-prompt-p prompt))
        ;; Unsubmitted typed input (no `field' `output') keeps it live.
        (insert "typed")
        (should (agent-shell--live-input-prompt-p prompt))
        ;; Agent output streaming below a stale prompt makes it not-live.
        (let ((out-start (point)))
          (insert "streamed")
          (put-text-property out-start (point) 'field 'output))
        (should-not (agent-shell--live-input-prompt-p prompt))))))

(ert-deftest agent-shell--prompt-face-p-test ()
  "Prompt runs are recognized whether the face is a symbol or a list."
  (should (agent-shell--prompt-face-p 'comint-highlight-prompt))
  (should (agent-shell--prompt-face-p 'agent-shell-prompt))
  (should (agent-shell--prompt-face-p '(comint-highlight-prompt comint-highlight-prompt)))
  (should-not (agent-shell--prompt-face-p 'default))
  (should-not (agent-shell--prompt-face-p nil)))

(ert-deftest agent-shell-prompt-ranges-test ()
  "`agent-shell-prompt-ranges' finds typed, replayed, steered and live prompts."
  (with-temp-buffer
    (let ((marker (propertize "<shell-maker-end-of-prompt>"
                              'invisible t 'shell-maker--marker t)))
      ;; Typed at the shell.
      (insert (propertize "Claude> " 'font-lock-face
                          '(comint-highlight-prompt comint-highlight-prompt)
                          'field 'output)
              (propertize "typed" 'font-lock-face 'comint-highlight-input)
              "\n" marker
              ;; Quoted marker text without the property is not a boundary.
              "reply <shell-maker-end-of-prompt>\n\n")
      ;; Replayed by a restored session.
      (insert (propertize "Claude> " 'font-lock-face
                          '(agent-shell-prompt comint-highlight-prompt)
                          'field 'output)
              (propertize "replayed" 'font-lock-face 'agent-shell-input)
              marker "\n\n")
      ;; Steered into a running turn.
      (insert (propertize "Claude> " 'font-lock-face 'agent-shell-prompt
                          'field 'output)
              (propertize "[steer] steered" 'font-lock-face 'agent-shell-input)
              marker "\n\n")
      ;; Live, still being typed into.
      (insert (propertize "Claude> " 'font-lock-face 'comint-highlight-prompt
                          'field 'output)
              "draft"))
    (should (equal (seq-map (lambda (range)
                              (list (buffer-substring-no-properties
                                     (map-elt range :prompt-start)
                                     (map-elt range :prompt-end))
                                    (buffer-substring-no-properties
                                     (map-elt range :input-start)
                                     (map-elt range :input-end))))
                            (agent-shell-prompt-ranges))
                   '(("Claude> " "typed\n")
                     ("Claude> " "replayed")
                     ("Claude> " "[steer] steered")
                     ("Claude> " "draft"))))))

(ert-deftest agent-shell-prompt-ranges-field-test ()
  "Only prompt-faced text ending an `output' field is a prompt.
A response quoting a prompt in prompt face is not one."
  (with-temp-buffer
    (insert (propertize (concat "Quoting "
                                (propertize "Claude> " 'font-lock-face
                                            'comint-highlight-prompt)
                                "in a reply\n")
                        'field 'output)
            (propertize "Claude> " 'font-lock-face 'comint-highlight-prompt
                        'field 'output)
            "draft")
    (should (equal (seq-map (lambda (range)
                              (list (buffer-substring-no-properties
                                     (map-elt range :prompt-start)
                                     (map-elt range :prompt-end))
                                    (buffer-substring-no-properties
                                     (map-elt range :input-start)
                                     (map-elt range :input-end))))
                            (agent-shell-prompt-ranges))
                   '(("Claude> " "draft"))))))

(ert-deftest agent-shell--live-input-prompt-p-narrowed-above-prompt-test ()
  "Guard against inverted `text-property-any' bounds while narrowed.
Regression for session restore inserting the truncated-history note
above the live prompt, where the buffer is narrowed to end before the
prompt and the prompt end sits past the accessible `point-max'."
  (with-temp-buffer
    (insert "output\n")
    (let ((prompt-start (copy-marker (point) nil)))
      (insert "> ")
      (let ((prompt (cons prompt-start (copy-marker (point) t))))
        (save-restriction
          ;; Narrow above the prompt: `point-max' now precedes the prompt
          ;; end marker, mirroring `agent-shell--render-pending-restore'.
          (narrow-to-region (point-min) (marker-position prompt-start))
          ;; Must not raise `Args out of range' and must report not-live.
          (should-not (agent-shell--live-input-prompt-p prompt)))))))

(ert-deftest agent-shell-interrupt-refuses-before-the-session-is-up-test ()
  "Interrupting a bootstrapping shell waits rather than tearing it down.

There is no turn to cancel before a session exists, and shutting the
client down left the shell with neither a client nor a session.  Nothing
re-bootstraps one, so the buffer could only be killed -- wedging the
prompt the user was typing into while the agent started."
  (let ((shut-down nil))
    (cl-letf (((symbol-function 'agent-shell--shutdown)
               (lambda (&rest _) (setq shut-down t))))
      (with-temp-buffer
        (setq major-mode 'agent-shell-mode)
        (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
        (should-error (agent-shell-interrupt t) :type 'user-error)
        (should-not shut-down)))))

(ert-deftest agent-shell-quote-region-quotes-into-live-prompt-test ()
  "Quoting a region mid-turn goes to the prompt, not the minibuffer.

With a prompt live for the whole turn there is somewhere to quote into,
so busy state stops deciding between inserting and reading a follow-up
prompt."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let (asked-minibuffer)
                (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                           (lambda (&rest _) (setq asked-minibuffer t) ""))
                          ((symbol-function 'agent-shell--get-region)
                           (lambda (&rest _) '((:content . "picked lines"))))
                          ((symbol-function 'agent-shell--typing-at-prompt-p) #'ignore)
                          ((symbol-function 'shell-maker-point-at-last-prompt-p) #'ignore)
                          ((symbol-function 'region-active-p) (lambda () t)))
                  (agent-shell-quote-region))
                (list :asked-minibuffer asked-minibuffer
                      :quoted-at-prompt (and (string-match-p "> picked lines" (buffer-string)) t)
                      :ends-after-quote (= (point) (point-max)))))
            :busy t)
           '(:asked-minibuffer nil :quoted-at-prompt t :ends-after-quote t))))

(ert-deftest agent-shell--block-quote-survives-font-lock-test ()
  "A quote keeps its face when font-lock fontifies the shell buffer."
  (with-temp-buffer
    (setq-local font-lock-defaults '(nil t))
    (insert (agent-shell--block-quote "quoted"))
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "quoted")
    (should (eq (get-text-property (match-beginning 0) 'font-lock-face)
                'agent-shell-markdown-blockquote))))

(ert-deftest agent-shell--can-insert-into-prompt-p-test ()
  "Text can go into the prompt unless the shell is busy with none live."
  (should (agent-shell-tests--with-persistent-prompt-shell
           #'agent-shell--can-insert-into-prompt-p))
  (should (agent-shell-tests--with-persistent-prompt-shell
           #'agent-shell--can-insert-into-prompt-p
           :busy t))
  (with-temp-buffer
    (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) t)))
      (should-not (agent-shell--can-insert-into-prompt-p))
      (should-not (agent-shell--can-insert-into-prompt-p
                   :shell-buffer (current-buffer))))))

(ert-deftest agent-shell-send-region-inserts-into-live-prompt-test ()
  "Sending a region mid-turn goes to the prompt, not the minibuffer.

Like quoting, a prompt live for the whole turn is somewhere to insert
into, so busy state alone no longer sends the region to the queue."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let (asked-minibuffer)
                (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                           (lambda (&rest _) (setq asked-minibuffer t) ""))
                          ((symbol-function 'agent-shell--shell-buffer)
                           (lambda (&rest _) (current-buffer)))
                          ((symbol-function 'agent-shell--get-region-context)
                           (lambda (&rest _) "picked lines"))
                          ((symbol-function 'agent-shell--display-buffer) #'ignore))
                  (agent-shell-send-region))
                (list :asked-minibuffer asked-minibuffer
                      :prompt-input (agent-shell--prompt-input))))
            :busy t)
           '(:asked-minibuffer nil :prompt-input "picked lines"))))

(ert-deftest agent-shell-send-dwim-inserts-into-live-prompt-test ()
  "Sending context mid-turn goes to the prompt, not the minibuffer."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let (asked-minibuffer)
                (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                           (lambda (&rest _) (setq asked-minibuffer t) ""))
                          ((symbol-function 'agent-shell--shell-buffer)
                           (lambda (&rest _) (current-buffer)))
                          ((symbol-function 'agent-shell--context)
                           (lambda (&rest _) "context from source"))
                          ((symbol-function 'agent-shell--display-buffer) #'ignore))
                  (agent-shell-send-dwim))
                (list :asked-minibuffer asked-minibuffer
                      :prompt-input (agent-shell--prompt-input))))
            :busy t)
           '(:asked-minibuffer nil :prompt-input "context from source"))))

(ert-deftest agent-shell-quote-region-marks-reading-place-test ()
  "Quoting leaves the mark where point was, so popping it resumes reading."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (goto-char (point-min))
              (search-forward "list the")
              (let ((reading-place (point)))
                (cl-letf (((symbol-function 'agent-shell--get-region)
                           (lambda (&rest _) '((:content . "list the"))))
                          ((symbol-function 'agent-shell--typing-at-prompt-p) #'ignore)
                          ((symbol-function 'shell-maker-point-at-last-prompt-p) #'ignore)
                          ((symbol-function 'region-active-p) (lambda () t)))
                  (agent-shell-quote-region))
                (list :at-prompt (= (point) (point-max))
                      :mark-at-reading-place (eql (mark t) reading-place))))
            :busy t)
           '(:at-prompt t :mark-at-reading-place t))))

(ert-deftest agent-shell-quote-region-xref-go-back-test ()
  "Quoting puts the reading place on xref's stack, so going back resumes it."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (save-window-excursion
                (switch-to-buffer (current-buffer))
                (goto-char (point-min))
                (search-forward "list the")
                (let ((reading-place (point))
                      (xref--history (cons nil nil)))
                  (cl-letf (((symbol-function 'agent-shell--get-region)
                             (lambda (&rest _) '((:content . "list the"))))
                            ((symbol-function 'agent-shell--typing-at-prompt-p) #'ignore)
                            ((symbol-function 'shell-maker-point-at-last-prompt-p) #'ignore)
                            ((symbol-function 'region-active-p) (lambda () t)))
                    (agent-shell-quote-region))
                  (xref-go-back)
                  (list :back-at-reading-place (= (point) reading-place))))))
           '(:back-at-reading-place t))))

(ert-deftest agent-shell-insert-xref-go-back-test ()
  "Sending context from another buffer lets `xref-go-back' return to it."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let ((shell (current-buffer))
                    (origin (generate-new-buffer "*agent-shell-origin*"))
                    (agent-shell-prefer-viewport-interaction nil)
                    (xref--history (cons nil nil)))
                (unwind-protect
                    (with-selected-window (frame-first-window)
                      (save-window-excursion
                        (delete-other-windows)
                        (switch-to-buffer origin)
                        (insert "some source")
                        (goto-char 3)
                        (agent-shell-insert :text "context" :shell-buffer shell)
                        (let ((landed-in-shell (eq (window-buffer) shell)))
                          (xref-go-back)
                          (list :landed-in-shell landed-in-shell
                                :back-in-origin (eq (current-buffer) origin)
                                :back-at-point (= (point) 3)))))
                  (kill-buffer origin)))))
           '(:landed-in-shell t :back-in-origin t :back-at-point t))))

(ert-deftest agent-shell--dwim-xref-go-back-test ()
  "Carrying context into a shell lets `xref-go-back' return to its source."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let ((shell (current-buffer))
                    (origin (generate-new-buffer "*agent-shell-origin*"))
                    (agent-shell-prefer-viewport-interaction nil)
                    (xref--history (cons nil nil)))
                (unwind-protect
                    (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                               (lambda (&rest _) shell))
                              ((symbol-function 'agent-shell--context)
                               (lambda (&rest _) "context from source")))
                      (with-selected-window (frame-first-window)
                        (save-window-excursion
                          (delete-other-windows)
                          (switch-to-buffer origin)
                          (insert "some source")
                          (goto-char 3)
                          (agent-shell--dwim)
                          (let ((landed-in-shell (eq (window-buffer) shell)))
                            (xref-go-back)
                            (list :landed-in-shell landed-in-shell
                                  :back-in-origin (eq (current-buffer) origin)
                                  :back-at-point (= (point) 3))))))
                  (kill-buffer origin)))))
           '(:landed-in-shell t :back-in-origin t :back-at-point t))))

(ert-deftest agent-shell--push-origin-test ()
  "Only landing in a shell other than the origin's buffer is pushed."
  (let ((origin-buffer (generate-new-buffer "*agent-shell-origin*"))
        (other (generate-new-buffer "*agent-shell-other*"))
        (shell (generate-new-buffer "*agent-shell-shell*"))
        (xref--history (cons nil nil)))
    (with-current-buffer shell
      (setq major-mode 'agent-shell-mode))
    (unwind-protect
        (with-selected-window (frame-first-window)
          (save-window-excursion
            (switch-to-buffer origin-buffer)
            (let ((origin (point-marker)))
              (agent-shell--push-origin origin)
              (should-error (xref-go-back) :type 'user-error)
              (switch-to-buffer other)
              (agent-shell--push-origin origin)
              (should-error (xref-go-back) :type 'user-error)
              (switch-to-buffer shell)
              (agent-shell--push-origin origin)
              (xref-go-back)
              (should (eq (current-buffer) origin-buffer)))))
      (seq-do #'kill-buffer (list origin-buffer other shell)))))

(ert-deftest agent-shell-quote-region-waits-for-prompt-test ()
  "Quoting before the first prompt waits for it, like other inserts.

An idle shell still starting has no prompt yet.  The quote is held until
`prompt-ready' rather than read into the minibuffer or inserted wherever
the buffer ends."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell-session-strategy 'new)
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (let (asked-minibuffer subscribed-to)
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest _) (setq asked-minibuffer t) ""))
                ((symbol-function 'agent-shell-subscribe-to)
                 (lambda (&rest args) (setq subscribed-to (plist-get args :event))))
                ((symbol-function 'agent-shell--get-region)
                 (lambda (&rest _) '((:content . "picked lines"))))
                ((symbol-function 'agent-shell--typing-at-prompt-p) #'ignore)
                ((symbol-function 'shell-maker-point-at-last-prompt-p) #'ignore)
                ((symbol-function 'shell-maker-busy) #'ignore)
                ((symbol-function 'region-active-p) (lambda () t)))
        (agent-shell-quote-region))
      (should-not asked-minibuffer)
      (should (eq subscribed-to 'prompt-ready))
      (should (string-empty-p (buffer-string))))))

(ert-deftest agent-shell-insert-shell-command-output-into-live-prompt-test ()
  "Command output finishing mid-turn goes to the prompt, not the minibuffer.

Only the inserted code block is rendered, so the turn above the prompt
is left as it was."
  (agent-shell-tests--with-persistent-prompt-shell
   (lambda ()
     (let ((shell-buffer (current-buffer))
           (transcript (buffer-substring-no-properties
                        (point-min) (agent-shell--prompt-input-start)))
           (asked-minibuffer nil))
       (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                  (lambda (&rest _) (setq asked-minibuffer t) ""))
                 ((symbol-function 'read-string) (lambda (&rest _) "echo hello"))
                 ((symbol-function 'agent-shell--current-shell)
                  (lambda (&rest _) shell-buffer))
                 ((symbol-function 'agent-shell--build-command-for-execution)
                  #'identity)
                 ((symbol-function 'agent-shell--display-buffer) #'ignore))
         (agent-shell-insert-shell-command-output)
         (with-timeout (5 (ert-fail "Command output never arrived"))
           (while (not (agent-shell--prompt-input))
             (accept-process-output nil 0.05))))
       (should-not asked-minibuffer)
       (should (string-match-p "hello" (agent-shell--prompt-input)))
       (should (equal (buffer-substring-no-properties
                       (point-min) (agent-shell--prompt-input-start))
                      transcript))))
   :busy t))

(ert-deftest agent-shell-insert-shell-command-output-into-viewport-test ()
  "Command output run from a viewport is appended to its compose buffer.

The viewport switches itself to edit mode, so this works from view mode
too, where the buffer is read-only."
  (let ((viewport-buffer (generate-new-buffer " *agent-shell-viewport-test*"))
        (appended nil))
    (unwind-protect
        (with-current-buffer viewport-buffer
          (setq major-mode 'agent-shell-viewport-view-mode)
          (setq buffer-read-only t)
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "echo hello"))
                    ((symbol-function 'agent-shell--current-shell)
                     (lambda (&rest _) viewport-buffer))
                    ((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) viewport-buffer))
                    ((symbol-function 'agent-shell--can-insert-into-prompt-p)
                     (lambda (&rest _) t))
                    ((symbol-function 'agent-shell--build-command-for-execution)
                     #'identity)
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell-viewport--show-buffer)
                     (lambda (&rest args)
                       (setq appended (plist-get args :append))
                       nil)))
            (agent-shell-insert-shell-command-output)
            (with-timeout (5 (ert-fail "Command output never arrived"))
              (while (not appended)
                (accept-process-output nil 0.05))))
          (should (string-match-p "```shell\n\\$ echo hello\n\nhello" appended))
          (should (string-empty-p (buffer-string))))
      (kill-buffer viewport-buffer))))

(ert-deftest agent-shell-insert-shell-command-output-runs-in-shell-directory-test ()
  "Command runs in the shell buffer's directory, via its file handler.

The calling buffer can sit in a different directory (a viewport), and
remote shells need `make-process' to go through the file handler, or the
command runs locally instead of on the remote host."
  (let ((shell-buffer (generate-new-buffer " *agent-shell-command-directory-test*"))
        process-directory
        process-file-handler)
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'agent-shell-viewport-view-mode)
          (setq default-directory "/home/user/")
          (with-current-buffer shell-buffer
            (setq default-directory "/ssh:user@host:/project/"))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "pwd"))
                    ((symbol-function 'agent-shell--current-shell)
                     (lambda (&rest _) shell-buffer))
                    ((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) (current-buffer)))
                    ((symbol-function 'agent-shell--build-command-for-execution)
                     #'identity)
                    ((symbol-function 'make-process)
                     (lambda (&rest args)
                       (setq process-directory default-directory)
                       (setq process-file-handler (plist-get args :file-handler))
                       (make-symbol "fake-proc")))
                    ((symbol-function 'set-process-query-on-exit-flag) #'ignore)
                    ((symbol-function 'run-at-time) #'ignore))
            (agent-shell-insert-shell-command-output))
          (should (equal process-directory "/ssh:user@host:/project/"))
          (should process-file-handler)
          (when-let ((output-buffer (get-buffer "*pwd*")))
            (kill-buffer output-buffer)))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--insert-to-shell-buffer-deferred-returns-nil-test ()
  "Text held until `prompt-ready' reports no insertion details yet."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell-session-strategy 'new)
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (should-not (agent-shell--insert-to-shell-buffer :text "later"
                                                     :shell-buffer (current-buffer)
                                                     :no-focus t))
    (should (string-empty-p (buffer-string)))))

(ert-deftest agent-shell--insert-to-shell-buffer-lands-above-text-test ()
  "Point lands above inserted text, on a line of its own after earlier input.

An empty prompt lands on the prompt line.  Anything typed or inserted
before gets a blank line to land on, rather than the end of whatever
came before."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let ((input-start (agent-shell--prompt-input-start))
                    (landings nil))
                (cl-letf (((symbol-function 'agent-shell--display-buffer) #'ignore))
                  (seq-doseq (text '("first.el:1" "second.el:2"))
                    (goto-char (point-min))
                    (agent-shell--insert-to-shell-buffer :text text
                                                         :shell-buffer (current-buffer))
                    (push (point) landings)
                    (when (equal text "first.el:1")
                      (insert "blah"))))
                (list :input (buffer-substring-no-properties input-start (point-max))
                      :landings (seq-map (lambda (pos) (- pos input-start))
                                         (seq-reverse landings))))))
           '(:input "blah\n\nfirst.el:1\n\n\n\nsecond.el:2"
             :landings (0 18)))))

(ert-deftest agent-shell--insert-to-shell-buffer-back-to-back-test ()
  "Context sent twice without typing in between stays one blank line apart.

Point stays on the prompt line, above both."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let ((input-start (agent-shell--prompt-input-start)))
                (cl-letf (((symbol-function 'agent-shell--display-buffer) #'ignore))
                  (agent-shell--insert-to-shell-buffer :text "first.el:1"
                                                       :shell-buffer (current-buffer))
                  (agent-shell--insert-to-shell-buffer :text "second.el:2"
                                                       :shell-buffer (current-buffer)))
                (list :input (buffer-substring-no-properties input-start (point-max))
                      :at-prompt (= (point) input-start)))))
           '(:input "\n\nfirst.el:1\n\nsecond.el:2" :at-prompt t))))

(ert-deftest agent-shell-viewport--append-text-test ()
  "Appending to the compose buffer keeps its layout newline."
  (with-temp-buffer
    (insert (propertize "\n" 'cursor-intangible t))
    (should (equal (agent-shell-viewport--append-text "first.el:1")
                   '((:start . 2) (:end . 14) (:landing . 2))))
    (should (equal (agent-shell-viewport--append-text "second.el:2")
                   '((:start . 14) (:end . 27) (:landing . 2))))
    (should (equal (buffer-string) "\n\n\nfirst.el:1\n\nsecond.el:2"))))

(ert-deftest agent-shell--append-to-input-test ()
  "Appended text sits one blank line below the input, under one landing.

An untouched landing is reused, so context sent back to back stays a
single blank line apart.  Typing on it earns the next text a landing of
its own, and trailing blank lines are trimmed either way."
  (with-temp-buffer
    (let ((results nil))
      (push (map-elt (agent-shell--append-to-input :text "a" :input-start 1 :land t)
                     :landing)
            results)
      (push (map-elt (agent-shell--append-to-input :text "b" :input-start 1 :land t)
                     :landing)
            results)
      (push (buffer-string) results)
      (goto-char 1)
      (insert "q")
      (push (map-elt (agent-shell--append-to-input :text "c" :input-start 1 :land t)
                     :landing)
            results)
      (push (buffer-string) results)
      (goto-char (point-max))
      (insert "\n\n \n")
      (push (map-elt (agent-shell--append-to-input :text "d" :input-start 1)
                     :landing)
            results)
      (push (buffer-string) results)
      (should (equal (seq-reverse results)
                     '(1 1 "\n\na\n\nb"
                       10 "q\n\na\n\nb\n\n\n\nc"
                       nil "q\n\na\n\nb\n\n\n\nc\n\nd"))))))

(ert-deftest agent-shell-submit-leaves-refused-input-untouched-test ()
  "A refused prompt leaves what was typed exactly as it was.

The input is read without disturbing the buffer and only cleared once
the prompt is on its way, so nothing has to be reconstructed: point
stays mid-word, surrounding whitespace survives, and undo still sees the
user's own typing rather than a delete and re-insert."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "  hello wor")
              (save-excursion (insert "ld  "))
              (let ((point-before (point))
                    (text-before (buffer-string))
                    (agent-shell-busy-submit-default-function
                     (lambda (_prompt) (user-error "Refused"))))
                (list :signalled (condition-case _ (progn (agent-shell-submit) nil)
                                   (user-error t))
                      :buffer-untouched (equal text-before (buffer-string))
                      :point-kept (= point-before (point)))))
            :busy t)
           '(:signalled t :buffer-untouched t :point-kept t))))

(ert-deftest agent-shell-submit-clears-accepted-input-test ()
  "An accepted prompt is trimmed, handed on, and cleared from the prompt."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "  send me  ")
              (let (seen)
                (let ((agent-shell-busy-submit-default-function
                       (lambda (prompt) (setq seen prompt))))
                  (agent-shell-submit))
                (list :handed-on seen
                      :cleared (string-suffix-p "Claude> " (buffer-string)))))
            :busy t)
           '(:handed-on "send me" :cleared t))))

(cl-defun agent-shell-tests--reroute-last-queued (&key confirm send-error (input "")
                                                       (steering t)
                                                       (default #'agent-shell-busy-submit-queue)
                                                       (override #'agent-shell-busy-submit-steer)
                                                       (reroute #'agent-shell-busy-submit-reroute-queue-to-steer))
  "Queue two prompts, then \\[agent-shell-submit-override] with INPUT typed.

CONFIRM answers the question asked, SEND-ERROR makes sending the steer
signal, and STEERING is whether the agent supports it.  DEFAULT,
OVERRIDE and REROUTE stand in for `agent-shell-busy-submit-default-function',
`agent-shell-busy-submit-override-function' and
`agent-shell-busy-submit-reroute-function' when pressing it, so the two
prompts are queued either way.

Returns what was asked, steered and left pending, and whether it
signalled."
  (agent-shell-tests--with-persistent-prompt-shell
   (lambda ()
     (let (asked steered signalled)
       (insert "just the filenames")
       (agent-shell-submit)
       (insert "sorted by size")
       (agent-shell-submit)
       (insert input)
       (cl-letf (((symbol-function 'agent-shell-steering-supported-p)
                  (lambda (&rest _) steering))
                 ((symbol-function 'y-or-n-p)
                  (lambda (question) (setq asked question) confirm))
                 ((symbol-function 'agent-shell-experimental--send-steering)
                  (lambda (&rest args)
                    (when send-error
                      (error "Send failed"))
                    (setq steered (plist-get args :prompt)))))
         (condition-case nil
             (let ((agent-shell-busy-submit-default-function default)
                   (agent-shell-busy-submit-override-function override)
                   (agent-shell-busy-submit-reroute-function reroute))
               (agent-shell-submit-override))
           (error (setq signalled t))))
       (list :asked asked
             :steered steered
             :pending (map-elt agent-shell--state :pending-prompts)
             :signalled signalled)))
   :busy t))

(ert-deftest agent-shell-submit-override-reroutes-last-queued-test ()
  "An empty \\[agent-shell-submit-override] mid-turn steers the last queued prompt."
  (should (equal (agent-shell-tests--reroute-last-queued :confirm t)
                 '(:asked "Steer \"sorted by size\" instead?"
                   :steered "sorted by size"
                   :pending ("just the filenames")
                   :signalled nil)))
  ;; Whitespace alone counts as an empty prompt.
  (should (equal (agent-shell-tests--reroute-last-queued :confirm t :input "  \n  ")
                 '(:asked "Steer \"sorted by size\" instead?"
                   :steered "sorted by size"
                   :pending ("just the filenames")
                   :signalled nil)))
  ;; Declining leaves the queue as it was.
  (should (equal (agent-shell-tests--reroute-last-queued :confirm nil)
                 '(:asked "Steer \"sorted by size\" instead?"
                   :steered nil
                   :pending ("just the filenames" "sorted by size")
                   :signalled t)))
  ;; A steer that fails to send puts the prompt back.
  (should (equal (agent-shell-tests--reroute-last-queued :confirm t :send-error t)
                 '(:asked "Steer \"sorted by size\" instead?"
                   :steered nil
                   :pending ("just the filenames" "sorted by size")
                   :signalled t)))
  ;; An agent that cannot steer is refused before asking, rather than
  ;; having `agent-shell-busy-submit-steer' queue the prompt right back.
  (should (equal (agent-shell-tests--reroute-last-queued :confirm t :steering nil)
                 '(:asked nil
                   :steered nil
                   :pending ("just the filenames" "sorted by size")
                   :signalled t)))
  ;; Rerouting is disabled when there is no reroute function.
  (should (equal (agent-shell-tests--reroute-last-queued :confirm t :reroute nil)
                 '(:asked nil
                   :steered nil
                   :pending ("just the filenames" "sorted by size")
                   :signalled nil))))

(ert-deftest agent-shell-busy-submit-reroute-queue-to-steer-other-pairs-test ()
  "The built-in reroute declines any pair of functions other than queue and steer.

Taking a submission back depends on how it was submitted, which is
unknown for any other pair, so these are left for a reroute function
written for them."
  (dolist (pair `((,#'agent-shell-busy-submit-queue . ,#'agent-shell-busy-submit-queue)
                  (,#'agent-shell-busy-submit-steer . ,#'agent-shell-busy-submit-steer)
                  (,#'agent-shell-busy-submit-steer . ,#'agent-shell-busy-submit-queue)
                  (,#'agent-shell-busy-submit-queue . ,(lambda (_prompt) nil))))
    (should (equal (agent-shell-tests--reroute-last-queued
                    :confirm t :default (car pair) :override (cdr pair))
                   '(:asked nil
                     :steered nil
                     :pending ("just the filenames" "sorted by size")
                     :signalled nil)))))

(ert-deftest agent-shell-prompt-queue-rejects-blank-test ()
  "Blank prompts are refused rather than queued or submitted."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (let (submitted)
      (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                 (lambda (&rest _) (current-buffer)))
                ((symbol-function 'agent-shell--insert-to-shell-buffer)
                 (lambda (&rest _) (setq submitted t)))
                ((symbol-function 'agent-shell--prompt-queue-echo) #'ignore))
        (should-error (agent-shell--prompt-queue-enqueue :prompt "  \n  ")
                      :type 'user-error)
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) t)))
          (should-error (agent-shell-prompt-queue "\n\n") :type 'user-error))
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) nil)))
          (should-error (agent-shell-prompt-queue "") :type 'user-error))
        (should-not submitted)
        (should-not (map-elt agent-shell--state :pending-prompts))))))

(ert-deftest agent-shell--live-input-prompt-p-zero-length-test ()
  "A collapsed prompt span is not a prompt.

`erase-buffer' and `comint-clear-buffer' leave `comint-last-prompt'
behind with both markers on the same position rather than unsetting it.
Reading that as a live prompt would have `agent-shell--finish-output'
skip the prompt a freshly cleared buffer is waiting for."
  (with-temp-buffer
    (insert "output\n> ")
    (erase-buffer)
    (should-not (agent-shell--live-input-prompt-p
                 (cons (copy-marker (point-min) nil)
                       (copy-marker (point-min) nil))))))

(cl-defun agent-shell-tests--with-persistent-prompt-shell (body &key busy)
  "Call BODY in a shell buffer holding a live prompt, mid-turn when BUSY.

Stands up the least shell the prompt paths need: `comint-mode' for the
markers shell-maker's writers set, a `cat' process for the process mark,
and a prompt printed through the output filter so `comint-last-prompt'
brackets it the way a real one does.  BODY is called with no arguments
and its value returned."
  (let* ((agent-shell-persistent-prompt-enabled t)
         (buffer (generate-new-buffer " *agent-shell-persistent-prompt-test*"))
         (fake-process (start-process "fake-agent" buffer "cat")))
    (set-process-query-on-exit-flag fake-process nil)
    (unwind-protect
        (with-current-buffer buffer
          (comint-mode)
          (setq-local comint-prompt-regexp "^Claude> ")
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state (agent-shell--make-state :buffer buffer))
          ;; A shell cannot be mid-turn without a session, and
          ;; `agent-shell-submit' refuses without one.  Set on the alist
          ;; `agent-shell--make-state' just built, so nothing is shared
          ;; between runs.
          (map-put! (map-elt agent-shell--state :session) :id "session-1")
          (cl-letf (((symbol-function 'shell-maker--process) (lambda () fake-process))
                    ((symbol-function 'shell-maker-busy) (lambda (&rest _) busy)))
            ;; A turn already submitted, with the prompt the shell prints
            ;; as soon as the input is dispatched.
            (shell-maker--output-filter fake-process "Claude> ")
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (insert (propertize "list the files<shell-maker-end-of-prompt>\n"
                                  'field 'output)))
            (shell-maker--output-filter fake-process "Claude> ")
            (goto-char (point-max))
            (funcall body)))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (kill-buffer buffer))))

(cl-defun agent-shell-tests--window-start-after-growing-above (&key follow-output)
  "Return the window start before and after output grows above it.

Shows two blocks, starts the window at the second, then appends to the
first, following the end when FOLLOW-OUTPUT.
Returns an alist like:

  ((:before . 3021) (:after . 3033))"
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (agent-shell--update-fragment
        :state agent-shell--state
        :block-id "history"
        :body "history"
        :expanded t)
       (agent-shell--update-fragment
        :state agent-shell--state
        :block-id "tail"
        :body (mapconcat (lambda (line)
                           (format "tail line %03d" line))
                         (number-sequence 0 100)
                         "\n")
        :expanded t)
       (goto-char (point-max))
       (set-window-start (selected-window)
                         (save-excursion
                           (goto-char (point-min))
                           (search-forward "tail line 000")
                           (line-beginning-position))
                         t)
       (let ((before (window-start)))
         (cl-letf (((symbol-function 'agent-shell--window-scroll-action)
                    (lambda (_window) (when follow-output 'follow))))
           (agent-shell--update-fragment
            :state agent-shell--state
            :block-id "history"
            :body " grows"
            :append t))
         (list (cons :before before)
               (cons :after (window-start)))))
     :busy t)))

(ert-deftest agent-shell-update-fragment-followed-window-keeps-shifted-start-test ()
  "Output growing above a followed window does not pull it back.
Restoring the old numeric `window-start' would fight shell-maker's tail
following and make the window jump."
  (let ((starts (agent-shell-tests--window-start-after-growing-above
                 :follow-output t)))
    (should (> (map-elt starts :after) (map-elt starts :before)))))

(ert-deftest agent-shell-update-fragment-scrolled-window-restores-start-test ()
  "Output growing above a scrolled-back window leaves it where it was.
Point can remain at end while wheel scrolling moves the live end out of
view, so `eobp' alone must not decide."
  (let ((starts (agent-shell-tests--window-start-after-growing-above)))
    (should (= (map-elt starts :after) (map-elt starts :before)))))

(ert-deftest agent-shell-pin-end-to-window-bottom-test ()
  "Pinning leaves a single blank line below the end."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (set-window-start (selected-window) (line-beginning-position -3) t)
      (agent-shell--pin-end-to-window-bottom)
      (should (= (count-lines (window-start) (point-max))
                 (1- (window-body-height))))
      (should (eobp)))))

(ert-deftest agent-shell--print-prompt-pins-end-to-window-bottom-test ()
  "Submitting shows the new prompt with a blank line below it.
Holds whatever `scroll-conservatively' is, as other packages reset it."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (setq-local scroll-conservatively 0)
       (let ((inhibit-read-only t))
         (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n")
                 "\n"))
       (cl-letf (((symbol-function 'shell-maker-prompt) (lambda (_) "Claude> "))
                 ((symbol-function 'agent-shell--animate-busy-prompt) #'ignore))
         (agent-shell--print-prompt))
       (should (eobp))
       (should (= (count-lines (window-start) (point-max))
                  (1- (window-body-height)))))
     :busy t)))

(ert-deftest agent-shell-pin-end-to-window-bottom-avoids-recenter-test ()
  "Pinning avoids `recenter', which has redisplay move a hidden point.
That took point off a permission request's button in chat mode."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (let ((recentered nil)
            (forced nil)
            (set-start (symbol-function 'set-window-start)))
        (cl-letf (((symbol-function 'recenter)
                   (lambda (&rest _) (setq recentered t)))
                  ((symbol-function 'set-window-start)
                   (lambda (window start &optional noforce)
                     (unless noforce
                       (setq forced t))
                     (funcall set-start window start noforce))))
          (agent-shell--pin-end-to-window-bottom))
        (should-not recentered)
        (should-not forced)))))

(ert-deftest agent-shell-pin-end-to-window-bottom-short-buffer-test ()
  "A buffer too short to fill its window starts at the top."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "one\ntwo")
      (agent-shell--pin-end-to-window-bottom)
      (should (= (window-start) (point-min))))))

(ert-deftest agent-shell-pin-end-to-window-bottom-skips-readers-test ()
  "A window whose point is not at the end stays where it was."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (goto-char (point-min))
      (set-window-start (selected-window) (point-min) t)
      (agent-shell--pin-end-to-window-bottom)
      (should (= (window-start) (point-min)))
      (should (bobp)))))

(ert-deftest agent-shell-pin-end-to-window-bottom-keeps-point-in-view-test ()
  "Pinning leaves the window alone when it would hide point."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (goto-char (point-min))
      (set-window-start (selected-window) (point-min) t)
      (agent-shell--pin-end-to-window-bottom (list (selected-window)))
      (should (= (window-start) (point-min))))))

(ert-deftest agent-shell-update-fragment-shows-end-of-grown-draft-test ()
  "Output brings back the end of a draft pushed out of view by editing it.
Unless the window was scrolled back since."
  (dolist (scrolled-back '(nil t))
    (save-window-excursion
      (agent-shell-tests--with-persistent-prompt-shell
       (lambda ()
         (switch-to-buffer (current-buffer))
         (agent-shell--update-fragment
          :state agent-shell--state
          :block-id "history"
          :body (mapconcat #'number-to-string (number-sequence 1 100) "\n")
          :expanded t)
         (insert "head tail")
         (agent-shell--pin-end-to-window-bottom (list (selected-window)))
         (backward-char 4)
         (insert "\none\ntwo\nthree\n")
         (when scrolled-back
           (set-window-start nil (save-excursion
                                   (goto-char (window-start))
                                   (pos-bol -4))
                             t))
         (let ((start (window-start)))
           (cl-letf (((symbol-function 'pos-visible-in-window-p)
                      (lambda (_pos _window &optional partially) partially)))
             (agent-shell--update-fragment
              :state agent-shell--state
              :block-id "more"
              :body "more output"
              :expanded t))
           (should (looking-at-p "tail\\'"))
           (if scrolled-back
               (should (= (window-start) start))
             (should (= (window-start)
                        (agent-shell--window-start-displaying-buffer-end))))))
       :busy t))))

(cl-defun agent-shell-tests--pinned-buffers (&key follow-output viewport-buffer update)
  "Return the buffers pinned to the bottom by calling UPDATE in a shell.

Windows follow the end when FOLLOW-OUTPUT.  VIEWPORT-BUFFER, when given,
is the shell's viewport, shown in its place."
  (let ((pinned nil))
    (save-window-excursion
      (agent-shell-tests--with-persistent-prompt-shell
       (lambda ()
         (set-window-buffer (selected-window) (or viewport-buffer (current-buffer)))
         (cl-letf (((symbol-function 'agent-shell--window-scroll-action)
                    (lambda (_window) (when follow-output 'follow)))
                   ((symbol-function 'agent-shell-viewport--buffer)
                    (lambda (&rest _) viewport-buffer))
                   ((symbol-function 'agent-shell--pin-end-to-window-bottom)
                    (lambda (&rest _) (push (current-buffer) pinned))))
           (funcall update)))
       :busy t))
    pinned))

(ert-deftest agent-shell--window-scroll-action-test ()
  "Where point is, and whether the end is in view, decides what output does."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (insert "draft")
       (dolist (case `(((:point . ,(point-max)) (:end-visible . t) (:action . follow))
                       ((:point . ,(- (point-max) 2)) (:end-visible . t) (:action . follow))
                       ;; Clipped by resizing the window.
                       ((:point . ,(point-max)) (:end-visible . nil) (:action . follow))
                       ((:point . ,(point-max)) (:end-visible . nil)
                        (:scrolled-back . t) (:action . hold))
                       ((:point . ,(- (point-max) 2)) (:end-visible . nil)
                        (:scrolled-back . t) (:action . nil))
                       ((:point . ,(point-min)) (:end-visible . nil)
                        (:scrolled-back . t) (:action . hold))
                       ;; Editing the draft pushed the end out of view.
                       ((:point . ,(- (point-max) 2)) (:end-visible . nil) (:action . follow))
                       ((:point . ,(car comint-last-prompt)) (:end-visible . t) (:action . nil))
                       ((:point . ,(car comint-last-prompt)) (:end-visible . nil)
                        (:scrolled-back . t) (:action . hold))
                       ((:point . ,(point-min)) (:end-visible . t) (:action . nil))))
         (goto-char (map-elt case :point))
         (cl-letf (((symbol-function 'pos-visible-in-window-p)
                    (lambda (_pos _window &optional partially)
                      (or partially (map-elt case :end-visible))))
                   ((symbol-function 'agent-shell--window-scrolled-back-p)
                    (lambda (_window) (map-elt case :scrolled-back))))
           (should (eq (agent-shell--window-scroll-action (selected-window))
                       (map-elt case :action))))))
     :busy t)))

(ert-deftest agent-shell--window-scroll-action-inhibited-test ()
  "Inhibiting auto-scroll skips the visibility checks altogether."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((shell-maker-inhibit-auto-scroll t)
            (checked nil))
        (cl-letf (((symbol-function 'pos-visible-in-window-p)
                   (lambda (&rest _) (setq checked t))))
          (should-not (agent-shell--window-scroll-action (selected-window)))
          (should-not checked))))))

(cl-defun agent-shell-tests--request-permission-while-scrolled-back (&key lines chat viewport-buffer)
  "Check a permission request takes point when scrolled back by LINES.

Output landing right after must leave point on the request, and nothing
may force the start the window was scrolled back to, which would keep
the request out of view.

With CHAT, labels are redrawn after each change, as chat mode does.
VIEWPORT-BUFFER, when given, is the shell's viewport, shown in its place."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (let* ((shell-buffer (current-buffer))
              (shown-buffer (or viewport-buffer shell-buffer))
              (window (selected-window))
              (forced nil)
              (set-start (symbol-function 'set-window-start))
              (relabel (lambda ()
                         (when chat
                           (agent-shell-chat--relabel-buffer shell-buffer))))
              (output (lambda (block-id text)
                        (agent-shell--update-fragment
                         :state agent-shell--state
                         :block-id block-id
                         :body text
                         :append t
                         :expanded t
                         :above-last-prompt t)
                        (funcall relabel)))
              (on-request-p (lambda ()
                              (get-text-property (window-point window)
                                                 'agent-shell-permission-button
                                                 shown-buffer))))
         (setq-local agent-shell-chat--labeled chat)
         (set-window-buffer window shown-buffer)
         (cl-letf (((symbol-function 'pos-visible-in-window-p)
                    (lambda (pos window &rest _)
                      (with-current-buffer (window-buffer window)
                        (<= (window-start window)
                            pos
                            (save-excursion
                              (goto-char (window-start window))
                              (forward-line (1- (window-body-height window)))
                              (line-end-position))))))
                   ((symbol-function 'set-window-start)
                    (lambda (window start &optional noforce)
                      (unless noforce
                        (setq forced t))
                      (funcall set-start window start noforce)))
                   ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                   ((symbol-function 'agent-shell--text-change-unsafe-p) #'ignore)
                   ((symbol-function 'agent-shell-viewport--buffer)
                    (lambda (&rest _) viewport-buffer)))
           (funcall output "earlier" (mapconcat #'number-to-string (number-sequence 1 200) "\n\n"))
           (with-current-buffer shown-buffer
             (agent-shell--jump-to-position (point-max))
             (agent-shell--pin-end-to-window-bottom (list window))
             (goto-char (window-start window))
             (forward-line (- lines))
             (set-window-start window (point))
             (set-window-point window (point))
             (should (eq (agent-shell--window-scroll-action window) 'hold)))
           (setq forced nil)
           (agent-shell--on-request
            :state agent-shell--state
            :acp-request '((id . "req-1")
                           (method . "session/request_permission")
                           (params . ((toolCall . ((toolCallId . "tc-1")
                                                   (title . "Run command")
                                                   (status . "pending")
                                                   (kind . "execute")))
                                      (options . [((kind . "allow_once")
                                                   (name . "Allow")
                                                   (optionId . "opt-allow"))])))))
           (funcall relabel)
           (should (funcall on-request-p))
           (should (eq (with-current-buffer shown-buffer
                         (agent-shell--window-scroll-action window))
                       'jump))
           (funcall output "later" "more output")
           (should (funcall on-request-p))
           ;; Like a tool running in parallel, above the request.
           (funcall output "earlier" "\n\ngrows above")
           (should (funcall on-request-p))
           (should-not forced))))
     :busy t)))

(ert-deftest agent-shell-permission-request-while-scrolled-back-test ()
  "A permission request takes point, however far the shell is scrolled back."
  (dolist (lines '(3 300))
    (agent-shell-tests--request-permission-while-scrolled-back :lines lines)))

(ert-deftest agent-shell-permission-request-while-scrolled-back-chat-mode-test ()
  "Redrawing chat labels leaves point on a permission request."
  (dolist (lines '(3 300))
    (agent-shell-tests--request-permission-while-scrolled-back :lines lines :chat t)))

(ert-deftest agent-shell-permission-request-while-scrolled-back-viewport-test ()
  "A permission request takes point in the viewport too."
  (dolist (lines '(3 300))
    (with-temp-buffer
      (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
        (agent-shell-viewport-view-mode))
      (agent-shell-tests--request-permission-while-scrolled-back
       :lines lines :viewport-buffer (current-buffer)))))

(ert-deftest agent-shell-permission-request-rerendered-keeps-point-on-it-test ()
  "Re-rendering an open permission request leaves point on its button.
Agents may send a tool call's command after requesting permission."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (let ((agent-shell--transcript-file nil)
             (tool-call '((toolCallId . "tc-1")
                          (title . "Run command")
                          (status . "pending")
                          (kind . "execute"))))
         (cl-letf (((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                   ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
           (map-put! agent-shell--state :active-requests '(((:method . "session/prompt"))))
           (agent-shell--on-request
            :state agent-shell--state
            :acp-request `((id . "req-1")
                           (method . "session/request_permission")
                           (params . ((toolCall . ,tool-call)
                                      (options . [((kind . "allow_once")
                                                   (name . "Allow")
                                                   (optionId . "opt-allow"))])))))
           (should (get-text-property (point) 'agent-shell-permission-button))
           (agent-shell--on-notification
            :state agent-shell--state
            :acp-notification `((method . "session/update")
                                (params . ((update . ((sessionUpdate . "tool_call_update")
                                                      ,@tool-call
                                                      (rawInput . ((command . "echo one\necho two")))))))))
           (should (string-search "echo two" (buffer-string)))
           (should (get-text-property (point) 'agent-shell-permission-button)))))
     :busy t)))

(ert-deftest agent-shell--jump-to-position-redraws-chat-labels-first-test ()
  "Chat labels are redrawn before a jump, as they hide what's just added."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (setq-local agent-shell-chat--labeled t)
      (let ((calls nil))
        (cl-letf (((symbol-function 'agent-shell-chat--relabel-buffer)
                   (lambda (_buffer) (push 'relabel calls)))
                  ((symbol-function 'agent-shell--show-jump-target)
                   (lambda (_window) (push 'show calls))))
          (agent-shell--jump-to-position 100))
        (should (equal (reverse calls) '(relabel show)))))))

(ert-deftest agent-shell--show-jump-target-test ()
  "A jump shows the end below it when it fits, else stays near the top."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (let ((jump (lambda (line)
                    (goto-char (point-min))
                    (forward-line (1- line))
                    (agent-shell--jump-to-position (point))
                    (should (= (line-number-at-pos) line)))))
        (funcall jump 195)
        (should (= (count-lines (window-start) (point-max))
                   (1- (window-body-height))))
        (funcall jump 50)
        (should (= (line-number-at-pos (window-start)) 48))))))

(ert-deftest agent-shell--show-input-test ()
  "Input is shown as far as fits from point onwards, unless in view."
  (dolist (case '(((:lines . 5) (:in-view . nil) (:shows . end))
                  ((:lines . 100) (:in-view . nil) (:shows . point))
                  ((:lines . 5) (:in-view . t) (:shows . nil))))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
        (save-excursion
          (insert (make-string (map-elt case :lines) ?\n)))
        (set-window-start nil (point-min) t)
        (cl-letf (((symbol-function 'pos-visible-in-window-p)
                   (lambda (&rest _) (map-elt case :in-view))))
          (agent-shell--show-input))
        (should (= (line-number-at-pos) 200))
        (should (= (window-start)
                   (pcase (map-elt case :shows)
                     ('end (agent-shell--window-start-displaying-buffer-end))
                     ('point (pos-bol -1))
                     (_ (point-min)))))))))

(ert-deftest agent-shell--insert-to-shell-buffer-shows-text-test ()
  "Sent text is scrolled to and stays so as output arrives.
Text inserted without focus leaves the window alone."
  (dolist (no-focus '(nil t))
    (save-window-excursion
      (agent-shell-tests--with-persistent-prompt-shell
       (lambda ()
         (switch-to-buffer (current-buffer))
         (agent-shell--update-fragment
          :state agent-shell--state
          :block-id "history"
          :body (mapconcat #'number-to-string (number-sequence 1 100) "\n")
          :expanded t)
         (set-window-start nil (point-min) t)
         (cl-letf (((symbol-function 'pos-visible-in-window-p)
                    (lambda (_pos &optional _window partially) partially)))
           (agent-shell--insert-to-shell-buffer
            :text (mapconcat #'number-to-string (number-sequence 1 100) "\n")
            :shell-buffer (current-buffer)
            :no-focus no-focus)
           (if no-focus
               (should (= (window-start) (point-min)))
             (should (= (point) (agent-shell--prompt-input-start)))
             (should (= (window-start) (pos-bol -1)))
             (agent-shell--update-fragment
              :state agent-shell--state
              :block-id "more"
              :body "one\ntwo\nthree"
              :expanded t)
             (should (= (point) (agent-shell--prompt-input-start)))
             (should (= (window-start) (pos-bol -1))))))
       :busy t))))

(ert-deftest agent-shell-viewport--show-buffer-shows-text-test ()
  "Text appended to a draft is scrolled to in the compose buffer."
  (let* ((agent-shell-file-completion-enabled nil)
         (shell-buffer (generate-new-buffer "*agent-shell scroll test*"))
         (viewport-buffer (generate-new-buffer "*agent-shell scroll test* [viewport]"))
         (lines (mapconcat #'number-to-string (number-sequence 1 100) "\n")))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) viewport-buffer))
                    ((symbol-function 'agent-shell-viewport--busy-p) #'ignore)
                    ((symbol-function 'agent-shell-viewport--position) #'ignore)
                    ((symbol-function 'agent-shell-viewport--update-header) #'ignore)
                    ((symbol-function 'pos-visible-in-window-p) #'ignore))
            (switch-to-buffer viewport-buffer)
            (agent-shell-viewport-edit-mode)
            (agent-shell-viewport--initialize)
            (insert lines)
            (set-window-start nil (point-min) t)
            (agent-shell-viewport--show-buffer :append lines
                                               :shell-buffer shell-buffer)
            ;; Layout newline, draft and a blank line come before.
            (should (= (line-number-at-pos) 103))
            (should (= (window-start) (pos-bol -1)))))
      (kill-buffer viewport-buffer)
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--window-jump-target-test ()
  "A jump is kept in view until point moves off it."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (agent-shell--jump-to-position 100)
      (should (eq (agent-shell--window-scroll-action (selected-window)) 'jump))
      (save-excursion
        (goto-char (point-min))
        (insert "above\n"))
      (should (= (agent-shell--window-jump-target (selected-window)) 106))
      (goto-char (point-min))
      (should-not (agent-shell--window-jump-target (selected-window)))
      (agent-shell--jump-to-position (point-max))
      (should (eq (agent-shell--window-scroll-action (selected-window)) 'follow)))))

(ert-deftest agent-shell--render-pending-restore-leaves-point-at-prompt-test ()
  "Replayed history lands above the prompt, with point left after it."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (map-put! agent-shell--state :pending-restore (agent-shell--make-pending-restore))
       (agent-shell--append-restore-notification
        agent-shell--state
        (agent-shell-tests--make-session-update "user_message_chunk" "Hello"))
       (cl-letf (((symbol-function 'agent-shell--create-bootstrapping-placeholders) #'ignore)
                 ((symbol-function 'agent-shell--emit-event) #'ignore)
                 ((symbol-function 'agent-shell--effective-restore-verbosity)
                  (lambda (_state) 'last))
                 ((symbol-function 'agent-shell--replay-turn)
                  (lambda (state turn)
                    (when turn
                      (agent-shell--update-fragment
                       :state state
                       :block-id "replayed"
                       :body (mapconcat (lambda (line)
                                          (format "replayed %d" line))
                                        (number-sequence 1 200)
                                        "\n\n")
                       :expanded t)))))
         (agent-shell--render-pending-restore agent-shell--state))
       (should (save-excursion
                 (goto-char (car comint-last-prompt))
                 (search-backward "replayed 200" nil t)))
       (should (eobp))
       (should (= (window-point) (point-max)))
       (should (= (agent-shell--prompt-input-start) (point-max)))
       (should (eq (agent-shell--window-scroll-action (selected-window)) 'follow))))))

(ert-deftest agent-shell--window-scroll-action-ignores-unseen-point-test ()
  "Point moved since the last redisplay isn't held back."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (cl-letf (((symbol-function 'pos-visible-in-window-p) #'ignore)
                 ((symbol-function 'agent-shell--window-scrolled-back-p) #'always))
         (should (eq (agent-shell--window-scroll-action (selected-window)) 'follow))
         (goto-char (point-min))
         (should-not (agent-shell--window-scroll-action (selected-window)))))
     :busy t)))

(ert-deftest agent-shell--window-scrolled-back-p-test ()
  "Only a start before the pinned one counts as scrolled back."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (should-not (agent-shell--window-scrolled-back-p (selected-window)))
      (agent-shell--pin-end-to-window-bottom)
      (should-not (agent-shell--window-scrolled-back-p (selected-window)))
      (save-excursion
        (goto-char (point-min))
        (insert "output above\n"))
      (should-not (agent-shell--window-scrolled-back-p (selected-window)))
      (set-window-start (selected-window) (- (window-start) 8) t)
      (should (agent-shell--window-scrolled-back-p (selected-window))))))

(ert-deftest agent-shell--restore-window-positions-never-forces-start-test ()
  "Restoring a start never forces it, so point moved next is scrolled to."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dolist (case '(((:action . hold) (:vscrolls . ((5 t t))))
                      ((:action . nil) (:vscrolls . nil))))
        (let ((starts nil)
              (vscrolls nil))
          (cl-letf (((symbol-function 'set-window-start)
                     (lambda (_window start &optional noforce)
                       (push (list start noforce) starts)))
                    ((symbol-function 'set-window-vscroll)
                     (lambda (_window &rest args) (push args vscrolls))))
            (agent-shell--restore-window-positions
             `(((:window . ,(selected-window))
                (:action . ,(map-elt case :action))
                (:start . 7)
                (:vscroll . 5)
                (:from-end . 0)))))
          (should (equal starts '((7 t))))
          (should (equal vscrolls (map-elt case :vscrolls))))))))

(ert-deftest agent-shell--jump-to-position-test ()
  "Jumping moves point and ends holding a scrolled back window."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (agent-shell--pin-end-to-window-bottom)
      (set-window-start (selected-window) (point-min) t)
      (should (agent-shell--window-scrolled-back-p (selected-window)))
      (agent-shell--jump-to-position 100)
      (should (= (point) (window-point) 100))
      (should-not (agent-shell--window-scrolled-back-p (selected-window))))))

(ert-deftest agent-shell--restore-window-positions-shows-held-point-test ()
  "Holding the view brings a point pushed out of it back in."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (mapconcat #'number-to-string (number-sequence 1 200) "\n"))
      (cl-letf (((symbol-function 'pos-visible-in-window-p) #'ignore))
        (agent-shell--restore-window-positions
         `(((:window . ,(selected-window))
            (:action . hold)
            (:start . ,(point-min))
            (:vscroll . 0)
            (:from-end . 0)))))
      (should (= (window-start) (point-min)))
      (should (= (count-lines (point-min) (point))
                 (/ (window-body-height) 2))))))

(ert-deftest agent-shell-update-fragment-following-keeps-point-in-draft-test ()
  "Following output leaves point where it was in the draft."
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (insert "draft")
       (backward-char 2)
       (cl-letf (((symbol-function 'agent-shell--window-scroll-action)
                  (lambda (_window) 'follow)))
         (agent-shell--update-fragment
          :state agent-shell--state
          :block-id "burst"
          :body (mapconcat #'number-to-string (number-sequence 1 200) "\n")
          :expanded t
          :above-last-prompt t))
       (should (equal (buffer-substring-no-properties (point) (point-max)) "ft"))
       (should (= (count-lines (window-start) (point-max))
                  (1- (window-body-height)))))
     :busy t)))

(ert-deftest agent-shell-update-text-pins-only-while-following-test ()
  "Plain text output pins the shell while following, and only then."
  (let ((update (lambda ()
                  (agent-shell--update-text
                   :state agent-shell--state
                   :block-id "text"
                   :text "hello\n"
                   :create-new t))))
    (should (agent-shell-tests--pinned-buffers :follow-output t :update update))
    (should-not (agent-shell-tests--pinned-buffers :update update))))

(ert-deftest agent-shell-update-fragment-pins-viewport-only-while-following-test ()
  "Fragment output pins the viewport while following, and only then."
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore))
      (agent-shell-viewport-view-mode))
    (let ((viewport-buffer (current-buffer))
          (update (lambda ()
                    (agent-shell--update-fragment
                     :state agent-shell--state
                     :block-id "fragment"
                     :body "hello"
                     :expanded t))))
      (should (memq viewport-buffer
                    (agent-shell-tests--pinned-buffers
                     :follow-output t
                     :viewport-buffer viewport-buffer
                     :update update)))
      (should-not (agent-shell-tests--pinned-buffers
                   :viewport-buffer viewport-buffer
                   :update update)))))

(cl-defun agent-shell-tests--point-and-mark-after-update (&key point-at mark-at update)
  "Return the text at point and mark after a fragment update.

Shows a \"history\" block of numbered lines with \"typed input\" at the
prompt, puts point and mark at the starts of the POINT-AT and MARK-AT
strings, then calls UPDATE with no arguments in the shell buffer.
Returns the eight characters at each, like:

  ((:point . \"line 025\") (:mark . \"typed in\"))"
  (save-window-excursion
    (agent-shell-tests--with-persistent-prompt-shell
     (lambda ()
       (switch-to-buffer (current-buffer))
       (agent-shell--update-fragment
        :state agent-shell--state
        :block-id "history"
        :body (mapconcat (lambda (line)
                           (format "line %03d" line))
                         (number-sequence 0 50)
                         "\n")
        :expanded t)
       (goto-char (point-max))
       (insert "typed input")
       (set-mark (save-excursion
                   (goto-char (point-min))
                   (search-forward mark-at)
                   (match-beginning 0)))
       (goto-char (point-min))
       (search-forward point-at)
       (goto-char (match-beginning 0))
       (funcall update)
       (list (cons :point (buffer-substring-no-properties
                           (point) (min (point-max) (+ (point) 8))))
             (cons :mark (buffer-substring-no-properties
                          (mark t) (min (point-max) (+ (mark t) 8)))))))))

(ert-deftest agent-shell-update-fragment-keeps-point-and-mark-in-typed-input-test ()
  "Output landing above the prompt carries point and mark down with input."
  (should (equal (agent-shell-tests--point-and-mark-after-update
                  :point-at "input"
                  :mark-at "typed"
                  :update (lambda ()
                            (agent-shell--update-fragment
                             :state agent-shell--state
                             :block-id "more"
                             :body "new output"
                             :expanded t)))
                 '((:point . "input")
                   (:mark . "typed in")))))

(ert-deftest agent-shell-update-fragment-keeps-point-and-mark-in-replaced-block-test ()
  "Replacing a block's body leaves point and mark on the text they were on."
  (should (equal (agent-shell-tests--point-and-mark-after-update
                  :point-at "line 025"
                  :mark-at "line 030"
                  :update (lambda ()
                            (agent-shell--update-fragment
                             :state agent-shell--state
                             :block-id "history"
                             :body (mapconcat (lambda (line)
                                                (format "line %03d" line))
                                              (number-sequence 0 50)
                                              "\n")
                             :expanded t)))
                 '((:point . "line 025")
                   (:mark . "line 030")))))

(ert-deftest agent-shell-update-fragment-keeps-point-and-mark-in-appended-block-test ()
  "Appending to a block leaves point and mark on the text they were on."
  (should (equal (agent-shell-tests--point-and-mark-after-update
                  :point-at "line 025"
                  :mark-at "line 030"
                  :update (lambda ()
                            (agent-shell--update-fragment
                             :state agent-shell--state
                             :block-id "history"
                             :body "\nline 051"
                             :append t)))
                 '((:point . "line 025")
                   (:mark . "line 030")))))

(ert-deftest agent-shell--prompt-queue-process-next-merges-test ()
  "All queued prompts are submitted together as one prompt."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "just the filenames")
              (agent-shell-submit)
              (insert "sorted by size")
              (agent-shell-submit)
              (let ((submitted nil))
                (cl-letf (((symbol-function 'agent-shell--insert-to-shell-buffer)
                           (lambda (&rest args)
                             (setq submitted (plist-get args :text)))))
                  (agent-shell--prompt-queue-process-next))
                (list submitted
                      (map-elt agent-shell--state :pending-prompts))))
            :busy t)
           (list "just the filenames\n\nsorted by size" nil))))

(ert-deftest agent-shell--prompt-queue-process-next-without-merge-test ()
  "With merging off, only the first queued prompt is submitted."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "just the filenames")
              (agent-shell-submit)
              (insert "sorted by size")
              (agent-shell-submit)
              (let ((submitted nil)
                    (agent-shell-prompt-queue-merge nil))
                (cl-letf (((symbol-function 'agent-shell--insert-to-shell-buffer)
                           (lambda (&rest args)
                             (setq submitted (plist-get args :text)))))
                  (agent-shell--prompt-queue-process-next))
                (list submitted
                      (map-elt agent-shell--state :pending-prompts))))
            :busy t)
           (list "just the filenames" '("sorted by size")))))

(ert-deftest agent-shell--prompt-queue-summary-test ()
  "Pending prompts are listed by first line, numbered, under their count."
  (let ((agent-shell--state (list (cons :pending-prompts
                                        (list "just the filenames\nno paths"
                                              "sorted by size")))))
    (should (equal (agent-shell--prompt-queue-summary)
                   "Pending prompts: 2

  1: \"just the filenames\"
  2: \"sorted by size\""))))

(ert-deftest agent-shell--prompt-queue-confirm-kill-buffer-test ()
  "Killing a shell with queued prompts asks first, and only then."
  (let ((buffer (generate-new-buffer " *agent-shell-kill-test*"))
        (noninteractive nil)
        (asked nil))
    (unwind-protect
        (with-current-buffer buffer
          (setq-local agent-shell--state (list (cons :pending-prompts
                                                     (list "just the filenames"
                                                           "sorted by size"))))
          (add-hook 'kill-buffer-query-functions
                    #'agent-shell--prompt-queue-confirm-kill-buffer nil t)
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (setq asked prompt)
                       nil)))
            (should-not (kill-buffer buffer))
            (should (equal asked "2 prompts queued.  Kill anyway?"))
            (map-put! agent-shell--state :pending-prompts (list "sorted by size"))
            (should-not (kill-buffer buffer))
            (should (equal asked "1 prompt queued.  Kill anyway?"))
            (setq asked nil)
            (map-put! agent-shell--state :pending-prompts nil)
            (should (kill-buffer buffer))
            (should-not asked)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (kill-local-variable 'kill-buffer-query-functions))
        (kill-buffer buffer)))))

(ert-deftest agent-shell--prompt-queue-confirm-kill-emacs-test ()
  "Exiting asks once when any shell has queued prompts, listing those shells."
  (let ((queued (generate-new-buffer "queued-shell"))
        (idle (generate-new-buffer "idle-shell"))
        (noninteractive nil)
        (asked nil))
    (unwind-protect
        (progn
          (with-current-buffer queued
            (setq-local agent-shell--state (list (cons :pending-prompts
                                                       (list "just the filenames")))))
          (with-current-buffer idle
            (setq-local agent-shell--state (list (cons :pending-prompts nil))))
          (cl-letf (((symbol-function 'agent-shell-buffers)
                     (lambda () (list queued idle)))
                    ((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (push (list prompt
                                   (with-current-buffer "*agent-shell queued prompts*"
                                     (buffer-substring-no-properties (point-min) (point-max))))
                             asked)
                       t)))
            (should (agent-shell--prompt-queue-confirm-kill-emacs))
            (should (equal asked '(("agent-shell: Queued prompts not sent yet.  Exit anyway?"
                                    "queued-shell

Pending prompts: 1

  1: \"just the filenames\""))))
            (should-not (get-buffer "*agent-shell queued prompts*"))
            (setq asked nil)
            (with-current-buffer queued
              (map-put! agent-shell--state :pending-prompts nil))
            (should (agent-shell--prompt-queue-confirm-kill-emacs))
            (should-not asked)))
      (kill-buffer queued)
      (kill-buffer idle))))

(ert-deftest agent-shell--prompt-queue-confirm-kill-emacs-declined-test ()
  "Declining to exit keeps the listing, whose shell names switch to the shell."
  (let ((queued (generate-new-buffer "queued-shell"))
        (noninteractive nil)
        (displayed nil))
    (unwind-protect
        (progn
          (with-current-buffer queued
            (setq-local agent-shell--state (list (cons :pending-prompts
                                                       (list "just the filenames")))))
          (cl-letf (((symbol-function 'agent-shell-buffers)
                     (lambda () (list queued)))
                    ((symbol-function 'y-or-n-p) #'ignore)
                    ((symbol-function 'agent-shell--display-buffer)
                     (lambda (shell-buffer) (setq displayed shell-buffer))))
            (should-not (agent-shell--prompt-queue-confirm-kill-emacs))
            (with-current-buffer "*agent-shell queued prompts*"
              (should (get-buffer-window (current-buffer)))
              (goto-char (point-min))
              (push-button))
            (should (eq displayed queued))))
      (when-let* ((listing (get-buffer "*agent-shell queued prompts*")))
        (quit-windows-on listing t))
      (kill-buffer queued))))

(ert-deftest agent-shell-restart-declined-kill-test ()
  "A declined kill leaves the shell, and its directory cleanup, in place."
  (let ((buffer (generate-new-buffer " *agent-shell-restart-test*"))
        (started nil))
    (unwind-protect
        (with-current-buffer buffer
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state (list (cons :agent-config nil)))
          (setq-local agent-shell--pending-directory-cleanup "/tmp/agent-shell-temp")
          (add-hook 'kill-buffer-query-functions #'ignore nil t)
          (cl-letf (((symbol-function 'agent-shell--current-shell)
                     (lambda () buffer))
                    ((symbol-function 'agent-shell--active-requests-p)
                     #'ignore)
                    ((symbol-function 'agent-shell--start)
                     (lambda (&rest _) (setq started t))))
            (should-error (agent-shell-restart) :type 'user-error))
          (should (buffer-live-p buffer))
          (should (equal agent-shell--pending-directory-cleanup "/tmp/agent-shell-temp"))
          (should-not started))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (kill-local-variable 'kill-buffer-query-functions)
          (setq-local agent-shell--pending-directory-cleanup nil))
        (kill-buffer buffer)))))

(ert-deftest agent-shell-queued-image-keeps-preview-test ()
  "A pasted image keeps its preview through busy queueing and submission."
  (agent-shell-tests--with-persistent-prompt-shell
   (lambda ()
     (insert "describe ")
     (agent-shell-insert :text (propertize "@screenshot.png" 'display 'preview)
                         :no-focus t
                         :shell-buffer (current-buffer))
     (agent-shell-submit)
     (let* ((queued (car (map-elt agent-shell--state :pending-prompts)))
            (at (string-match "@screenshot.png" queued)))
       (should (eq (get-text-property at 'display queued) 'preview)))
     (should-not (agent-shell--prompt-input))
     (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) nil))
               ((symbol-function 'shell-maker-submit) #'comint-send-input))
       (agent-shell--prompt-queue-process-next))
     (goto-char (marker-position comint-last-input-start))
     (should (search-forward "@screenshot.png" comint-last-input-end t))
     (should (eq (get-text-property (- (point) (length "@screenshot.png"))
                                    'display)
                 'preview)))
   :busy t))

(ert-deftest agent-shell--take-prompt-input-test ()
  "Taking the input empties the prompt without removing it.

Submitting mid-turn queues what was typed and leaves the shell with
somewhere to keep typing, so the prompt itself has to survive."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "  just the filenames  ")
              (list (agent-shell--take-prompt-input)
                    (buffer-substring-no-properties (point-min) (point-max))
                    ;; Nothing left to take on a second call.
                    (agent-shell--take-prompt-input))))
           (list "just the filenames"
                 (concat "Claude> list the files<shell-maker-end-of-prompt>\n"
                         "Claude> ")
                 nil))))

(ert-deftest agent-shell-submit-queues-while-busy-test ()
  "Submitting mid-turn queues the text and clears the input.

This is the whole point of keeping a prompt at the buffer end: typing
into a busy shell is type-ahead, not an error to refuse."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "just the filenames")
              (agent-shell-submit)
              (list (map-elt agent-shell--state :pending-prompts)
                    (buffer-substring-no-properties (point-min) (point-max))))
            :busy t)
           (list '("just the filenames")
                 (concat "Claude> list the files<shell-maker-end-of-prompt>\n"
                         "Claude> ")))))

(ert-deftest agent-shell--update-fragment-renders-above-live-prompt-test ()
  "Output rendered mid-turn lands above the prompt, not past the input.

The prompt is live for the whole turn now, so a fragment appended at
`point-max' would land below (and after) whatever the user is typing."
  (let ((text (agent-shell-tests--with-persistent-prompt-shell
               (lambda ()
                 (insert "typed but not submitted")
                 (agent-shell--update-fragment
                  :state agent-shell--state
                  :block-id "answer"
                  :body "Listing"
                  :create-new t)
                 (buffer-substring-no-properties (point-min) (point-max)))
               :busy t)))
    (should (string-match-p "Listing" text))
    (should (string-suffix-p "Claude> typed but not submitted" text))))

(ert-deftest agent-shell--point-in-live-input-p-test ()
  "Single-character keys stay typable at the prompt while the agent works.

`n' and `p' are bound to item navigation, and self-insert instead when a
prompt is being composed.  That used to mean `not busy', which with a
prompt live for the whole turn hijacked exactly the keys type-ahead
needs: a follow-up starting with `n' could not be typed.  Point, not
busy state, decides it."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (list :empty-input (and (agent-shell--point-in-live-input-p) t)
                    :after-typing (progn (insert "no")
                                         (and (agent-shell--point-in-live-input-p) t))
                    ;; Up in the transcript the keys are commands again.
                    :in-output (progn (goto-char (point-min))
                                      (and (agent-shell--point-in-live-input-p) t))))
            :busy t)
           '(:empty-input t :after-typing t :in-output nil))))

(ert-deftest agent-shell--continue-list-item-at-prompt-test ()
  "Typed newlines, TAB and S-TAB edit a list at the live prompt.

The first item shares its line with the prompt, so it is only
recognized once editing is narrowed to the prompt's input.  S-RET runs
`newline' and C-j `electric-newline-and-maybe-indent', and both
continue the list through `post-self-insert-hook'."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (add-hook 'post-self-insert-hook
                        #'agent-shell--continue-list-item nil t)
              (let ((input-start (marker-position (cdr comint-last-prompt))))
                (insert "- first")
                (call-interactively #'newline)
                (insert "second")
                (agent-shell-next-item)
                (list :indented (buffer-substring-no-properties
                                 input-start (point-max))
                      :dedented (progn
                                  (agent-shell-previous-item)
                                  (buffer-substring-no-properties
                                   input-start (point-max)))
                      :numbered (progn
                                  (delete-region input-start (point-max))
                                  (insert "1. step")
                                  (call-interactively
                                   #'electric-newline-and-maybe-indent)
                                  (buffer-substring-no-properties
                                   input-start (point-max)))
                      :ended (progn
                               (call-interactively #'newline)
                               (buffer-substring-no-properties
                                input-start (point-max)))))))
           '(:indented "- first\n  - second"
             :dedented "- first\n- second"
             :numbered "1. step\n2. "
             :ended "1. step\n\n"))))

(ert-deftest agent-shell--list-item-at-prompt-types-bound-characters-test ()
  "Typing `n' or `p' on a list item at the live prompt inserts them.

Both are bound to item navigation, which indents or de-indents a list
item at the prompt, but only for TAB and S-TAB."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (let ((input-start (marker-position (cdr comint-last-prompt))))
                (insert "  - this is a test")
                (dolist (command '((?n . agent-shell-next-item)
                                   (?p . agent-shell-previous-item)))
                  (let ((last-command-event (car command))
                        (this-command (cdr command)))
                    (cl-letf (((symbol-function 'this-command-keys-vector)
                               (lambda () (vector (car command))))
                              ((symbol-function 'key-binding)
                               (lambda (&rest _) (cdr command))))
                      (call-interactively (cdr command)))))
                (buffer-substring-no-properties input-start (point-max)))))
           "  - this is a testnp")))

(ert-deftest agent-shell--continue-list-item-ignores-inserted-text-test ()
  "Pasted or programmatic newlines don't add list markers."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (add-hook 'post-self-insert-hook
                        #'agent-shell--continue-list-item nil t)
              (let ((input-start (marker-position (cdr comint-last-prompt))))
                (insert "- first\n")
                (buffer-substring-no-properties input-start (point-max)))))
           "- first\n")))

(ert-deftest agent-shell--point-in-live-input-p-stale-prompt-test ()
  "A prompt with output streaming below it is not somewhere to type.

Without `agent-shell-persistent-prompt-enabled' that is what a busy shell looks
like: `comint-last-prompt' still points at the submitted prompt, and
point sits at the end of the output rather than in an input area."
  (with-temp-buffer
    (insert "Claude> ")
    (let ((prompt (cons (copy-marker (point-min) nil) (copy-marker (point) nil))))
      (setq-local comint-last-prompt prompt)
      (let ((output-start (point)))
        (insert "streaming answer")
        (put-text-property output-start (point) 'field 'output))
      (goto-char (point-max))
      (should-not (agent-shell--point-in-live-input-p)))))

(ert-deftest agent-shell--with-buffer-narrowed-to-restores-point-test ()
  "Rendering above the prompt leaves point where the user had it.

Narrowing clamps point to the prompt's start and an appending BODY
leaves it there, so without restoring it the cursor jumps out of a
half-typed prompt and lands ahead of the text already typed."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (insert "half typed")
              (list :typing-at-prompt
                    (progn
                      (agent-shell--with-buffer-narrowed-to (agent-shell--live-prompt-start)
                        (let ((inhibit-read-only t))
                          (goto-char (point-max))
                          (insert "streamed\n")))
                      (= (point) (point-max)))
                    ;; Reading further up: point stays on the same text,
                    ;; which the insertion above it has shifted along.
                    :reading-scrollback
                    (progn
                      (goto-char (point-min))
                      (agent-shell--with-buffer-narrowed-to (agent-shell--live-prompt-start)
                        (let ((inhibit-read-only t))
                          (goto-char (point-max))
                          (insert "more\n")))
                      (= (point) (point-min)))))
            :busy t)
           '(:typing-at-prompt t :reading-scrollback t))))

(ert-deftest agent-shell-experimental--steered-prompt-keeps-point-test ()
  "A steered prompt renders above the prompt without moving point.

Point sat at the end of a half-typed prompt and came back on the
prompt's first character, with the user's own draft ahead of it."
  (should (equal (map-elt (agent-shell-tests--render-steered-prompt
                           "just the filenames" :draft "my draft")
                          :point-at-end)
                 t)))

(ert-deftest agent-shell--live-prompt-start-asserts-missing-prompt-test ()
  "A missing prompt is an error rather than a write into the input area.

Everything renders above the prompt while `agent-shell-persistent-prompt-enabled'
is on, so a lost prompt means the next write lands wherever the user
happens to be typing.  Failing names the write that lost it."
  (with-temp-buffer
    (setq-local comint-last-prompt nil)
    (let ((agent-shell-persistent-prompt-enabled nil))
      (should-not (agent-shell--live-prompt-start)))
    (let ((agent-shell-persistent-prompt-enabled t))
      (should-error (agent-shell--live-prompt-start)))))

(ert-deftest agent-shell--live-prompt-start-tolerates-outer-narrowing-test ()
  "Already narrowed above the prompt is not a missing prompt.

Callers nest: a fragment writer narrows above the prompt and the text
writer it calls asks again.  Nothing can land below the prompt from
inside that narrowing, so there is nothing to assert about."
  (agent-shell-tests--with-persistent-prompt-shell
   (lambda ()
     (save-restriction
       (narrow-to-region (point-min) (marker-position (car comint-last-prompt)))
       (should-not (agent-shell--live-prompt-start))))
   :busy t))

(ert-deftest agent-shell--make-error-handler-keeps-live-prompt-test ()
  "An error arriving out of turn must not print a second prompt.

The shell shows a prompt from creation onward, so an error while the
shell is idle (bootstrapping failed, or an out of turn error) already
has a prompt to type into.  Printing another stacks two prompts and
comint strips the highlight off the first one."
  (let ((shell-buf (generate-new-buffer " *test-shell*"))
        (finished 0))
    (unwind-protect
        (with-current-buffer shell-buf
          (comint-mode)
          (setq major-mode 'agent-shell-mode)
          (setq-local agent-shell--state
                      (agent-shell--make-state :buffer shell-buf))
          (insert "output\n")
          (let ((prompt-start (copy-marker (point) nil)))
            (insert "> ")
            (setq-local comint-last-prompt
                        (cons prompt-start (copy-marker (point) nil))))
          (cl-letf (((symbol-function 'agent-shell--update-fragment)
                     (lambda (&rest _)))
                    ((symbol-function 'agent-shell-heartbeat-stop)
                     (lambda (&rest _)))
                    ((symbol-function 'agent-shell--finish-output)
                     (lambda (&rest _) (setq finished (1+ finished)))))
            ;; Idle shell with a live prompt: no new prompt printed.
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) nil)))
              (funcall (agent-shell--make-error-handler
                        :state (agent-shell--state) :shell-buffer shell-buf)
                       '((code . -32603) (message . "Internal error")) "raw")
              (should (equal finished 0)))
            ;; A turn was in flight: its prompt must be reprinted.
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) t)))
              (funcall (agent-shell--make-error-handler
                        :state (agent-shell--state) :shell-buffer shell-buf)
                       '((code . -32603) (message . "Internal error")) "raw")
              (should (equal finished 1)))
            ;; Idle, but output streamed below the prompt left it stale.
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda (&rest _) nil)))
              (let ((out-start (point-max)))
                (goto-char out-start)
                (insert "streamed")
                (put-text-property out-start (point) 'field 'output))
              (funcall (agent-shell--make-error-handler
                        :state (agent-shell--state) :shell-buffer shell-buf)
                       '((code . -32603) (message . "Internal error")) "raw")
              (should (equal finished 2)))))
      (kill-buffer shell-buf))))

(ert-deftest agent-shell--realign-on-change-schedules-regardless-of-width ()
  "Schedule a re-align on every window change, not just width changes.
Regression: content rendered while the buffer was off-screen (a table
laid out with `string-width', an image sized against no window) is not
correct for the display.  Bringing the buffer back into a same-width
window must still schedule a re-render; the per-item staleness decision
belongs to `agent-shell-markdown-rerender-tables' /
`agent-shell-markdown-rerender-images', so this hook must not gate on
the window width being unchanged."
  (with-temp-buffer
    (agent-shell--enable-realign)
    (let ((scheduled 0)
          (shell-buffer (current-buffer)))
      (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'window-buffer) (lambda (_) shell-buffer))
                ((symbol-function 'window-body-width) (lambda (&rest _) 800))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (setq scheduled (1+ scheduled)) 'timer)))
        (agent-shell--realign-on-change 'window)
        (should (= scheduled 1))
        ;; Same width again: a previously off-screen item may now be
        ;; stale, so this must still schedule.
        (agent-shell--realign-on-change 'window)
        (should (= scheduled 2))))))

(ert-deftest agent-shell--realign-on-change-targets-window-buffer ()
  "Schedule the re-align for the window's buffer, not the current one.
Regression (#934): before Emacs 31, buffer-local window change hooks
run with whatever buffer redisplay had current, so a shell window
resized while another window was selected scheduled the re-render
for the selected window's buffer instead."
  (let ((shell-buffer (generate-new-buffer "*realign-shell*"))
        (other-buffer (generate-new-buffer "*realign-other*"))
        (scheduled-for nil))
    (unwind-protect
        (progn
          (with-current-buffer shell-buffer
            (agent-shell--enable-realign))
          (cl-letf (((symbol-function 'window-live-p) (lambda (_) t))
                    ((symbol-function 'run-with-idle-timer)
                     (lambda (_secs _repeat _fn buffer)
                       (push buffer scheduled-for)
                       'timer)))
            ;; Shell window resized while another buffer is current.
            (cl-letf (((symbol-function 'window-buffer)
                       (lambda (_) shell-buffer)))
              (with-current-buffer other-buffer
                (agent-shell--realign-on-change 'window)))
            (should (equal scheduled-for (list shell-buffer)))
            (should (eq (buffer-local-value 'agent-shell--realign-timer
                                            shell-buffer)
                        'timer))
            (should-not (buffer-local-value 'agent-shell--realign-timer
                                            other-buffer))
            ;; Emacs 31 also runs the buffer-change hook for the shell
            ;; buffer when it leaves a window now showing another buffer.
            (setq scheduled-for nil)
            (cl-letf (((symbol-function 'window-buffer)
                       (lambda (_) other-buffer)))
              (with-current-buffer shell-buffer
                (agent-shell--realign-on-change 'window)))
            (should-not scheduled-for)))
      (kill-buffer shell-buffer)
      (kill-buffer other-buffer))))

(ert-deftest agent-shell--realign-on-font-change-schedules-shell-windows ()
  "Schedule a re-align for shell windows when the font changes.
A font change keeps window sizes, so the window change hooks stay
quiet, yet tables laid out in the old font need laying out again."
  (let ((shell-buffer (generate-new-buffer "*realign-shell*"))
        (other-buffer (generate-new-buffer "*realign-other*"))
        (scheduled-for nil))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer shell-buffer
            (agent-shell--enable-realign))
          (dolist (hook '(after-setting-font-hook
                          enable-theme-functions
                          disable-theme-functions))
            (should (memq #'agent-shell--realign-on-font-change
                          (symbol-value hook))))
          (should (memq #'agent-shell--realign-on-font-change
                        (buffer-local-value 'text-scale-mode-hook
                                            shell-buffer)))
          (set-window-buffer (selected-window) shell-buffer)
          (set-window-buffer (split-window) other-buffer)
          (cl-letf (((symbol-function 'run-with-idle-timer)
                     (lambda (_secs _repeat _fn buffer)
                       (push buffer scheduled-for)
                       'timer)))
            (agent-shell--realign-on-font-change)
            ;; Theme hooks pass the theme along.
            (agent-shell--realign-on-font-change 'some-theme))
          (should (equal scheduled-for (list shell-buffer shell-buffer))))
      (kill-buffer shell-buffer)
      (kill-buffer other-buffer))))

(ert-deftest agent-shell--make-permission-actions-orders-allow-before-reject ()
  "Offer allowing before rejecting, whatever order the agent sent.
Regression: Claude Code sends `reject_once' first, which used to render
Deny as the leftmost (and thus default) button."
  (should (equal '("allow_once" "reject_once" "allow_always")
                 (mapcar (lambda (action) (map-elt action :kind))
                         (agent-shell--make-permission-actions
                          '(((kind . "reject_once")
                             (name . "Deny")
                             (optionId . "reject"))
                            ((kind . "allow_once")
                             (name . "Allow Once")
                             (optionId . "allow"))
                            ((kind . "allow_always")
                             (name . "Always Allow")
                             (optionId . "allow-always"))))))))

(ert-deftest agent-shell--make-permission-actions-keeps-same-kind-order ()
  "Keep the agent's order among options sharing a kind.
Only the first of a kind gets a keybinding, so re-ordering them would
move the binding to a different option."
  (let ((actions (agent-shell--make-permission-actions
                  '(((kind . "allow_once")
                     (name . "Allow Once")
                     (optionId . "allow"))
                    ((kind . "allow_once")
                     (name . "Allow this session")
                     (optionId . "allow-session"))
                    ((kind . "reject_once")
                     (name . "Deny")
                     (optionId . "reject"))))))
    (should (equal '("Allow Once" "Allow this session" "Deny")
                   (mapcar (lambda (action) (map-elt action :option)) actions)))
    (should (equal "y" (map-elt (nth 0 actions) :char)))
    (should-not (map-elt (nth 1 actions) :char))))

(ert-deftest agent-shell--render-markdown-runs-external-renderers-by-default ()
  "Render functions see message bodies, the default for every call site."
  (let ((calls 0))
    (let ((agent-shell-markdown-render-functions
           (list (lambda (_context) (setq calls (1+ calls)) nil))))
      (with-temp-buffer
        (insert "Result: \\(x^2\\).")
        (agent-shell--render-markdown)))
    (should (equal 1 calls))))

(ert-deftest agent-shell--render-markdown-suppresses-external-renderers ()
  "Right labels opt out of external Markdown renderers.
An external renderer draws images (e.g. LaTeX math), which single-line
labels already decline via `:render-images'.  Both the buffer-local and
the global hook value must stay quiet."
  (let ((global-calls 0)
        (local-calls 0))
    (let ((global-renderer (lambda (_context)
                             (setq global-calls (1+ global-calls))
                             nil)))
      (add-hook 'agent-shell-markdown-render-functions global-renderer)
      (unwind-protect
          (with-temp-buffer
            (add-hook 'agent-shell-markdown-render-functions
                      (lambda (_context) (setq local-calls (1+ local-calls)) nil)
                      nil t)
            (insert "find . \\( -name '*.nix' \\)")
            (agent-shell--render-markdown :render-images nil
                                          :external-renderers nil))
        (remove-hook 'agent-shell-markdown-render-functions global-renderer)))
    (should (equal 0 global-calls))
    (should (equal 0 local-calls))))

(ert-deftest agent-shell--icon-and-kind-status-kind-label-test ()
  "Kind renders capitalized, unpadded, beside the status icon."
  (let ((label (lambda (status kind)
                 (when-let* ((text (agent-shell--icon-and-kind-status-kind-label
                                    status kind)))
                   (substring-no-properties text)))))
    (should (equal "✓ Command" (funcall label "completed" "execute")))
    (should (equal "◔ Find" (funcall label "in_progress" "search")))
    (should (equal "◔ Command" (funcall label "pending" "execute")))
    (should (equal "✗ Delete" (funcall label "failed" "delete")))
    ;; Underscores read as words.
    (should (equal "✓ Switch Mode" (funcall label "completed" "switch_mode")))
    ;; Kind-less entries (plan steps, group headers) render icon only.
    (should (equal "✓" (funcall label "completed" nil)))
    (should (equal "Read" (funcall label nil "read")))
    (should (equal nil (funcall label nil nil)))))

(ert-deftest agent-shell--icon-and-kind-status-kind-label-faces-test ()
  "The icon tracks status while the kind reads as a section heading."
  ;; Position based: the icon leads, the kind runs to the end.
  (let ((label (agent-shell--icon-and-kind-status-kind-label "completed" "execute")))
    (should (equal 'agent-shell-success
                   (get-text-property 0 'font-lock-face label)))
    (should (equal 'agent-shell-section-heading
                   (get-text-property (1- (length label)) 'font-lock-face label)))))

(ert-deftest agent-shell--thought-process-icon-falls-back-test ()
  "The icon stands aside for the fallback when a display cannot draw it."
  (let ((agent-shell-thought-process-icon "⚹"))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (&rest _) t)))
      (should (equal "⚹" (agent-shell--thought-process-icon))))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (&rest _) nil)))
      (should (equal "◇" (agent-shell--thought-process-icon)))))
  ;; An emptied icon opts out entirely, fallback included.
  (let ((agent-shell-thought-process-icon ""))
    (should (equal nil (agent-shell--thought-process-icon)))))

(ert-deftest agent-shell-make-tool-call-label-titles-render-plain-test ()
  "Titles carry content, so they render plain beside the status label."
  (let ((state '((:tool-calls . (("t1" . ((:kind . "read")
                                          (:status . "completed")
                                          (:title . "file.el"))))))))
    (should (equal 'default
                   (get-text-property
                    0 'font-lock-face
                    (map-elt (agent-shell-make-tool-call-label state "t1") :title))))))

(ert-deftest agent-shell-make-tool-call-label-quiets-paths-test ()
  "Commands standing in for a label abbreviate home and elide long paths."
  (let* ((process-environment (cons "HOME=/home/me" process-environment))
         (title (map-elt (agent-shell-make-tool-call-label
                          '((:tool-calls . (("t1" . ((:kind . "execute")
                                                     (:status . "completed")
                                                     (:title . "cd /home/me/stuff/code/agent-shell/tests/fixtures/app; make")))))
                            (:buffer . nil))
                          "t1")
                         :title)))
    (should (equal (substring-no-properties title)
                   "cd ~/stuff/code/agent-shell/tests/fixtures/app; make"))
    ;; Displays as ~/stuff/code/.../tests/fixtures/app.
    (should (equal (get-text-property (string-search "agent-shell" title) 'display title)
                   "..."))
    (should-not (get-text-property (string-search "code" title) 'display title))
    (should-not (get-text-property (string-search "tests" title) 'display title))))

(ert-deftest agent-shell-update-fragment-reveals-elided-label-path-test ()
  "A rendered label's elided path reveals whole while point is on its line."
  (agent-shell-tests--with-persistent-prompt-shell
   (lambda ()
     (agent-shell--update-fragment
      :state agent-shell--state
      :block-id "t1"
      :label-left "Command"
      :label-right (agent-shell--elide-paths
                    "cd /opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp; make")
      :expanded t)
     (let ((code (save-excursion
                   (goto-char (point-min))
                   (search-forward "emacs-plus")
                   (match-beginning 0))))
       (agent-shell--reveal-elided-paths)
       (should (equal (get-text-property code 'display) "..."))
       (goto-char code)
       (beginning-of-line)
       (agent-shell--reveal-elided-paths)
       (should-not (get-text-property code 'display))
       (should (equal (buffer-substring-no-properties
                       code (+ code (length "emacs-plus@31/31.1/share")))
                      "emacs-plus@31/31.1/share"))))))

(ert-deftest agent-shell-make-tool-call-label-dims-read-line-range-test ()
  "A read's trailing line range renders as an annotation beside its path."
  (let ((title (lambda (kind text)
                 (map-elt (agent-shell-make-tool-call-label
                           `((:tool-calls . (("t1" . ((:kind . ,kind)
                                                      (:status . "completed")
                                                      (:title . ,text))))))
                           "t1")
                          :title))))
    (let ((label (funcall title "read" "file.el (1455 - 1476)")))
      (should (equal 'default (get-text-property 0 'font-lock-face label)))
      (should (equal 'agent-shell-section-annotation
                     (get-text-property (string-search "(" label)
                                        'font-lock-face label))))
    ;; Other kinds keep their parens plain.
    (let ((label (funcall title "edit" "file.el (1455 - 1476)")))
      (should (equal 'default
                     (get-text-property (string-search "(" label)
                                        'font-lock-face label))))))

(ert-deftest agent-shell-make-tool-call-label-multiline-command-test ()
  "A multiline command reads as truncated, so its title ends in an ellipsis.

Showing only the first line makes an innocent-looking \"cd somewhere\"
stand in for whatever else the command runs."
  (let ((label (lambda (title)
                 (substring-no-properties
                  (map-elt (agent-shell-make-tool-call-label
                            `((:tool-calls . (("t1" . ((:kind . "execute")
                                                       (:status . "completed")
                                                       (:title . ,title))))))
                            "t1")
                           :title)))))
    (should (equal "cd /tmp…" (funcall label "cd /tmp\ngrep -n foo bar.el")))
    ;; A lone command stays as-is, trailing newline or not.
    (should (equal "cd /tmp" (funcall label "cd /tmp")))
    (should (equal "cd /tmp" (funcall label "cd /tmp\n")))))

(ert-deftest agent-shell-make-tool-call-label-long-command-fits-line-test ()
  "A long command standing in for a missing description stays on one line.

Claude Code streams a command ahead of its description, so a wrapped
command would otherwise flash as a block before the description lands."
  (let ((state `((:tool-calls . (("t1" . ((:kind . "execute")
                                          (:status . "pending")
                                          (:title . ,(make-string 200 ?x)))))))))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 60)))
      (let ((label (agent-shell-make-tool-call-label state "t1")))
        (should (string-suffix-p "…" (map-elt label :title)))
        (should (<= (+ (string-width (map-elt label :title))
                       (string-width (map-elt label :status)))
                    60))))
    ;; The description replaces the stand-in untouched once it arrives.
    (should (equal "Build it"
                   (substring-no-properties
                    (map-elt (agent-shell-make-tool-call-label
                              `((:tool-calls . (("t1" . ((:kind . "execute")
                                                         (:status . "pending")
                                                         (:title . ,(make-string 200 ?x))
                                                         (:description . "Build it"))))))
                              "t1")
                             :title))))))

(ert-deftest agent-shell--fit-to-window-line-undisplayed-on-split-frame-test ()
  "A buffer shown in no window is measured against a live window.

On a split frame, the root window is an internal window, which has no
body to measure."
  (save-window-excursion
    (delete-other-windows)
    (split-window-right)
    (with-temp-buffer
      (should-not (get-buffer-window (current-buffer) t))
      (should (equal "cd /tmp"
                     (agent-shell--fit-to-window-line
                      :text "cd /tmp" :buffer (current-buffer)))))))

(ert-deftest agent-shell--tag-untagged-output-tags-same-chars-test ()
  "Tagging only the untagged tail covers what a whole-range tag would."
  (with-temp-buffer
    (insert "already tagged" "freshly appended")
    (add-text-properties (point-min) 15 '(field output))
    (agent-shell--tag-untagged-output (point-min) (point-max))
    (should (equal nil (text-property-not-all (point-min) (point-max)
                                              'field 'output)))))

(ert-deftest agent-shell--tag-untagged-output-signals-tail-only-test ()
  "Re-tagging a streamed block reports only the newly appended chars.

`add-text-properties' signals a modification spanning the whole range it
is handed, so re-tagging the whole block per chunk would hand
`jit-lock-after-change' the entire block every time (issue #757)."
  (with-temp-buffer
    (insert "already tagged")
    (add-text-properties (point-min) (point-max) '(field output))
    (let ((signalled '()))
      (add-hook 'after-change-functions
                (lambda (beginning end _length)
                  (push (cons beginning end) signalled))
                nil t)
      (insert "appended")
      (setq signalled '())
      (agent-shell--tag-untagged-output (point-min) (point-max))
      (should (equal '((15 . 23)) signalled)))))

(ert-deftest agent-shell--tag-untagged-output-skips-fully-tagged-test ()
  "A block that needs no tagging signals no modification at all."
  (with-temp-buffer
    (insert "already tagged")
    (add-text-properties (point-min) (point-max) '(field output))
    (let ((signalled '()))
      (add-hook 'after-change-functions
                (lambda (beginning end _length)
                  (push (cons beginning end) signalled))
                nil t)
      (agent-shell--tag-untagged-output (point-min) (point-max))
      (should (equal '() signalled)))))

(ert-deftest agent-shell--make-unhandled-notification-body-links-test ()
  "The feature request link is markdown the renderer turns clickable.

The body is written as markdown rather than propertized by hand, so
this guards the assumption that `agent-shell-markdown' picks the link
up: the markup must be gone and the URL recoverable from the text."
  (let ((rendered (agent-shell-markdown-convert
                   (agent-shell--make-unhandled-notification-body
                    '((method . "some/unknown"))))))
    (should (string-match-p "please file a feature request" rendered))
    (should-not (string-match-p "\\[please file a feature request\\]" rendered))
    (should (equal "https://github.com/xenodium/agent-shell/issues/new/choose"
                   (get-text-property (string-match "please file" rendered)
                                      'agent-shell-markdown-url rendered)))))

(ert-deftest agent-shell--make-file-link-uses-label-verbatim-test ()
  "A file link keeps its label exactly.

These go into the prompt, whose buffer text is sent to the agent, so
`agent-shell--make-button' must not pad or bracket them the way it does
a real button."
  (let ((link (agent-shell--make-file-link :label "@/tmp/notes.org"
                                           :file "/tmp/notes.org"
                                           :hint "open")))
    (should (equal "@/tmp/notes.org" (substring-no-properties link)))
    (should (get-text-property 0 'keymap link))
    (should (eq 'hand (get-text-property 0 'pointer link)))))

(ert-deftest agent-shell--make-button-boxed-test ()
  "A boxed button decorates its text; an unboxed one does not."
  (should (string-match-p "@/tmp/x"
                          (substring-no-properties
                           (agent-shell--make-button :text "@/tmp/x" :boxed nil
                                                     :action #'ignore))))
  (should-not (equal "@/tmp/x"
                     (substring-no-properties
                      (agent-shell--make-button :text "@/tmp/x"
                                                :action #'ignore))))
  ;; Unboxed text keeps whatever face it arrived with, rather than
  ;; merging against a nil box face.
  (should (equal 'agent-shell-link
                 (get-text-property 0 'face
                                    (agent-shell--make-button
                                     :text (propertize "x" 'face 'agent-shell-link)
                                     :boxed nil :action #'ignore)))))

(ert-deftest agent-shell--make-button-follows-button-api-test ()
  "Buttons are found and pressed through button.el."
  (with-temp-buffer
    (let ((pressed '()))
      (insert "before "
              (agent-shell--make-button :text "Allow"
                                        :action (lambda ()
                                                  (interactive)
                                                  (push (cons 'allow (point)) pressed)))
              (agent-shell--make-button :text "Reject"
                                        :action (lambda ()
                                                  (interactive)
                                                  (push (cons 'reject (point)) pressed)))
              " after")
      (should-not (button-at (point-min)))
      (should-not (button-at (1- (point-max))))
      (goto-char (point-min))
      ;; Adjacent buttons stay apart.
      (let* ((allow (next-button (point-min)))
             (reject (next-button allow)))
        (should (string-match-p "Allow" (button-label allow)))
        (should-not (string-match-p "Reject" (button-label allow)))
        (should (string-match-p "Reject" (button-label reject)))
        (should-not (next-button reject))
        ;; Pressing from elsewhere acts with point on the button.
        (push-button (marker-position reject))
        (should (equal pressed (list (cons 'reject (marker-position reject)))))
        (goto-char allow)
        (push-button)
        (should (equal (seq-first pressed)
                       (cons 'allow (marker-position allow))))))))

(ert-deftest agent-shell--make-permission-button-follows-button-api-test ()
  "Every character of a permission button presses it."
  (with-temp-buffer
    (let ((pressed 0))
      (insert (agent-shell--make-permission-button
               :text "Allow (y)" :help "Allow" :navigatable t
               :char "y" :option "Allow"
               :action (lambda () (interactive) (setq pressed (1+ pressed)))))
      (dolist (position (number-sequence (point-min) (1- (point-max))))
        (should (push-button position)))
      (should (= pressed (1- (point-max)))))))

(ert-deftest agent-shell--make-button-keeps-looks-and-keys-test ()
  "Following button.el brings along none of its default looks or keys."
  (let ((link (agent-shell--make-button :text "x" :boxed nil :action #'ignore)))
    ;; `get-text-property' also reads what `category' supplies.
    (dolist (property '(face font-lock-face mouse-face help-echo follow-link))
      (should-not (get-text-property 0 property link)))
    (should (eq 'hand (get-text-property 0 'pointer link)))
    (should (eq #'ignore (lookup-key (get-text-property 0 'keymap link) (kbd "RET"))))
    (should (eq #'ignore (lookup-key (get-text-property 0 'keymap link) [mouse-1])))
    ;; TAB is left to item navigation.
    (should-not (lookup-key (get-text-property 0 'keymap link) (kbd "TAB")))))

(ert-deftest agent-shell--typing-at-prompt-p-test ()
  "A character key typed at the live prompt is input, not a command.

Busy state does not enter into it.  A prompt stays live for the whole
turn (see `agent-shell-persistent-prompt-enabled'), and type-ahead starting
with a bound character like `n' has to reach the buffer rather than
navigate.  Where point is decides it, which
`agent-shell--point-in-live-input-p' answers."
  (let ((last-command-event ?+)
        (this-command 'agent-shell-image-scale-increase))
    (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () [?+]))
              ((symbol-function 'key-binding)
               (lambda (&rest _) 'agent-shell-image-scale-increase)))
      ;; Composing at the live prompt, idle or mid-turn alike.
      (cl-letf (((symbol-function 'agent-shell--point-in-live-input-p)
                 (lambda (&rest _) t)))
        (should (agent-shell--typing-at-prompt-p)))
      ;; Away from the prompt (reading output), it's a command.
      (cl-letf (((symbol-function 'agent-shell--point-in-live-input-p)
                 (lambda (&rest _) nil)))
        (should-not (agent-shell--typing-at-prompt-p)))))
  ;; Invoked as M-x rather than by its key: a command, even at the prompt.
  (let ((last-command-event nil)
        (this-command 'agent-shell-image-scale-increase))
    (cl-letf (((symbol-function 'agent-shell--point-in-live-input-p)
               (lambda (&rest _) t)))
      (should-not (agent-shell--typing-at-prompt-p)))))

(ert-deftest agent-shell--render-deferred-markup-test ()
  "A body ending in image markup or a list item renders once the turn is over.

Streaming holds that markup back in case more of it is still coming
\(a `{width=...}\' block, the rest of the item's line), so nothing else
would ever render it."
  (let ((image-file (make-temp-file "agent-shell-test" nil ".svg")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _d) t))
                  ((symbol-function 'image-supported-file-p) (lambda (_f) t))
                  ((symbol-function 'create-image) (lambda (&rest _) '(image :fake t)))
                  ((symbol-function 'image-flush) (lambda (&rest _) nil))
                  ;; Batch has no font to measure on a faked graphical display.
                  ((symbol-function 'default-font-width) (lambda () 1)))
          (with-temp-buffer
            (insert (format "plot\n\n![alt](%s)" image-file))
            (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
            (agent-shell--render-deferred-markup)
            (should (equal "plot\n\nalt" (buffer-substring-no-properties
                                          (point-min) (point-max))))
            (should (eq 'image (car-safe (get-text-property (1- (point-max))
                                                           'display)))))
          ;; A collapsed body renders too, staying hidden: the render on
          ;; expand isn't marked complete, so skipping it here would leave
          ;; the image raw for good.
          (with-temp-buffer
            (insert (format "plot\n\n![alt](%s)" image-file))
            (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
            (put-text-property (point-min) (point-max) 'invisible t)
            (agent-shell--render-deferred-markup)
            (should (equal "plot\n\nalt" (buffer-substring-no-properties
                                          (point-min) (point-max))))
            (should (eq 'image (car-safe (get-text-property (1- (point-max))
                                                           'display))))
            (should (eq t (get-text-property (1- (point-max)) 'invisible))))
          ;; A body ending in a list item whose newline never arrived.
          (let ((agent-shell-markdown-list-bullets '("•")))
            (with-temp-buffer
              (insert "Steps:\n\n- First\n- **Last** one")
              (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
              (agent-shell--render-markdown)
              (should (string-suffix-p "- Last one" (buffer-substring-no-properties
                                                     (point-min) (point-max))))
              (agent-shell--render-deferred-markup)
              (should (equal "Steps:\n\n• First\n• Last one"
                             (buffer-substring-no-properties (point-min) (point-max))))
              (should (equal "Steps:\n\n- First\n- **Last** one"
                             (agent-shell-markdown-reconstruct (point-min) (point-max))))))
          ;; A body ending in a blockquote line whose newline never arrived.
          (with-temp-buffer
            (insert "Draft:\n\n> Thanks!\n>\n> WDYT?")
            (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
            (agent-shell--render-markdown)
            (should-not (get-text-property (- (point-max) 7) 'display))
            (agent-shell--render-deferred-markup)
            (should (get-text-property (- (point-max) 7) 'display))
            (should (memq 'agent-shell-markdown-blockquote
                          (ensure-list (get-text-property (1- (point-max)) 'face)))))
          ;; A body ending in a header whose newline never arrived.
          (with-temp-buffer
            (insert "Intro\n\n## Summary")
            (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
            (agent-shell--render-markdown)
            (agent-shell--render-deferred-markup)
            (should (equal "Intro\n\nSummary"
                           (buffer-substring-no-properties (point-min) (point-max)))))
          ;; Text outside a fragment body is not a shell rendering target.
          (with-temp-buffer
            (insert (format "plot\n\n![alt](%s)" image-file))
            (agent-shell--render-deferred-markup)
            (should (string-suffix-p (format "![alt](%s)" image-file)
                                     (buffer-substring-no-properties
                                      (point-min) (point-max))))))
      (delete-file image-file))))

(ert-deftest agent-shell--render-deferred-markup-skips-rendered-list-lookalike-test ()
  "A body ending in rendered markup that reads like a list item is left alone.

It would otherwise be re-rendered at the end of every later turn."
  (with-temp-buffer
    (insert "Intro\n\n**1. Step**")
    (put-text-property (point-min) (point-max) 'agent-shell-ui-section 'body)
    (agent-shell--render-markdown)
    (let ((rendered nil))
      (cl-letf (((symbol-function 'agent-shell--render-markdown)
                 (lambda (&rest _) (setq rendered t))))
        (agent-shell--render-deferred-markup))
      (should-not rendered))))

(ert-deftest agent-shell--render-deferred-markup-resets-undo-history-test ()
  "Undo after a turn ending in a table undoes what was typed at the prompt.

The table's last row has no newline, so it renders only at the end of
the turn, re-laying out the table above the prompt.  Undo entries hold
absolute positions, so the input typed in the meantime moves away from
them.  Without a reset, undo would edit the table instead."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (buffer-enable-undo)
              (let ((agent-shell-show-busy-indicator nil)
                    (agent-shell-show-usage-at-turn-end nil)
                    (on-success nil))
                (cl-letf (((symbol-function 'agent-shell--send-request)
                           (lambda (&rest args)
                             (setq on-success (plist-get args :on-success))))
                          ((symbol-function 'agent-shell--prompt-queue-process-next)
                           #'ignore)
                          ((symbol-function 'shell-maker--write-input-ring-history)
                           #'ignore))
                  (agent-shell--send-command :prompt "list the files"
                                             :shell-buffer (current-buffer))
                  (agent-shell--update-fragment
                   :state agent-shell--state
                   :block-id "agent-message"
                   :body "| A |\n|---|\n| longer value |"
                   :create-new t)
                  (goto-char (point-max))
                  (insert "draft")
                  (undo-boundary)
                  (funcall on-success '((stopReason . "end_turn")))
                  ;; Stands in for the command loop, which boundaries the
                  ;; undo list before running the undo command.
                  (undo-boundary)
                  (undo)
                  (list (cons :prompt-input (agent-shell--prompt-input))
                        (cons :table-intact (and (string-match-p
                                                  "│ longer value │" (buffer-string))
                                                 t)))))))
           '((:prompt-input . nil) (:table-intact . t)))))

(ert-deftest agent-shell--delete-fragment-resets-undo-history-test ()
  "Undo after a fragment is deleted undoes what was typed at the prompt.

Deleting a fragment above the prompt (a resolved permission request,
say) pulls the input typed in the meantime up, away from the absolute
positions its undo entries hold.  Without a reset, undo would edit the
output above the prompt instead."
  (should (equal
           (agent-shell-tests--with-persistent-prompt-shell
            (lambda ()
              (buffer-enable-undo)
              (agent-shell--update-fragment
               :state agent-shell--state
               :block-id "agent-message"
               :body "Some agent output"
               :create-new t)
              (agent-shell--update-fragment
               :state agent-shell--state
               :block-id "permission"
               :body "Allow this?"
               :create-new t)
              (goto-char (point-max))
              (insert "draft")
              (undo-boundary)
              (agent-shell--delete-fragment :state agent-shell--state
                                            :block-id "permission")
              ;; Stands in for the command loop, which boundaries the
              ;; undo list before running the undo command.
              (undo-boundary)
              (undo)
              (list (cons :prompt-input (agent-shell--prompt-input))
                    (cons :output-intact (and (string-match-p
                                               "Some agent output" (buffer-string))
                                              t)))))
           '((:prompt-input . nil) (:output-intact . t)))))

(ert-deftest agent-shell-file-display-action-test ()
  "Files open per `agent-shell-file-display-action\'.

The default takes over the current window, as before the setting
existed; an action opening elsewhere leaves the conversation in view,
with the link\'s line range still selected in whichever window the
file landed in."
  (let ((file (make-temp-file "agent-shell-tests" nil nil "one\ntwo\nthree\nfour\n")))
    (unwind-protect
        (with-selected-window (frame-first-window)
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (let ((agent-shell-file-display-action
                   '((display-buffer-reuse-window display-buffer-same-window)))
                  (shell-window (selected-window)))
              (agent-shell-markdown-visit-file :file file :line-start 2 :line-end 3)
              ;; Took over the window the link was followed from.
              (should (eq shell-window (selected-window)))
              (should (equal (file-truename file)
                             (file-truename (buffer-file-name))))
              (should (equal "two\nthree"
                             (buffer-substring-no-properties (point) (mark)))))
            (when (find-buffer-visiting file)
              (kill-buffer (find-buffer-visiting file)))
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (let ((agent-shell-file-display-action '(display-buffer-pop-up-window))
                  (shell-window (selected-window)))
              (agent-shell-markdown-visit-file :file file :line-start 2 :line-end 3)
              ;; The conversation stays on screen, the file lands elsewhere.
              (should-not (eq shell-window (selected-window)))
              (should (window-live-p shell-window))
              (should (equal "*scratch*" (buffer-name (window-buffer shell-window))))
              (should (equal (file-truename file)
                             (file-truename (buffer-file-name))))
              (should (equal "two\nthree"
                             (buffer-substring-no-properties (point) (mark)))))))
      (when (find-buffer-visiting file)
        (kill-buffer (find-buffer-visiting file)))
      (delete-file file))))

(ert-deftest agent-shell-file-display-action-showing-nothing-test ()
  "An action showing no window is legal rather than an error.

`display-buffer-no-window\' with `allow-no-window\' returns nil, which
`select-window\' would otherwise choke on."
  (let ((file (make-temp-file "agent-shell-tests" nil nil "one\ntwo\n")))
    (unwind-protect
        (with-selected-window (frame-first-window)
          (save-window-excursion
            (let ((agent-shell-file-display-action
                   '(display-buffer-no-window . ((allow-no-window . t)))))
              (should-not (agent-shell-markdown-visit-file :file file :line-start 2)))))
      (when (find-buffer-visiting file)
        (kill-buffer (find-buffer-visiting file)))
      (delete-file file))))

;;; Tests for scheduled directory cleanup

(ert-deftest agent-shell--clean-up-deletes-pending-directory-test ()
  "Test killing a shell deletes the directory it scheduled."
  (let ((temp-dir (make-temp-file "temp-" t))
        ;; Trashing can outlive the kill, so assert on an outright delete.
        (delete-by-moving-to-trash nil))
    (unwind-protect
        (progn
          (with-current-buffer (generate-new-buffer " *agent-shell-cleanup-test*")
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state (agent-shell--make-state))
            (setq-local agent-shell--pending-directory-cleanup temp-dir)
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (kill-buffer))
          (should-not (file-directory-p temp-dir)))
      (when (file-directory-p temp-dir)
        (delete-directory temp-dir t)))))

(ert-deftest agent-shell--clean-up-ignores-default-directory-test ()
  "Test cleanup spares the shell's `default-directory'.

A temp shell's `default-directory' can end up outside the directory it
created (project detection resolves \"/tmp\" as the root when
\"/tmp/.git\" exists).  Cleanup must delete what was scheduled, never
where the buffer happens to point."
  (let ((temp-dir (make-temp-file "temp-" t))
        (sibling-file (make-temp-file "agent-shell-bystander"))
        (delete-by-moving-to-trash nil))
    (unwind-protect
        (progn
          (with-current-buffer (generate-new-buffer " *agent-shell-cleanup-test*")
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state (agent-shell--make-state))
            (setq-local agent-shell--pending-directory-cleanup temp-dir)
            (setq-local default-directory temporary-file-directory)
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (kill-buffer))
          (should-not (file-directory-p temp-dir))
          (should (file-directory-p temporary-file-directory))
          (should (file-exists-p sibling-file)))
      (when (file-directory-p temp-dir)
        (delete-directory temp-dir t))
      (delete-file sibling-file))))

(ert-deftest agent-shell--clean-up-without-pending-directory-test ()
  "Test cleanup deletes nothing when no directory was scheduled.

Shells working in the user's own directories schedule nothing, so the
cleanup every shell runs has nothing to delete."
  (let ((project-dir (make-temp-file "agent-shell-project" t))
        (delete-by-moving-to-trash nil))
    (unwind-protect
        (progn
          (with-current-buffer (generate-new-buffer " *agent-shell-cleanup-test*")
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state (agent-shell--make-state))
            (setq-local default-directory project-dir)
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (kill-buffer))
          (should (file-directory-p project-dir)))
      (delete-directory project-dir t))))

(ert-deftest agent-shell-restart-inherits-pending-directory-cleanup-test ()
  "Test restarting a temp shell hands its directory to the new shell.

Restart kills the shell buffer, so the outgoing buffer must unschedule
the directory and the incoming one take it over.  Otherwise the restarted
shell is left working in a directory that was just deleted."
  (let ((temp-dir (make-temp-file "temp-" t))
        (delete-by-moving-to-trash nil)
        (new-shell-buffer nil)
        (shell-buffer (generate-new-buffer " *agent-shell-restart-test*")))
    (unwind-protect
        (progn
          (with-current-buffer shell-buffer
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state (agent-shell--make-state))
            (setq-local agent-shell--pending-directory-cleanup temp-dir)
            (add-hook 'kill-buffer-hook #'agent-shell--clean-up nil t)
            (cl-letf (((symbol-function 'agent-shell--start)
                       (lambda (&rest _args)
                         (setq new-shell-buffer
                               (generate-new-buffer " *agent-shell-restart-test-new*"))))
                      ((symbol-function 'shell-maker-set-buffer-name) #'ignore)
                      ((symbol-function 'agent-shell--display-buffer) #'ignore)
                      ((symbol-function 'agent-shell-viewport--show-buffer) #'ignore))
              (agent-shell-restart)))
          (should (file-directory-p temp-dir))
          (should (equal (buffer-local-value 'agent-shell--pending-directory-cleanup
                                             new-shell-buffer)
                         temp-dir)))
      (when (buffer-live-p shell-buffer)
        (kill-buffer shell-buffer))
      (when (buffer-live-p new-shell-buffer)
        (kill-buffer new-shell-buffer))
      (when (file-directory-p temp-dir)
        (delete-directory temp-dir t)))))
(ert-deftest agent-shell-restart-keeps-fixed-name-test ()
  "Test restarting passes on a fixed name as is, and a generated one's base."
  (dolist (fixed '(t nil))
    (let ((start-args nil)
          (new-shell-buffer nil)
          (shell-buffer (generate-new-buffer "Claude @ proj: Old title")))
      (unwind-protect
          (progn
            (with-current-buffer shell-buffer
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell--state (agent-shell--make-state))
              (map-put! agent-shell--state :base-buffer-name "Claude @ proj")
              (when fixed
                (setq-local agent-shell-buffer-name-format 'fixed))
              (cl-letf (((symbol-function 'agent-shell--start)
                         (lambda (&rest args)
                           (setq start-args args)
                           (setq new-shell-buffer
                                 (generate-new-buffer " *agent-shell-restart-test-new*"))))
                        ((symbol-function 'agent-shell--display-buffer) #'ignore)
                        ((symbol-function 'agent-shell-viewport--show-buffer) #'ignore))
                (agent-shell-restart)))
            (should (equal (plist-get start-args :buffer-name)
                           (if fixed
                               "Claude @ proj: Old title"
                             "Claude @ proj")))
            (should (eq (plist-get start-args :fixed-buffer-name) fixed)))
        (when (buffer-live-p shell-buffer)
          (kill-buffer shell-buffer))
        (when (buffer-live-p new-shell-buffer)
          (kill-buffer new-shell-buffer))))))

(ert-deftest agent-shell-experimental--make-session-steering-request-test ()
  "Test `agent-shell-experimental--make-session-steering-request'."
  (let ((request (agent-shell-experimental--make-session-steering-request
                  :session-id "sess-1"
                  :prompt '(((type . "text") (text . "actually, just the filenames"))))))
    (should (equal (map-elt request :method) "_session/steering"))
    (should (equal (map-nested-elt request '(:params sessionId)) "sess-1"))
    ;; Sent as a vector so it serializes to a JSON array, like session/prompt.
    (should (vectorp (map-nested-elt request '(:params prompt))))
    (should (equal (map-nested-elt request '(:params prompt))
                   [((type . "text") (text . "actually, just the filenames"))]))
    ;; Opts out of the agent starting a turn of its own when none is running.
    (should (equal (map-nested-elt request '(:params _meta steering idleBehavior))
                   "promptRequired")))
  (should-error (agent-shell-experimental--make-session-steering-request
                 :prompt '(((type . "text") (text . "hi")))))
  (should-error (agent-shell-experimental--make-session-steering-request
                 :session-id "sess-1")))

(cl-defun agent-shell-tests--steer-guard (&key busy supported status confirm
                                               (prompt "actually, just the filenames"))
  "Invoke `agent-shell-prompt-steer' on PROMPT and report what its guards decided.

BUSY, SUPPORTED and STATUS are what `shell-maker-busy',
`agent-shell-steering-supported-p' and `agent-shell-status' report.
CONFIRM is how the user answers, should a guard ask.

Returns `steered' when the prompt reached the agent, `submitted' when it
started a turn of its own instead, or the `user-error' message explaining
why it did neither."
  (cl-letf (((symbol-function 'agent-shell--shell-buffer)
             (lambda (&rest _) (current-buffer)))
            ((symbol-function 'agent-shell--insert-to-shell-buffer)
             (lambda (&rest _) 'submitted))
            ((symbol-function 'shell-maker-busy) (lambda (&rest _) busy))
            ((symbol-function 'agent-shell-steering-supported-p)
             (lambda (&rest _) supported))
            ((symbol-function 'agent-shell-status) (lambda (&rest _) status))
            ((symbol-function 'y-or-n-p) (lambda (&rest _) confirm))
            ((symbol-function 'agent-shell--state) (lambda (&rest _) nil))
            ((symbol-function 'agent-shell-experimental--send-steering)
             (lambda (&rest _) 'steered)))
    (condition-case error
        (agent-shell-prompt-steer prompt)
      (user-error (error-message-string error)))))

(ert-deftest agent-shell-prompt-steer-test ()
  "Test `agent-shell-prompt-steer' guards choose to steer, submit or refuse."
  (should (eq (agent-shell-tests--steer-guard :busy t :supported t :status 'busy)
              'steered))
  ;; An idle agent has no turn to join, so the prompt starts its own.
  (should (eq (agent-shell-tests--steer-guard :busy nil :supported t :status 'ready)
              'submitted))
  ;; Even one that cannot steer, since steering is not what happens here.
  (should (eq (agent-shell-tests--steer-guard :busy nil :supported nil :status 'ready)
              'submitted))
  ;; An agent that never advertised steering is only ever queued to.
  (should (equal (agent-shell-tests--steer-guard :busy t :supported nil :status 'busy)
                 "This agent does not support steering"))
  ;; Steering a shell awaiting a permission answer can interrupt the turn,
  ;; which rejects that permission too, so it is the user's call to make.
  (should (equal (agent-shell-tests--steer-guard :busy t :supported t :status 'blocked
                                                 :confirm nil)
                 "Steering cancelled"))
  (should (eq (agent-shell-tests--steer-guard :busy t :supported t :status 'blocked
                                              :confirm t)
              'steered))
  ;; A blank prompt is refused on either path.  Steering bypasses
  ;; shell-maker entirely, and letting one through when idle would silently
  ;; reprint the shell prompt rather than say why nothing happened.
  (should (equal (agent-shell-tests--steer-guard :busy t :supported t :status 'busy
                                                 :prompt "  \n ")
                 "No prompt given"))
  (should (equal (agent-shell-tests--steer-guard :busy nil :supported t :status 'ready
                                                 :prompt "  \n ")
                 "No prompt given")))

(ert-deftest agent-shell-prompt-steer-guards-before-reading-test ()
  "Test `agent-shell-prompt-steer' refuses before asking for a prompt.

Reading first would make the user compose a prompt only to have it
refused, leaving the text recoverable from `minibuffer-history' alone."
  (cl-letf (((symbol-function 'agent-shell--shell-buffer)
             (lambda (&rest _) (current-buffer)))
            ((symbol-function 'shell-maker-busy) (lambda (&rest _) t))
            ((symbol-function 'agent-shell-steering-supported-p)
             (lambda (&rest _) nil))
            ((symbol-function 'agent-shell--prompt-queue-read)
             (lambda (&rest _) (error "Asked for a prompt before refusing"))))
    (should (equal (condition-case error
                       (agent-shell-prompt-steer)
                     (user-error (error-message-string error)))
                   "This agent does not support steering"))))

(cl-defun agent-shell-tests--steer-outcome (&key outcome busy request-failed)
  "Steer a prompt, answer with OUTCOME, and return what became of it.

OUTCOME is the agent's answer verbatim, as it arrives on the wire.  BUSY
is what `shell-maker-busy' reports while the answer is handled: a shell
that has not yet processed its own `session/prompt' response is still
busy even though the agent says the turn ended.  REQUEST-FAILED answers
the request itself with an error instead.

Returns the things that happened, in order: `rendered' (shown as a user
prompt in the running turn), `submitted' (sent as an ordinary prompt),
`queued' (added to the pending queue), `reported' (explained in a shell
fragment) and `interrupted' (the running turn cancelled)."
  (let ((happened)
        ;; A turn is running when the guards check, which is what lets the
        ;; steer go out at all.  BUSY is what the shell reports later, when
        ;; the agent's answer comes back.
        (running t)
        ;; A steer is recorded in the input history before it is sent.
        (comint-input-ring (make-ring 10)))
    (cl-letf (((symbol-function 'agent-shell--shell-buffer)
               (lambda (&rest _) (current-buffer)))
              ((symbol-function 'agent-shell--state)
               (lambda (&rest _) (list (cons :buffer (current-buffer))
                                       (cons :session (list (cons :id "sess-1")))
                                       (cons :request-count 0)
                                       (cons :last-entry-type nil))))
              ((symbol-function 'agent-shell-steering-supported-p)
               (lambda (&rest _) t))
              ((symbol-function 'agent-shell-status) (lambda (&rest _) 'busy))
              ((symbol-function 'agent-shell-interrupt)
               (lambda (&rest _) (push 'interrupted happened)))
              ((symbol-function 'shell-maker-busy) (lambda (&rest _) running))
              ((symbol-function 'agent-shell--expand-truncated-regions)
               (lambda (text) text))
              ((symbol-function 'agent-shell--prompt-content-blocks)
               (lambda (text) (vector (list (cons 'type "text")
                                            (cons 'text text)))))
              ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
              ((symbol-function 'agent-shell--send-request)
               (lambda (&rest args)
                 (setq running busy)
                 (if request-failed
                     (funcall (plist-get args :on-failure)
                              '((message . "agent said no")) "raw")
                   (funcall (plist-get args :on-success)
                            (list (cons 'outcome outcome))))))
              ((symbol-function 'agent-shell-experimental--render-steered-prompt)
               (lambda (&rest _) (push 'rendered happened)))
              ((symbol-function 'agent-shell--insert-to-shell-buffer)
               (lambda (&rest _) (push 'submitted happened)))
              ((symbol-function 'agent-shell--prompt-queue-enqueue)
               (lambda (&rest _) (push 'queued happened)))
              ((symbol-function 'agent-shell--update-fragment)
               (lambda (&rest _) (push 'reported happened))))
      (agent-shell-prompt-steer "actually, just the filenames"))
    (nreverse happened)))

(ert-deftest agent-shell-prompt-steer-outcome-test ()
  "Test `agent-shell-prompt-steer' acts on the agent's own answer."
  (should (equal (agent-shell-tests--steer-outcome :outcome "injected") '(rendered)))
  ;; The turn had ended and the agent handed the prompt back, so send it as
  ;; an ordinary one.  Claude only, and only because the request opts in.
  (should (equal (agent-shell-tests--steer-outcome :outcome "promptRequired")
                 '(submitted)))
  (should (equal (agent-shell-tests--steer-outcome :outcome "startedNewTurn")
                 '(reported)))
  ;; Steering never queues: that is `agent-shell-prompt-queue''s job, and a
  ;; queued prompt would reach the agent long after it was asked for.  The
  ;; turn is interrupted so the agent does not carry on in a direction the
  ;; user believes they already corrected.
  (should (equal (agent-shell-tests--steer-outcome :outcome "failed")
                 '(reported interrupted)))
  ;; An outcome no agent answers with today must not read as delivered.
  (should (equal (agent-shell-tests--steer-outcome :outcome "somethingNew")
                 '(reported interrupted)))
  (should (equal (agent-shell-tests--steer-outcome :outcome nil)
                 '(reported interrupted)))
  ;; A request that never got an answer is handled the same way.
  (should (equal (agent-shell-tests--steer-outcome :request-failed t)
                 '(reported interrupted)))
  ;; Submitting into a still-busy shell would error, so it reports too.
  (should (equal (agent-shell-tests--steer-outcome :outcome "promptRequired" :busy t)
                 '(reported interrupted))))

(cl-defun agent-shell-tests--render-steered-prompt (prompt &key idle draft)
  "Render PROMPT into a bare shell buffer mid-turn.

IDLE renders as though the turn ended while the steer was in flight.  A
live input prompt sits at the buffer end either way, because
`agent-shell-persistent-prompt-enabled' is bound on here: the shell keeps one
there for the whole turn, so the steer renders above it whether or not
the turn has ended.  Bound rather than inherited, so this covers the
persistent prompt regardless of which way the default points.

DRAFT is typed at that prompt first, standing for a prompt the user is
part way through composing when the steer lands.

Returns an alist of the resulting buffer text, the `:last-entry-type'
left behind, the `:events' the render emitted, and `:point-at-end',
non-nil when point came back to where the draft was being typed."
  (let* ((agent-shell-persistent-prompt-enabled t)
         (buffer (generate-new-buffer " *agent-shell-steer-render-test*"))
         (fake-process (start-process "fake-agent" buffer "cat")))
    (set-process-query-on-exit-flag fake-process nil)
    (unwind-protect
        (with-current-buffer buffer
          (comint-mode)
          (setq-local comint-prompt-regexp "^Claude> ")
          (let ((state (list (cons :buffer (current-buffer))
                             (cons :chunked-group-count 0)
                             (cons :last-entry-type "agent_message_chunk")
                             (cons :event-subscriptions nil)
                             (cons :agent-config '((:shell-prompt . "Claude> "))))))
            ;; Rendering a steered prompt emits `input-submitted', which is
            ;; dispatched through the shell buffer's own state, so stand
            ;; this buffer up as the shell it stands in for.
            (setq-local agent-shell--state state)
            (setq major-mode 'agent-shell-mode)
            (cl-letf (((symbol-function 'shell-maker--process) (lambda () fake-process))
                      ((symbol-function 'shell-maker-busy) (lambda (&rest _) (not idle))))
              ;; The turn so far: a prompt the user submitted and the
              ;; agent's answer streaming under it.
              (shell-maker--output-filter fake-process "Claude> ")
              (let ((inhibit-read-only t))
                (goto-char (point-max))
                (insert "list the files<shell-maker-end-of-prompt>\nListing "))
              ;; The prompt the shell keeps at the buffer end, waiting on
              ;; input for as long as the turn runs.
              (shell-maker--output-filter fake-process "\nClaude> ")
              (when draft
                (goto-char (point-max))
                (insert draft))
              (let ((events nil))
                (agent-shell-subscribe-to
                 :shell-buffer (current-buffer)
                 :on-event (lambda (event) (push event events)))
                (agent-shell-experimental--render-steered-prompt :state state :prompt prompt)
                (list (cons :text (buffer-substring (point-min) (point-max)))
                      (cons :last-entry-type (map-elt state :last-entry-type))
                      (cons :point-at-end (= (point) (point-max)))
                      (cons :events (nreverse events)))))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (kill-buffer buffer))))

(ert-deftest agent-shell-experimental--render-steered-prompt-test ()
  "Test a steered prompt renders as a closed user prompt.
Neither adapter echoes a steered prompt back, so it is rendered here or
it is nowhere.  The end-of-prompt marker closes it: chat mode reads the
last prompt with no marker after it as the live one, and the prompt bar
hides that."
  ;; A live input prompt sits at the buffer end for the whole turn, and
  ;; whether the turn has ended by the time the agent answers makes no
  ;; difference: rendering into that prompt would put the steer in comint's
  ;; input area, where submitting sends it as input, so it renders above.
  (dolist (idle '(nil t))
    (let ((rendered (agent-shell-tests--render-steered-prompt "just the filenames"
                                                              :idle idle)))
    (should (equal (map-elt rendered :text)
                   (concat "Claude> list the files<shell-maker-end-of-prompt>\n"
                           "Listing \n\n"
                           "Claude> [steer] just the filenames"
                           "<shell-maker-end-of-prompt>\n"
                             "Claude> ")))
      ;; Not "user_message_chunk": that asks the notification dispatch to
      ;; insert an end-of-prompt marker of its own on the next update.
      (should-not (equal (map-elt rendered :last-entry-type) "user_message_chunk")))))

(ert-deftest agent-shell-experimental--steered-prompt-prefix-property-test ()
  "Only the `[steer] ' prefix carries `agent-shell-steer-prefix'.
Chat mode hides that span and labels the prompt as steered instead."
  (let* ((text (map-elt (agent-shell-tests--render-steered-prompt "filenames") :text))
         (prefix (text-property-any 0 (length text) 'agent-shell-steer-prefix t text)))
    (should (equal "[steer] "
                   (substring text prefix (next-single-property-change
                                           prefix 'agent-shell-steer-prefix text))))))

(ert-deftest agent-shell-experimental--steered-image-preview-test ()
  "A steered image mention is displayed in the posted user message."
  (let* ((rendered (agent-shell-tests--render-steered-prompt
                    (concat "look " (propertize "@/tmp/example.png"
                                                'display 'preview))))
         (text (map-elt rendered :text)))
    (should (eq (get-text-property (string-match "@/tmp/example.png" text)
                                   'display text)
                'preview))))

(ert-deftest agent-shell-experimental--steered-prompt-emits-input-submitted-test ()
  "A steered prompt announces itself as input the user submitted.

Nothing else says it arrived: a live submission announces itself from
`agent-shell--send-command', and a replayed one is drawn from a
notification, whose stream emits events of its own.  A steer has
neither, so subscribers following what the buffer holds (chat mode
labels each prompt from there) would otherwise hear nothing until the
agent's next notification, which is as far off as the turn the prompt
was steered into is long."
  (let ((rendered (agent-shell-tests--render-steered-prompt "just the filenames")))
    (should (equal '(input-submitted)
                   (mapcar (lambda (event) (map-elt event :event))
                           (map-elt rendered :events))))
    (should (equal "just the filenames"
                   (map-nested-elt (car (map-elt rendered :events))
                                   '(:data :prompt))))))

(defmacro agent-shell-tests--with-rendered-shell (markdown &rest body)
  "Render MARKDOWN in a temporary shell buffer and run BODY with point at start.

Only the markdown items (links, images, source blocks and tables) are
left navigable: prompts, blocks and permission buttons need a live
shell, so item navigation finds none of them here."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (setq major-mode 'agent-shell-mode)
     (insert ,markdown)
     (agent-shell-markdown-replace-markup)
     (goto-char (point-min))
     (cl-letf (((symbol-function 'agent-shell--typing-at-prompt-p) #'ignore)
               ((symbol-function 'comint-next-prompt) #'ignore)
               ((symbol-function 'agent-shell-ui-forward-block) #'ignore)
               ((symbol-function 'agent-shell-ui-backward-block) #'ignore)
               ((symbol-function 'agent-shell-next-permission-button) #'ignore)
               ((symbol-function 'agent-shell-previous-permission-button) #'ignore))
       ,@body)))

(ert-deftest agent-shell-next-item-walks-into-and-out-of-a-table ()
  "Next item enters a table at its first cell, walks it, then moves on."
  (agent-shell-tests--with-rendered-shell
      "Intro [before](https://before.com/x)

| A | B |
|---|---|
| 1 | 2 |

Then [after](https://after.com/y)
"
    (agent-shell-next-item)
    (should (looking-at-p "before"))
    ;; The table is entered at its first cell, not at whatever part of it
    ;; comes first.
    (agent-shell-next-item)
    (should (eq (char-after) ?A))
    (agent-shell-next-item)
    (should (eq (char-after) ?B))
    (agent-shell-next-item)
    (should (eq (char-after) ?1))
    (agent-shell-next-item)
    (should (eq (char-after) ?2))
    ;; Past the last cell, navigation leaves the table.
    (agent-shell-next-item)
    (should (looking-at-p "after"))))

(ert-deftest agent-shell-next-item-reaches-a-link-sitting-mid-cell ()
  "Inside a table, a cell's link is an item of its own.

Otherwise a link that doesn't start its cell is unreachable: navigation
would step over it to the next cell, leaving nothing to press RET on."
  (agent-shell-tests--with-rendered-shell
      "| A | B |
|---|---|
| 1 | see [docs](https://docs.example.com) |

Then [after](https://after.example.com)
"
    (should (search-forward "see"))
    (goto-char (match-beginning 0))
    (agent-shell-next-item)
    (should (looking-at-p "docs"))
    ;; Past the table's last item, navigation leaves it.
    (agent-shell-next-item)
    (should (looking-at-p "after"))
    (agent-shell-previous-item)
    (should (eq (char-after) ?A))))

(ert-deftest agent-shell-next-item-leaves-a-table-with-a-prefix ()
  "A prefix carries navigation past the table point is in.

Only from inside one: outside, a table is entered deliberately, on its
first cell, so there's nothing for the prefix to leave."
  (agent-shell-tests--with-rendered-shell
      "Intro [before](https://before.example.com)

| A | B |
|---|---|
| 1 | 2 |

Then [after](https://after.example.com)
"
    ;; From the first cell, rather than walking B, 1 and 2.
    (should (search-forward "A"))
    (goto-char (match-beginning 0))
    (agent-shell-next-item t)
    (should (looking-at-p "after"))
    (agent-shell-previous-item)
    (should (eq (char-after) ?A))
    (agent-shell-previous-item t)
    (should (looking-at-p "before"))
    ;; Outside a table the prefix changes nothing.
    (agent-shell-next-item t)
    (should (eq (char-after) ?A))))

(ert-deftest agent-shell-next-item-enters-a-table-ahead-of-its-links ()
  "A link in a cell is reached by walking the table, not entered at directly."
  (agent-shell-tests--with-rendered-shell
      "| A | B |
|---|---|
| 1 | [two](https://two.com/x) |
"
    (agent-shell-next-item)
    (should (eq (char-after) ?A))
    (agent-shell-next-item)
    (should (eq (char-after) ?B))
    (agent-shell-next-item)
    (should (eq (char-after) ?1))
    (agent-shell-next-item)
    (should (looking-at-p "two"))))

(ert-deftest agent-shell-next-item-lands-inside-a-blockquote ()
  "Item navigation stops on a quote's first quoted character, past its bars."
  (agent-shell-tests--with-rendered-shell
      "Intro

> > Quoted **text**
> more

After [link](https://after.com/x)
"
    (agent-shell-next-item)
    (should (looking-at-p "Quoted"))
    (agent-shell-next-item)
    (should (looking-at-p "link"))
    (agent-shell-previous-item)
    (should (looking-at-p "Quoted"))
    ;; From further inside the quote, back up to its start.
    (search-forward "more")
    (agent-shell-previous-item)
    (should (looking-at-p "Quoted"))))

(ert-deftest agent-shell-table-cells-leave-tab-to-item-navigation ()
  "A rendered table's cells bind RET to copy, leaving TAB alone.

Cell navigation used to come from a keymap text property, which took
precedence over `agent-shell-mode-map' and so kept TAB from ever
reaching item navigation."
  (agent-shell-tests--with-rendered-shell
      "| A | [docs](https://example.com) |
|---|---|
| 1 | 2 |
"
    (use-local-map agent-shell-mode-map)
    (should (search-forward "A"))
    (goto-char (match-beginning 0))
    (should (eq #'agent-shell-markdown-copy-table-cell-at-point
                (key-binding (kbd "RET"))))
    (should (eq #'agent-shell-next-item (key-binding (kbd "TAB"))))
    ;; A link in a cell still keeps its own.
    (should (search-forward "docs"))
    (goto-char (match-beginning 0))
    (should (get-text-property (point) 'keymap))))

(ert-deftest agent-shell-backward-up-item-returns-to-a-table-s-first-cell ()
  (agent-shell-tests--with-rendered-shell
      "| A | B |
|---|---|
| 1 | 2 |
"
    (should (search-forward "A"))
    (let ((first-cell (match-beginning 0)))
      (should (search-forward "2"))
      (goto-char (match-beginning 0))
      (agent-shell-backward-up-item)
      (should (eq first-cell (point))))
    ;; Outside a table the key keeps its usual meaning, which at top
    ;; level is `backward-up-list' reporting there's nothing to go up to.
    (goto-char (point-max))
    (should-error (agent-shell-backward-up-item) :type 'user-error)))

(ert-deftest agent-shell-previous-item-enters-a-table-at-its-first-cell ()
  "Previous item enters the table above at its first cell, then leaves it."
  (agent-shell-tests--with-rendered-shell
      "Intro [before](https://before.com/x)

| A | B |
|---|---|
| 1 | 2 |

Then [after](https://after.com/y)
"
    (should (search-forward "after"))
    (goto-char (match-beginning 0))
    (agent-shell-previous-item)
    (should (eq (char-after) ?A))
    ;; Ahead of the first cell there's nowhere left in the table to go,
    ;; so navigation leaves it.
    (agent-shell-previous-item)
    (should (looking-at-p "before"))))

(ert-deftest agent-shell-previous-item-walks-cells-in-reverse ()
  "Previous item walks back through the cells of the table point is in."
  (agent-shell-tests--with-rendered-shell
      "| A | B |
|---|---|
| 1 | 2 |
"
    (should (search-forward "2"))
    (goto-char (match-beginning 0))
    (agent-shell-previous-item)
    (should (eq (char-after) ?1))
    (agent-shell-previous-item)
    (should (eq (char-after) ?B))
    (agent-shell-previous-item)
    (should (eq (char-after) ?A))))

(ert-deftest agent-shell-dependency-floors-match-package-requires-test ()
  "Runtime dependency floors match the versions `Package-Requires\' declares.

`agent-shell--start\' refuses to run against a dependency older than its
floor.  Nothing derives those floors from the header, so this pairs them:
bumping one and not the other leaves the check accepting a version the
package declares unsupported."
  (require 'lisp-mnt)
  (let ((declared (with-temp-buffer
                    (insert-file-contents (expand-file-name "../agent-shell.el"
                                                            agent-shell-tests--directory))
                    (read (string-join (lm-header-multiline "package-requires") " ")))))
    (should (equal (cadr (assq 'shell-maker declared))
                   agent-shell--shell-maker-minimum-version))
    (should (equal (cadr (assq 'acp declared))
                   agent-shell--acp-minimum-version))))

(ert-deftest agent-shell--get-files-context-quotes-paths-with-spaces-test ()
  "A path with whitespace is written as a quoted mention the parser reads whole."
  (let* ((dir (make-temp-file "agent-shell-files" t))
         (spaced (expand-file-name "my file.txt" dir))
         (plain (expand-file-name "file.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file spaced (insert "a"))
          (with-temp-file plain (insert "b"))
          (let ((text (agent-shell--get-files-context :files (list spaced))))
            (should (string-prefix-p (format "@\"%s\"" spaced) text))
            (should (equal (map-elt (seq-first (agent-shell--parse-file-mentions text)) :path)
                           spaced)))
          ;; Relative to the agent's directory, the same rule applies.
          (should (string-prefix-p "@\"my file.txt\""
                                   (agent-shell--get-files-context :files (list spaced)
                                                                   :agent-cwd dir)))
          ;; No whitespace, no quotes.
          (should (string-prefix-p (concat "@" plain)
                                   (agent-shell--get-files-context :files (list plain)))))
      (delete-directory dir t))))

(ert-deftest agent-shell--get-files-context-quotes-image-mentions-test ()
  "The mention behind an image preview is quoted like any other path.
`agent-shell--load-image' is stubbed because it needs a graphical
display, which tests don't have."
  (let* ((dir (make-temp-file "agent-shell-files" t))
         (image (expand-file-name "my image.png" dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--load-image)
                   (lambda (&rest _) '(image :type png))))
          (with-temp-file image (insert "pixels"))
          (let ((text (agent-shell--get-files-context :files (list image))))
            (should (string-prefix-p (format "@\"%s\"" image) text))
            (should (equal (map-elt (seq-first (agent-shell--parse-file-mentions text)) :path)
                           image))
            ;; The preview still covers the whole mention.
            (should (equal (get-text-property 0 'display text) '(image :type png)))))
      (delete-directory dir t))))

(ert-deftest agent-shell--preserving-display-override-survives-command-end-test ()
  "A deferred display still honours a window prefix like `other-window-prefix'.

`display-buffer-override-next-command' drops its override from
`display-buffer-overriding-action' once the command that set it ends, so a
display deferred to a later ACP event would otherwise ignore the prefix.
The wrapper captures the override while the command is still running."
  (let* ((display-buffer-overriding-action (cons nil nil))
         (post-command-hook nil)
         ;; `display-buffer-override-next-command' sets this globally and
         ;; restores it on cleanup.  Bind it so a failure can't leak into
         ;; the tests that follow.
         (switch-to-buffer-obey-display-actions switch-to-buffer-obey-display-actions)
         (exit-override (display-buffer-override-next-command
                         (lambda (buffer alist)
                           (cons (display-buffer-use-some-window buffer alist) 'reuse))))
         (display (agent-shell--preserving-display-override
                   (lambda (_event) (car display-buffer-overriding-action)))))
    ;; Stands in for `post-command-hook' running once the command ends.
    (funcall exit-override)
    (should-not (car display-buffer-overriding-action))
    (should (funcall display nil))))

(ert-deftest agent-shell--deferred-display-honours-other-window-prefix-test ()
  "A deferred shell display still honours `other-window-prefix'.

With `agent-shell-session-strategy' set to `prompt', the display is deferred
to a `session-selected' subscriber that runs from the ACP process filter,
long after the command loop retired the prefix's override.  Without the
capture, the shell falls back to `agent-shell-display-action', which shows
it in the current window."
  (let ((shell-buffer (generate-new-buffer "*agent-shell-prefix-test*"))
        (display-buffer-overriding-action (cons nil nil))
        (post-command-hook nil)
        ;; `display-buffer-override-next-command' sets this globally and
        ;; restores it on cleanup.  Bind it so a failure can't leak into
        ;; the tests that follow.
        (switch-to-buffer-obey-display-actions switch-to-buffer-obey-display-actions))
    (unwind-protect
        (let ((state (list (cons :buffer shell-buffer)
                           (cons :event-subscriptions nil))))
          (with-current-buffer shell-buffer
            (setq-local agent-shell-session-strategy 'prompt)
            (setq-local agent-shell--state state))
          (cl-letf (((symbol-function 'agent-shell--state) (lambda () state)))
            (save-window-excursion
              (delete-other-windows)
              (split-window)
              (let ((origin (selected-window)))
                ;; C-x 4 4
                (let ((this-command 'other-window-prefix))
                  (other-window-prefix))
                ;; M-x agent-shell, which defers the display to `session-selected'.
                (agent-shell--display-and-insert-context shell-buffer nil)
                ;; The command loop retires the prefix now that the command ended.
                (let ((this-command 'agent-shell))
                  (run-hooks 'post-command-hook))
                (should-not (car display-buffer-overriding-action))
                ;; The agent replies and a session gets picked.
                (agent-shell--emit-event :event 'session-selected)
                (should (eq (window-buffer (selected-window)) shell-buffer))
                (should-not (eq (selected-window) origin))))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--busy-indicator-frame-static-string-test ()
  "A string `agent-shell-busy-indicator-frames' shows as is on every beat."
  (with-temp-buffer
    (setq-local agent-shell--state
                (list (cons :heartbeat (list (cons :status 'busy)
                                             (cons :value 0)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-busy-indicator t)
            (agent-shell-busy-indicator-frames "busy"))
        (should (equal (agent-shell--busy-indicator-frame) " busy"))
        (map-put! (map-elt agent-shell--state :heartbeat) :value 7)
        (should (equal (agent-shell--busy-indicator-frame) " busy"))))))

(ert-deftest agent-shell--busy-indicator-frame-accepts-function-test ()
  "A function's result is read as `agent-shell-busy-indicator-frames' is."
  (with-temp-buffer
    (setq-local agent-shell--state
                (list (cons :heartbeat (list (cons :status 'busy)
                                             (cons :value 1)))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () agent-shell--state)))
      (let ((agent-shell-show-busy-indicator t)
            (agent-shell-busy-indicator-frames (lambda () "(connecting)")))
        (should (equal (agent-shell--busy-indicator-frame) " (connecting)"))
        (setq agent-shell-busy-indicator-frames (lambda () ["a" "b"]))
        (should (equal (agent-shell--busy-indicator-frame) " b"))
        (setq agent-shell-busy-indicator-frames (lambda () 'wide))
        (should (equal (agent-shell--busy-indicator-frame) " ░░  "))
        (setq agent-shell-busy-indicator-frames #'ignore)
        (should-not (agent-shell--busy-indicator-frame))))))

(ert-deftest agent-shell--make-heartbeat-handler-skips-unchanged-frames-test ()
  "A busy tick redraws only when its frames change.
Starting and ending ticks always redraw, and so does the first visible
tick after an off-screen one."
  (let ((shell-buffer (generate-new-buffer "*agent-shell-heartbeat-test*"))
        (frame nil)
        (visible t)
        (redraws 0))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--busy-indicator-frame)
                   (lambda () frame))
                  ((symbol-function 'agent-shell-viewport--buffer)
                   (lambda (&rest _) nil))
                  ((symbol-function 'get-buffer-window)
                   (lambda (&rest _) visible))
                  ((symbol-function 'agent-shell--update-header-and-mode-line)
                   (lambda (&rest _) (setq redraws (1+ redraws)))))
          (let ((handler (agent-shell--make-heartbeat-handler shell-buffer))
                (agent-shell-chat-mode nil))
            (funcall handler nil 'started)
            (should (= redraws 1))
            (setq frame " busy")
            (funcall handler nil 'busy)
            (should (= redraws 2))
            (funcall handler nil 'busy)
            (funcall handler nil 'busy)
            (should (= redraws 2))
            (setq visible nil)
            (funcall handler nil 'busy)
            (should (= redraws 2))
            (setq visible t)
            (funcall handler nil 'busy)
            (should (= redraws 3))
            (setq frame nil)
            (funcall handler nil 'ended)
            (should (= redraws 4))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--make-heartbeat-handler-syncs-status-test ()
  "Every tick syncs the shell's status, except one landing mid-redisplay."
  (let ((shell-buffer (generate-new-buffer "*agent-shell-heartbeat-test*"))
        (syncs 0))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--sync-status)
                   (lambda () (setq syncs (1+ syncs))))
                  ((symbol-function 'agent-shell--busy-indicator-frame) #'ignore)
                  ((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                  ((symbol-function 'get-buffer-window) #'ignore)
                  ((symbol-function 'agent-shell--update-header-and-mode-line) #'ignore))
          (let ((handler (agent-shell--make-heartbeat-handler shell-buffer))
                (agent-shell-chat-mode nil))
            (funcall handler nil 'started)
            (funcall handler nil 'busy)
            (should (= syncs 2))
            (let ((inhibit-redisplay t))
              (funcall handler nil 'busy))
            (should (= syncs 2))
            (funcall handler nil 'ended)
            (should (= syncs 3))))
      (kill-buffer shell-buffer))))

(defun agent-shell-tests--beat (status value)
  "Set the shell's heartbeat to STATUS at VALUE, as a heartbeat tick does."
  (setf (map-elt agent-shell--state :heartbeat)
        (list (cons :status status) (cons :value value))))

(defmacro agent-shell-tests--with-busy-prompt (&rest body)
  "Run BODY in a non-chat shell buffer ending in a live `Claude> ' prompt."
  (declare (indent 0))
  `(with-temp-buffer
     (setq-local agent-shell--state nil)
     (agent-shell-tests--beat 'busy 1)
     (insert "Claude> hello\n\nreply\n\n")
     (let ((prompt-start (point-max)))
       (insert "Claude> ")
       (setq-local comint-last-prompt (cons (copy-marker prompt-start)
                                            (copy-marker (point-max)))))
     (let ((agent-shell-chat-mode nil)
           (agent-shell-show-busy-indicator t)
           (agent-shell-prompt-busy-frames '("|" "/" "-" "\\")))
       ,@body)))

(defun agent-shell-tests--busy-prompt ()
  "Return the live prompt as drawn, busy frame included, unpropertized.

For example, returns \"Claude|> \" while busy and \"Claude> \" when idle."
  (let ((prompt (buffer-substring-no-properties (car comint-last-prompt)
                                                (cdr comint-last-prompt))))
    (if-let* ((overlay agent-shell--busy-prompt-overlay)
              (offset (- (overlay-start overlay) (car comint-last-prompt))))
        (concat (substring prompt 0 offset)
                (substring-no-properties (overlay-get overlay 'before-string))
                (substring prompt offset))
      prompt)))

(ert-deftest agent-shell--animate-busy-prompt-draws-frame-test ()
  "A busy heartbeat draws its frame ahead of the live prompt's chevron.
Removed once the heartbeat ends."
  (agent-shell-tests--with-busy-prompt
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude/> "))
    (agent-shell-tests--beat 'busy 2)
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude-> "))
    (agent-shell-tests--beat 'ended nil)
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude> "))
    (should-not agent-shell--busy-prompt-overlay)))

(ert-deftest agent-shell--animate-busy-prompt-accepts-frame-shapes-test ()
  "Busy prompt frames can be a list, vector, string or function."
  (agent-shell-tests--with-busy-prompt
    (dolist (case '((("a" "b") . "Claudeb> ")
                    (["a" "b"] . "Claudeb> ")
                    ("(busy)" . "Claude(busy)> ")))
      (setq agent-shell-prompt-busy-frames (car case))
      (agent-shell--animate-busy-prompt)
      (should (equal (agent-shell-tests--busy-prompt) (cdr case))))
    (setq agent-shell-prompt-busy-frames (lambda () "(connecting)"))
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude(connecting)> "))
    (setq agent-shell-prompt-busy-frames (lambda () '("a" "b")))
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claudeb> "))
    (setq agent-shell-prompt-busy-frames #'ignore)
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude> "))))

(ert-deftest agent-shell--animate-busy-prompt-skips-unchanged-frame-test ()
  "A tick drawing the frame already shown leaves the overlay untouched.
A static frame, ticked alongside an animated header, would otherwise
rewrite the prompt on every beat."
  (agent-shell-tests--with-busy-prompt
    (setq agent-shell-prompt-busy-frames "(busy)")
    (agent-shell--animate-busy-prompt)
    (let ((drawn (overlay-get agent-shell--busy-prompt-overlay 'before-string)))
      (agent-shell-tests--beat 'busy 2)
      (agent-shell--animate-busy-prompt)
      (should (eq (overlay-get agent-shell--busy-prompt-overlay 'before-string)
                  drawn)))))

(ert-deftest agent-shell--animate-busy-prompt-skips-chat-mode-test ()
  "Chat mode animates its own marker, so no busy frame is drawn here."
  (agent-shell-tests--with-busy-prompt
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude/> "))
    (setq agent-shell-chat-mode t)
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude> "))))

(ert-deftest agent-shell--busy-prompt-cleared-on-chat-enable-test ()
  "Turning chat mode on mid-turn removes the busy frame already drawn.
Chat mode's heartbeat ticks animate its own marker instead, so nothing
else would remove it."
  (agent-shell-tests--with-busy-prompt
    (agent-shell--animate-busy-prompt)
    (should (equal (agent-shell-tests--busy-prompt) "Claude/> "))
    (cl-letf (((symbol-function 'agent-shell-subscribe-to) #'ignore)
              ((symbol-function 'agent-shell-unsubscribe) #'ignore)
              ((symbol-function 'agent-shell-chat--relabel) #'ignore))
      (agent-shell-chat--enable)
      (should (equal (agent-shell-tests--busy-prompt) "Claude> "))
      (agent-shell-chat--disable))))

(ert-deftest agent-shell--animate-busy-prompt-keeps-output-above-test ()
  "Output inserted above the live prompt stays ahead of the busy frame."
  (agent-shell-tests--with-busy-prompt
    (agent-shell--animate-busy-prompt)
    (agent-shell--with-buffer-narrowed-to (car comint-last-prompt)
      (goto-char (point-max))
      (insert "more reply\n"))
    (should (equal (buffer-substring (car comint-last-prompt) (point-max))
                   "Claude> "))
    (should (equal (agent-shell-tests--busy-prompt) "Claude/> "))))

;; TODO: Remove after 2026-11-29, along with the check it tests.
;; Declared special so the test can bind the retired variable.
(defvar agent-shell-chat-busy-frames)

(ert-deftest agent-shell--start-rejects-retired-chat-busy-frames-test ()
  "Starting a shell asks to migrate a customized `agent-shell-chat-busy-frames'.
Its retired default is left alone, as is an unbound variable."
  (cl-letf (((symbol-function 'agent-shell--make-shell-maker-config)
             (lambda (&rest _) (throw 'started t))))
    (let ((agent-shell-chat-busy-frames "busy"))
      (should-error (agent-shell--start :config nil) :type 'user-error))
    (let ((agent-shell-chat-busy-frames ["|" "/" "-" "\\"]))
      (should (catch 'started (agent-shell--start :config nil))))
    (should (catch 'started (agent-shell--start :config nil)))))

(defun agent-shell-tests--make-started-shell (name directory)
  "Return a buffer NAME standing in for a shell started in DIRECTORY.

Its state records it as its own `:buffer', as `agent-shell--start'
leaves it."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (setq default-directory directory)
      (setq-local agent-shell--state
                  (agent-shell--make-state :buffer buffer)))
    buffer))

(ert-deftest agent-shell-cwd-in-started-shell-test ()
  "Test that a started shell reports its own directory as `agent-shell-cwd'.

Only a shell `agent-shell--start' has finished setting up skips
`agent-shell-cwd-function'."
  (let* ((cwd-calls 0)
         (agent-shell-cwd-function (lambda ()
                                     (setq cwd-calls (1+ cwd-calls))
                                     "/path/to/elsewhere/"))
         (shell (agent-shell-tests--make-started-shell
                 "started-shell" "/path/to/project/")))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (should (equal (agent-shell-cwd) "/path/to/project/")))
          (should (equal cwd-calls 0))
          ;; A buffer that isn't a shell, like the file buffer
          ;; `agent-shell' was invoked from, asks `agent-shell-cwd-function'.
          (with-temp-buffer
            (should (equal (agent-shell-cwd) "/path/to/elsewhere/")))
          (should (equal cwd-calls 1)))
      (kill-buffer shell))))

(ert-deftest agent-shell-project-buffers-uses-given-cwd-test ()
  "Test that `agent-shell-project-buffers' matches buffers against CWD."
  (let ((in-project (generate-new-buffer "in-project-shell"))
        (other-project (generate-new-buffer "other-project-shell")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list in-project other-project)))
                  ((symbol-function 'agent-shell-cwd)
                   (lambda ()
                     (if (eq (current-buffer) in-project)
                         "/path/to/project/"
                       "/path/to/elsewhere/"))))
          ;; Given a CWD argument, buffers are matched against it rather than
          ;; against the current buffer's own CWD.
          (should (equal (agent-shell-project-buffers "/path/to/project/")
                         (list in-project)))
          (should (equal (agent-shell-project-buffers "/path/to/nowhere/")
                         nil))
          ;; Without a CWD argument, it is computed in the current buffer.
          (with-current-buffer in-project
            (should (equal (agent-shell-project-buffers)
                           (list in-project)))))
      (kill-buffer in-project)
      (kill-buffer other-project))))

(defun agent-shell-tests--make-launched-shell (name directory config launch-cookie)
  "Return a buffer NAME standing in for a shell launched with LAUNCH-COOKIE.

The shell started in DIRECTORY with agent CONFIG."
  (let ((buffer (agent-shell-tests--make-started-shell name directory)))
    (with-current-buffer buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state
                  (agent-shell--make-state :buffer buffer
                                           :agent-config config
                                           :launch-cookie launch-cookie)))
    buffer))

(defvar-local agent-shell-tests--feature nil
  "Feature a test buffer belongs to, read by test launch-cookie makers.")

(defun agent-shell-tests--feature-launch-cookie ()
  "Return the current buffer's `agent-shell-tests--feature'."
  agent-shell-tests--feature)

(ert-deftest agent-shell-project-buffers-matches-launch-cookie-test ()
  "Shells sharing a directory are told apart by their launch cookie.
Shells whose config has no launch-cookie maker match on directory alone."
  (let* ((config (list (cons :launch-cookie-maker
                             #'agent-shell-tests--feature-launch-cookie)))
         (feature-x (agent-shell-tests--make-launched-shell "x-shell" "/" config "x"))
         (feature-y (agent-shell-tests--make-launched-shell "y-shell" "/" config "y"))
         (plain (agent-shell-tests--make-launched-shell "plain-shell" "/" nil nil)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list feature-x feature-y plain))))
          (with-temp-buffer
            (setq agent-shell-tests--feature "x")
            (should (equal (agent-shell-project-buffers "/")
                           (list feature-x plain))))
          (with-temp-buffer
            (setq agent-shell-tests--feature "z")
            (should (equal (agent-shell-project-buffers "/")
                           (list plain)))))
      (mapc #'kill-buffer (list feature-x feature-y plain)))))

(ert-deftest agent-shell-launch-cookie-test ()
  "Return a shell's launch cookie, the current shell's by default.
Outside shells, return nil."
  (let ((shell (agent-shell-tests--make-launched-shell "x-shell" "/" nil "x")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (should-not (agent-shell-launch-cookie))
            (should (equal (agent-shell-launch-cookie shell) "x")))
          (with-current-buffer shell
            (should (equal (agent-shell-launch-cookie) "x"))))
      (kill-buffer shell))))

(ert-deftest agent-shell--start-captures-launch-cookie-test ()
  "The launch cookie is captured in the launching buffer.
The client maker can read it from the shell buffer.  Shells launched
from a shell of the same agent inherit its launch cookie.  An explicit
launch cookie, even nil, skips the maker."
  (let* ((fake-process (start-process "fake-agent" nil "cat"))
         (client-maker-cookies nil)
         (config (list (cons :identifier 'test-agent)
                       (cons :buffer-name "test-agent")
                       (cons :launch-cookie-maker
                             #'agent-shell-tests--feature-launch-cookie)
                       (cons :client-maker
                             (lambda (buffer)
                               (push (agent-shell-launch-cookie buffer)
                                     client-maker-cookies)
                               (list (cons :command "cat"))))))
         (other-config (cons (cons :identifier 'other-agent)
                             (cdr config)))
         (shell-buffers nil))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _args)
                     (let ((buffer (generate-new-buffer "*test-agent-shell*")))
                       (push buffer shell-buffers)
                       (with-current-buffer buffer
                         (setq major-mode 'agent-shell-mode))
                       buffer)))
                  ((symbol-function 'shell-maker--process) (lambda () fake-process))
                  ((symbol-function 'agent-shell--finish-output) #'ignore)
                  ((symbol-function 'agent-shell--handle) #'ignore)
                  (agent-shell-file-completion-enabled nil))
          (with-temp-buffer
            (setq agent-shell-tests--feature "x")
            (let ((shell-buffer (agent-shell--start :config config
                                                    :no-focus t
                                                    :new-session t)))
              (should (equal (agent-shell-launch-cookie shell-buffer) "x"))
              (should client-maker-cookies)
              (should (seq-every-p (lambda (cookie) (equal cookie "x"))
                                   client-maker-cookies))
              (with-current-buffer shell-buffer
                (should (equal (agent-shell-launch-cookie
                                (agent-shell--start :config config
                                                    :no-focus t
                                                    :new-session t))
                               "x"))
                ;; Another agent's maker runs in the shell buffer instead.
                (should-not (agent-shell-launch-cookie
                             (agent-shell--start :config other-config
                                                 :no-focus t
                                                 :new-session t)))))
            (should-not (agent-shell-launch-cookie
                         (agent-shell--start :config config
                                             :launch-cookie nil
                                             :no-focus t
                                             :new-session t)))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (mapc #'kill-buffer (seq-filter #'buffer-live-p shell-buffers)))))

(ert-deftest agent-shell-restart-and-fork-keep-launch-cookie-test ()
  "Restarted and forked shells keep the original shell's launch cookie."
  (let* ((config (list (cons :launch-cookie-maker
                             (lambda () (error "Maker should not be called")))))
         (started-with nil))
    (cl-letf (((symbol-function 'agent-shell--start)
               (lambda (&rest args)
                 (push (plist-get args :launch-cookie) started-with)
                 (generate-new-buffer " *test-new-shell*")))
              ((symbol-function 'shell-maker-set-buffer-name) #'ignore)
              ((symbol-function 'agent-shell--display-buffer) #'ignore)
              ((symbol-function 'agent-shell-viewport--show-buffer) #'ignore))
      (let ((shell (agent-shell-tests--make-launched-shell "x-shell" "/" config "x")))
        (with-current-buffer shell
          (setq-local agent-shell-session-strategy 'new)
          (agent-shell-restart)))
      (let ((shell (agent-shell-tests--make-launched-shell "y-shell" "/" config "y")))
        (unwind-protect
            (with-current-buffer shell
              (map-put! agent-shell--state :supports-session-fork t)
              (map-put! (map-elt agent-shell--state :session) :id "session")
              (agent-shell-fork))
          (kill-buffer shell))))
    (should (equal started-with '("y" "x")))
    (dolist (buffer (buffer-list))
      (when (string-prefix-p " *test-new-shell*" (buffer-name buffer))
        (kill-buffer buffer)))))

(ert-deftest agent-shell-rename-session-sends-set-title-test ()
  "Test that renaming sends `session/set_title' and keeps the agent's title.

Agents may normalize the requested title, so the stored one wins."
  (let ((shell (agent-shell-tests--make-started-shell "rename-shell" "/"))
        (sent-request nil)
        (titles nil))
    (unwind-protect
        (with-current-buffer shell
          (map-put! agent-shell--state :supports-session-set-title t)
          (map-put! (map-elt agent-shell--state :session) :id "session")
          (map-put! agent-shell--state :event-subscriptions
                    (list (list (cons :id "test")
                                (cons :event 'session-title-changed)
                                (cons :on-event (lambda (event)
                                                  (push (map-nested-elt event '(:data :title))
                                                        titles))))))
          (cl-letf (((symbol-function 'agent-shell--current-shell)
                     (lambda () shell))
                    ((symbol-function 'agent-shell--state)
                     (lambda () agent-shell--state))
                    ((symbol-function 'read-string)
                     (lambda (&rest _) "  Investigate OAuth  "))
                    ((symbol-function 'acp-send-request)
                     (lambda (&rest args)
                       (setq sent-request (plist-get args :request))
                       (funcall (plist-get args :on-success)
                                '((title . "Investigate OAuth"))))))
            (agent-shell-rename-session))
          (should (equal (map-elt sent-request :method) "session/set_title"))
          (should (equal (map-elt sent-request :params)
                         '((sessionId . "session")
                           (title . "  Investigate OAuth  "))))
          (should (equal (map-nested-elt agent-shell--state '(:session :title))
                         "Investigate OAuth"))
          (should (equal titles '("Investigate OAuth"))))
      (kill-buffer shell))))

(ert-deftest agent-shell-rename-session-requires-capability-test ()
  "Test that renaming refuses agents without the `title' capability.

ACP forbids sending `session/set_title' unless the agent advertises it."
  (let ((shell (agent-shell-tests--make-started-shell "rename-shell" "/"))
        (sent nil))
    (unwind-protect
        (with-current-buffer shell
          (map-put! (map-elt agent-shell--state :session) :id "session")
          (cl-letf (((symbol-function 'agent-shell--current-shell)
                     (lambda () shell))
                    ((symbol-function 'read-string)
                     (lambda (&rest _) "Title"))
                    ((symbol-function 'acp-send-request)
                     (lambda (&rest _) (setq sent t))))
            (should-error (agent-shell-rename-session) :type 'user-error))
          (should-not sent))
      (kill-buffer shell))))

(ert-deftest agent-shell--shell-buffer-returns-project-shell-test ()
  "Test that finding an open project shell resolves the CWD only once.

`agent-shell-cwd-function' may be expensive or interactive (prompting
for a directory, say), so it runs for the current buffer alone, not
again for every open shell `agent-shell-project-buffers' looks at."
  (let* ((cwd-calls 0)
         (agent-shell-cwd-function (lambda ()
                                     (setq cwd-calls (1+ cwd-calls))
                                     "/path/to/project/"))
         (shells (list (agent-shell-tests--make-started-shell
                        "other-shell" "/path/to/elsewhere/")
                       (agent-shell-tests--make-started-shell
                        "project-shell" "/path/to/project/")
                       (agent-shell-tests--make-started-shell
                        "another-shell" "/path/to/another/")))
         (started nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () shells))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest _)
                     (setq started t)
                     (generate-new-buffer "fake-shell"))))
          (with-temp-buffer
            (should (eq (agent-shell--shell-buffer) (nth 1 shells)))
            (should (equal cwd-calls 1))
            (should-not started)))
      (mapc #'kill-buffer shells))))

(ert-deftest agent-shell--shell-buffer-computes-cwd-once-test ()
  "Test that creating a shell resolves `agent-shell-cwd-function' only once.

With no open shell in the project, `agent-shell--shell-buffer' hands the
CWD it looked up shells by to `agent-shell--start' rather than have it
recomputed there."
  (let* ((cwd-calls 0)
         (agent-shell-session-strategy 'prompt)
         (agent-shell-cwd-function (lambda ()
                                     (setq cwd-calls (1+ cwd-calls))
                                     "/path/to/project/"))
         (shells (list (agent-shell-tests--make-started-shell
                        "other-shell" "/path/to/elsewhere/")
                       (agent-shell-tests--make-started-shell
                        "another-shell" "/path/to/another/")))
         (start-args nil)
         (fake-shell nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () shells))
                  ((symbol-function 'agent-shell--auto-preferred-config)
                   (lambda () (agent-shell-make-agent-config :buffer-name "Fake")))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (setq start-args args)
                     (setq fake-shell (generate-new-buffer "fake-shell")))))
          (with-temp-buffer
            (should (eq (agent-shell--shell-buffer) fake-shell))
            (should (equal cwd-calls 1))
            (should (equal (plist-get start-args :cwd) "/path/to/project/"))))
      (mapc #'kill-buffer shells)
      (when (buffer-live-p fake-shell)
        (kill-buffer fake-shell)))))

(ert-deftest agent-shell--start-cwd-test ()
  "Test that `agent-shell--start' starts the shell in CWD when given.

Only when CWD is nil does it fall back to computing `agent-shell-cwd'.
A directory that does not exist is an error, rather than leaving
`shell-maker-start-v2' to start the shell somewhere else."
  (let* ((passed-dir (file-name-as-directory (make-temp-file "passed-" t)))
         (computed-dir (file-name-as-directory (make-temp-file "computed-" t)))
         (cwd-calls 0)
         (agent-shell-cwd-function (lambda ()
                                     (setq cwd-calls (1+ cwd-calls))
                                     computed-dir))
         (config (agent-shell-make-agent-config
                  :buffer-name "Fake"
                  :shell-prompt "Fake> "
                  :shell-prompt-regexp "Fake> ")))
    (unwind-protect
        ;; Capture the `default-directory' the shell would start in,
        ;; bailing out before any of the shell machinery runs.
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _)
                     (throw 'agent-shell-tests--started default-directory))))
          (should (equal (catch 'agent-shell-tests--started
                           (agent-shell--start :config config :cwd passed-dir))
                         passed-dir))
          (should (equal cwd-calls 0))
          (should (equal (catch 'agent-shell-tests--started
                           (agent-shell--start :config config))
                         computed-dir))
          (should (equal cwd-calls 1))
          (delete-directory passed-dir)
          (should-error (catch 'agent-shell-tests--started
                          (agent-shell--start :config config :cwd passed-dir))))
      (dolist (dir (list passed-dir computed-dir))
        (when (file-directory-p dir)
          (delete-directory dir))))))

(ert-deftest agent-shell--start-from-shell-in-switched-project-test ()
  "Test that a shell started from a shell starts in a switched-to project.

From within a shell, a new shell starts in that shell's directory,
unless `project-switch-project' is running the command for another
project, in which case it starts in that project's root."
  (let* ((shell-dir (file-name-as-directory (make-temp-file "shell-" t)))
         (project-dir (file-name-as-directory (make-temp-file "project-" t)))
         (shell (agent-shell-tests--make-started-shell "started-shell" shell-dir))
         (config (agent-shell-make-agent-config
                  :buffer-name "Fake"
                  :shell-prompt "Fake> "
                  :shell-prompt-regexp "Fake> ")))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _)
                     (throw 'agent-shell-tests--started default-directory))))
          (make-directory (expand-file-name ".git" project-dir))
          (with-current-buffer shell
            (should (equal (catch 'agent-shell-tests--started
                             (agent-shell--start :config config))
                           shell-dir))
            (let ((project-current-directory-override project-dir))
              (should (equal (catch 'agent-shell-tests--started
                               (agent-shell--start :config config))
                             project-dir)))))
      (kill-buffer shell)
      (delete-directory shell-dir t)
      (delete-directory project-dir t))))

(ert-deftest agent-shell--shell-buffer-from-shell-in-switched-project-test ()
  "Test that a shell looked up from a shell is in a switched-to project.

From within a shell, `agent-shell--shell-buffer' returns that shell,
unless `project-switch-project' is running the command for another
project, in which case it returns that project's shell, or nil when
it has none."
  (let* ((shell-dir (file-name-as-directory (make-temp-file "shell-" t)))
         (project-dir (file-name-as-directory (make-temp-file "project-" t)))
         (empty-dir (file-name-as-directory (make-temp-file "empty-" t)))
         (shell (agent-shell-tests--make-started-shell "started-shell" shell-dir))
         (project-shell (agent-shell-tests--make-started-shell
                         "project-shell" project-dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell project-shell))))
          (make-directory (expand-file-name ".git" project-dir))
          (make-directory (expand-file-name ".git" empty-dir))
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode)
            (should (eq (agent-shell--shell-buffer :no-create t) shell))
            (let ((project-current-directory-override project-dir))
              (should (eq (agent-shell--shell-buffer :no-create t)
                          project-shell)))
            (let ((project-current-directory-override empty-dir))
              (should-not (agent-shell--shell-buffer :no-create t
                                                     :no-error t)))))
      (kill-buffer shell)
      (kill-buffer project-shell)
      (delete-directory shell-dir t)
      (delete-directory project-dir t)
      (delete-directory empty-dir t))))

(ert-deftest agent-shell--dwim-from-shell-in-switched-project-test ()
  "Test that `agent-shell' in a shell toggles it only outside a project switch.

While `project-switch-project' is running the command for a project,
`agent-shell--dwim' displays that project's shell instead of toggling
the shell it was run from."
  (let* ((shell-dir (file-name-as-directory (make-temp-file "shell-" t)))
         (project-dir (file-name-as-directory (make-temp-file "project-" t)))
         (shell (agent-shell-tests--make-started-shell "started-shell" shell-dir))
         (project-shell (agent-shell-tests--make-started-shell
                         "project-shell" project-dir))
         (agent-shell-prefer-viewport-interaction nil)
         (agent-shell-context-sources nil)
         (toggled nil)
         (displayed nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell project-shell)))
                  ((symbol-function 'agent-shell-toggle)
                   (lambda () (setq toggled t)))
                  ((symbol-function 'agent-shell--display-and-insert-context)
                   (lambda (buffer _text) (setq displayed buffer))))
          (make-directory (expand-file-name ".git" project-dir))
          (with-current-buffer shell
            (setq major-mode 'agent-shell-mode)
            (agent-shell--dwim)
            (should toggled)
            (should-not displayed)
            (setq toggled nil)
            (let ((project-current-directory-override project-dir))
              (agent-shell--dwim))
            (should-not toggled)
            (should (eq displayed project-shell))))
      (kill-buffer shell)
      (kill-buffer project-shell)
      (delete-directory shell-dir t)
      (delete-directory project-dir t))))

(ert-deftest agent-shell--context-function-sources-test ()
  "Test function sources in `agent-shell-context-sources'.

Functions taking no arguments are called without any, and functions
accepting one receive an alist with the shell buffer."
  (let ((shell-buffer (get-buffer-create "*agent-shell-context-test-shell*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-cwd)
                   (lambda () default-directory)))
          (with-temp-buffer
            (let ((agent-shell-context-sources
                   (list (lambda () "no args"))))
              (should (equal (agent-shell--context :shell-buffer shell-buffer)
                             "no args")))
            (let ((agent-shell-context-sources
                   (list (lambda (data)
                           (buffer-name (map-elt data :shell-buffer))))))
              (should (equal (agent-shell--context :shell-buffer shell-buffer)
                             "*agent-shell-context-test-shell*")))
            (let ((agent-shell-context-sources
                   (list (lambda (&optional data)
                           (list :got data)))))
              (should (equal (agent-shell--context)
                             '(:got ((:shell-buffer . nil))))))))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell--send-command-renders-deferred-markup-in-viewport-test ()
  "Test the end of a turn renders the viewport's held-back markup too.

Streaming renders into the viewport alongside the shell, holding back a
list item on the last line until its newline arrives.  A response
ending in one never gets that newline, so the viewport's copy stays raw
unless the turn's end renders it there as well."
  (let* ((captured-on-success nil)
         (shell-buffer (current-buffer))
         (viewport-buffer (generate-new-buffer "*agent-shell-test-viewport*"))
         (agent-shell--state (list (cons :buffer shell-buffer)
                                   (cons :event-subscriptions nil)
                                   (cons :client 'test-client)
                                   (cons :session (list (cons :id "test-session") (cons :title nil)))
                                   (cons :last-entry-type nil)
                                   (cons :tool-calls nil)
                                   (cons :usage (list (cons :total-tokens 0)))
                                   (cons :usage-fragment-request-count nil)
                                   (cons :idle-timer nil)))
         (agent-shell-show-busy-indicator nil)
         (agent-shell-show-usage-at-turn-end nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--state)
                   (lambda () agent-shell--state))
                  ((symbol-function 'agent-shell--send-request)
                   (lambda (&rest args)
                     (setq captured-on-success (plist-get args :on-success))))
                  ((symbol-function 'agent-shell-viewport--buffer)
                   (lambda (&rest _) viewport-buffer))
                  ((symbol-function 'agent-shell-viewport--initialize)
                   (lambda (&rest _)))
                  ((symbol-function 'agent-shell-viewport--update-header)
                   (lambda (&rest _)))
                  ((symbol-function 'agent-shell--finish-output)
                   (lambda (&rest _)))
                  ((symbol-function 'agent-shell--prompt-queue-process-next)
                   (lambda (&rest _))))
          (with-current-buffer viewport-buffer
            (agent-shell-viewport-view-mode))
          (agent-shell--send-command
           :prompt "Hello"
           :shell-buffer shell-buffer)
          (with-current-buffer viewport-buffer
            (let ((inhibit-read-only t))
              (insert (propertize "Done.\n\n- Last item"
                                  'agent-shell-ui-section 'body))))
          (should captured-on-success)
          (funcall captured-on-success '((stopReason . "end_turn")))
          (with-current-buffer viewport-buffer
            (goto-char (point-max))
            (beginning-of-line)
            (should (get-text-property (point) 'agent-shell-markdown-list-rendered))
            (should-not (looking-at-p "- "))))
      (kill-buffer viewport-buffer))))
(defun agent-shell-tests--make-flymake-diagnostic (buffer beg end text type)
  "Make a flymake diagnostic in BUFFER from BEG to END, with TEXT and TYPE.

Emacs 31 made TYPE a mandatory fourth argument and moved TEXT into INFO."
  (if (equal (func-arity #'flymake-make-diagnostic) '(4 . 5))
      (flymake-make-diagnostic buffer beg end text type)
    (flymake-make-diagnostic buffer beg end type text)))

(ert-deftest agent-shell--get-flymake-error-context-at-point-test ()
  "Report the flymake diagnostic at point when Flymake is on."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (goto-char (+ (point-min) 6))
    (let ((flymake-mode t)
          (diagnostic (agent-shell-tests--make-flymake-diagnostic
                       (current-buffer) (point-min) 10
                       "unused variable" 'warning)))
      (cl-letf (((symbol-function 'flymake-diagnostics)
                 (lambda (&optional _beg _end) (list diagnostic))))
        (should (string-match-p "unused variable"
                                (agent-shell--get-flymake-error-context)))))))

(ert-deftest agent-shell--get-flymake-error-context-ignores-inactive-flymake-test ()
  "Return nothing from the flymake branch when `flymake-mode' is off.

Flycheck's `flycheck-eglot-mode' turns Flymake off but advises
`flymake-diagnostics' to answer with every cached diagnostic ending
at or after point, which puts diagnostics from other lines at point."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (goto-char (point-min))
    (let ((flymake-mode nil)
          (diagnostic (agent-shell-tests--make-flymake-diagnostic
                       (current-buffer) 12 18
                       "unused variable" 'warning)))
      (cl-letf (((symbol-function 'flymake-diagnostics)
                 (lambda (&optional _beg _end) (list diagnostic))))
        (should-not (agent-shell--get-flymake-error-context))))))

(ert-deftest agent-shell-active-message-hide-twice-test ()
  "Hiding an active message a second time shows nothing."
  (let ((active-message (agent-shell-active-message-show :text "Loading..."))
        (messages nil))
    (agent-shell-active-message-hide :active-message active-message)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (push (apply #'format format-string args) messages)))))
      (agent-shell-active-message-hide :active-message active-message))
    (should-not messages)))

(ert-deftest agent-shell-new-shell-prefix-prompts-for-agent-test ()
  "A prefix argument prompts for the agent despite a preferred one."
  (let ((agent-shell-preferred-agent-config 'preferred-agent)
        (picked '((:identifier . picked-agent)))
        (dwim-args nil))
    (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
               (lambda () (list '((:identifier . preferred-agent)))))
              ((symbol-function 'agent-shell-select-config)
               (lambda (&rest _) picked))
              ((symbol-function 'agent-shell--offer-saved-sessions)
               #'ignore)
              ((symbol-function 'agent-shell--dwim)
               (lambda (&rest args) (setq dwim-args args))))
      (agent-shell-new-shell)
      (should (equal dwim-args '(:new-shell t)))
      (agent-shell-new-shell '(4))
      (should (equal dwim-args (list :new-shell t :config picked))))))

(ert-deftest agent-shell-quick-prompt-requires-preferred-config-test ()
  "Without a preferred agent, no shell starts and nothing is read."
  (let ((agent-shell-preferred-agent-config nil)
        (started nil))
    (cl-letf (((symbol-function 'agent-shell--new-shell)
               (lambda (&rest _) (setq started t)))
              ((symbol-function 'read-from-minibuffer)
               (lambda (&rest _) (error "Should not prompt"))))
      (should-error (call-interactively #'agent-shell-quick-prompt)
                    :type 'user-error)
      (should-error (agent-shell-quick-prompt :prompt "hello")
                    :type 'user-error))
    (should-not started)))

(ert-deftest agent-shell-quick-prompt-submits-to-shell-buffer-test ()
  "The prompt goes to the new shell buffer, never the viewport."
  (let ((config '((:identifier . quick-agent)))
        (agent-shell-preferred-agent-config '(preselect . quick-agent))
        (agent-shell-prefer-viewport-interaction t)
        (shell-buffer (generate-new-buffer " *quick*"))
        (new-shell-args nil)
        (insert-args nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                   (lambda () (list config)))
                  ((symbol-function 'agent-shell--new-shell-cwd)
                   (lambda () "/project/"))
                  ((symbol-function 'read-from-minibuffer)
                   (lambda (&rest _) "do the thing"))
                  ((symbol-function 'agent-shell--new-shell)
                   (lambda (&rest args) (setq new-shell-args args) shell-buffer))
                  ((symbol-function 'agent-shell--insert-to-shell-buffer)
                   (lambda (&rest args) (setq insert-args args)))
                  ((symbol-function 'agent-shell-viewport--show-buffer)
                   (lambda (&rest _) (error "Should not use viewport"))))
          (call-interactively #'agent-shell-quick-prompt)
          (should (equal (plist-get new-shell-args :location) "/project/"))
          (should (equal (plist-get new-shell-args :config) config))
          (should (equal (plist-get insert-args :text) "do the thing"))
          (should (plist-get insert-args :submit))
          (should (eq (plist-get insert-args :shell-buffer) shell-buffer)))
      (kill-buffer shell-buffer))))

(ert-deftest agent-shell-quick-prompt-copies-region-into-minibuffer-test ()
  "An active region becomes the minibuffer's initial input."
  (let ((agent-shell-preferred-agent-config 'quick-agent)
        (transient-mark-mode t)
        (initial-input nil)
        (read-keymap nil)
        (insert-args nil))
    (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
               (lambda () (list '((:identifier . quick-agent)))))
              ((symbol-function 'agent-shell--new-shell-cwd)
               (lambda () "/project/"))
              ((symbol-function 'read-from-minibuffer)
               (lambda (_prompt &optional initial keymap &rest _)
                 (should minibuffer-allow-text-properties)
                 (setq initial-input initial)
                 (setq read-keymap keymap)
                 (concat "explain this" (car initial))))
              ((symbol-function 'agent-shell--new-shell)
               (lambda (&rest _) (current-buffer)))
              ((symbol-function 'agent-shell--insert-to-shell-buffer)
               (lambda (&rest args) (setq insert-args args))))
      (with-temp-buffer
        (insert "selected text")
        (set-mark (point-min))
        (goto-char (point-max))
        (activate-mark)
        (call-interactively #'agent-shell-quick-prompt)
        (should (equal (substring-no-properties (car initial-input))
                       "\n\nselected text"))
        (should (equal (cdr initial-input) 1))
        (should (eq read-keymap agent-shell-quick-prompt-map))
        (should (equal (substring-no-properties (plist-get insert-args :text))
                       "explain this\n\nselected text"))
        (should-not (region-active-p))))))

(ert-deftest agent-shell-quick-prompt-yank-inserts-clipboard-image-test ()
  "A clipboard image is appended after a blank line, leaving point put."
  (let ((saved-to nil))
    (cl-letf (((symbol-function 'window-system) (lambda (&rest _) 'ns))
              ((symbol-function 'agent-shell--dot-subdir)
               (lambda (_subdir) "/project/.agent-shell/screenshots"))
              ((symbol-function 'agent-shell--save-clipboard-image)
               (lambda (&rest args)
                 (setq saved-to (plist-get args :destination-dir))
                 "/project/.agent-shell/screenshots/clipboard.png"))
              ((symbol-function 'agent-shell--get-files-context)
               (lambda (&rest args)
                 (format "@%s" (car (plist-get args :files)))))
              ((symbol-function 'yank)
               (lambda (&rest _) (error "Should not yank text"))))
      (with-temp-buffer
        (insert "look at\n\nregion")
        (goto-char 8)
        (agent-shell-quick-prompt-yank)
        (should (equal saved-to "/project/.agent-shell/screenshots"))
        (should (equal (buffer-string)
                       "look at\n\nregion\n\n@/project/.agent-shell/screenshots/clipboard.png"))
        (should (equal (point) 8))))))

(ert-deftest agent-shell-quick-prompt-yank-falls-back-to-yank-test ()
  "Without a clipboard image, text is yanked as usual."
  (let ((kill-ring '("killed text"))
        (kill-ring-yank-pointer nil)
        (interprogram-paste-function nil))
    (setq kill-ring-yank-pointer kill-ring)
    (cl-letf (((symbol-function 'window-system) (lambda (&rest _) 'ns))
              ((symbol-function 'agent-shell--dot-subdir)
               (lambda (_subdir) "/project/.agent-shell/screenshots"))
              ((symbol-function 'agent-shell--save-clipboard-image)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (agent-shell-quick-prompt-yank)
        (should (equal (buffer-string) "killed text"))))))

(ert-deftest agent-shell--unchanged-lengths-test ()
  "Test `agent-shell--unchanged-lengths' function."
  (let ((case-fold-search t))
    (dolist (case '(("abc" "abc" nil)
                    ("abc" "abcd" ((:prefix . 3) (:suffix . 0)))
                    ("abcd" "abc" ((:prefix . 3) (:suffix . 0)))
                    ("" "x" ((:prefix . 0) (:suffix . 0)))
                    ("x" "" ((:prefix . 0) (:suffix . 0)))
                    ("aXa" "aYa" ((:prefix . 1) (:suffix . 1)))
                    ("aaa" "aaaa" ((:prefix . 3) (:suffix . 0)))
                    ("Abc" "abc" ((:prefix . 0) (:suffix . 2)))
                    ("héllo" "hallo" ((:prefix . 1) (:suffix . 3)))
                    ("say hello world" "say hi world" ((:prefix . 5) (:suffix . 6)))
                    ;; Suffix stops short of overlapping the prefix.
                    ("hello world" "hello brave world" ((:prefix . 6) (:suffix . 5)))))
      (with-temp-buffer
        (insert (nth 0 case))
        (let ((destination-buffer (current-buffer)))
          (with-temp-buffer
            (insert (nth 1 case))
            (should (equal (agent-shell--unchanged-lengths
                            :destination-buffer destination-buffer
                            :replacement-buffer (current-buffer))
                           (nth 2 case)))))))))

(ert-deftest agent-shell--replace-file-buffer-contents-change-range-test ()
  "Test change hooks see only the edited region."
  (skip-unless (>= emacs-major-version 31))
  (with-temp-buffer
    (insert "hello world")
    (let ((destination-buffer (current-buffer))
          (changes))
      (add-hook 'after-change-functions
                (lambda (beg end _length)
                  (push (cons beg end) changes))
                nil t)
      (with-temp-buffer
        (insert "hello brave world")
        (let ((replacement-buffer (current-buffer)))
          (with-current-buffer destination-buffer
            (agent-shell--replace-file-buffer-contents
             :replacement-buffer replacement-buffer
             :max-secs 1.0)
            (should (equal (buffer-string) "hello brave world"))
            (should changes)
            (should (seq-every-p (lambda (change)
                                   (and (>= (car change) 7)
                                        (<= (cdr change) 13)))
                                 changes))))))))

(ert-deftest agent-shell--replace-file-buffer-contents-timeout-test ()
  "Test a timed out replacement keeps markers in unchanged text.
Change hooks still see the whole, unnarrowed buffer."
  (skip-unless (>= emacs-major-version 31))
  (let ((old (concat "préfixe " (make-string 200000 ?A) " suffixe"))
        (new (concat "préfixe " (make-string 200001 ?a) " suffixe")))
    (with-temp-buffer
      (insert old)
      (let ((destination-buffer (current-buffer))
            (prefix-marker (copy-marker 2))
            (suffix-marker (copy-marker (1- (point-max))))
            (case-fold-search t)
            (hook-ran))
        (add-hook 'before-change-functions
                  (lambda (_beg _end)
                    (setq hook-ran t)
                    (should case-fold-search)
                    (should (= (point-min) 1))
                    (should (= (point-max) (1+ (length old)))))
                  nil t)
        (with-temp-buffer
          (insert new)
          (let ((replacement-buffer (current-buffer)))
            (with-current-buffer destination-buffer
              (should-not (agent-shell--replace-file-buffer-contents
                           :replacement-buffer replacement-buffer
                           :max-secs 0.000001))
              (should hook-ran)
              (should (equal (buffer-string) new))
              (should (= (marker-position prefix-marker) 2))
              (should (= (marker-position suffix-marker) (1- (point-max)))))))))))

(provide 'agent-shell-tests)
;;; agent-shell-tests.el ends here
