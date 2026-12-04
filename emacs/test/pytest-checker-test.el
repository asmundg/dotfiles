;;; pytest-checker-test.el --- check the pytest flycheck checker -*- lexical-binding: t -*-

;; Loads the checker from .emacs.el into a bare Emacs, runs it on a fixture with
;; two failing tests, and asserts on the errors and their explanations. A second
;; fixture never finishes, and the check has to time out where it spins.
;;
;;   uv run --no-project --with pytest -- emacs -Q --batch -l emacs/test/pytest-checker-test.el

(dolist (pkg (directory-files "~/.emacs.d/straight/build" nil "^[^.]"))
  (add-to-list 'load-path (expand-file-name pkg "~/.emacs.d/straight/build")))
(require 'flycheck)
(require 'python-pytest)

(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../.emacs.el" (file-name-directory load-file-name)))
  (let ((beg (progn (search-forward "(defun asg/pytest-target")
                    (match-beginning 0)))
        (end (search-forward "(add-to-list 'flycheck-checkers 'pytest t))")))
    (eval (car (read-from-string
                (concat "(progn " (buffer-substring beg end) ")")))
          t)))

;; A hung check would block this test forever, so it gets a deadline too.
(defun pytest-checker-test-wait ()
  (let ((deadline (+ (float-time) 15)))
    (while (flycheck-running-p)
      (cl-assert (< (float-time) deadline) nil "check still running after 15s")
      (accept-process-output nil 0.1))))

(let ((fixture (expand-file-name "calc.py" (make-temp-file "pytest-checker" t))))
  (with-temp-file fixture
    (insert "def halve(x):\n"
            "    return 1 / x\n\n\n"
            "def test_add():\n"
            "    print(\"stdout from test_add\")\n"
            "    assert 1 + 2 == 4\n\n\n"
            "class TestGroup:\n"
            "    def test_halve(self):\n"
            "        assert halve(0) == 0\n"))
  (find-file fixture)
  (python-mode)
  (setq-local flycheck-checker 'pytest)
  (flycheck-mode 1)
  (flycheck-buffer)
  (pytest-checker-test-wait)
  (let ((seen (mapcar (lambda (err)
                        (list (flycheck-error-line err) (flycheck-error-id err)))
                      flycheck-current-errors)))
    (cl-assert (equal seen '((7 "test_add") (2 "TestGroup::test_halve")))
               nil "errors: %S" seen))
  (pcase-dolist (`(,line . ,expected) '((7 "stdout from test_add")
                                        (2 "return 1 / x" "TestGroup.test_halve")))
    (goto-char (point-min))
    (forward-line (1- line))
    (back-to-indentation)
    (when (get-buffer flycheck-explain-error-buffer)
      (kill-buffer flycheck-explain-error-buffer))
    (flycheck-explain-error-at-point)
    (let ((text (with-current-buffer flycheck-explain-error-buffer
                  (buffer-string))))
      (dolist (needle expected)
        (cl-assert (string-search needle text) nil
                   "line %s explanation lacks %S:\n%s" line needle text))))
  (princ "pytest checker: ok\n"))

(let ((fixture (expand-file-name "spin.py" (make-temp-file "pytest-checker" t)))
      (asg/pytest-timeout 2))
  (with-temp-file fixture
    ;; test_ok runs first, so pytest's progress dot precedes the timeout.
    (insert "def spin():\n"
            "    while True:\n"
            "        pass\n\n\n"
            "def test_ok():\n"
            "    pass\n\n\n"
            "def test_spin():\n"
            "    spin()\n"))
  (find-file fixture)
  (python-mode)
  (setq-local flycheck-checker 'pytest)
  (flycheck-mode 1)
  (flycheck-buffer)
  (pytest-checker-test-wait)
  (let ((seen (mapcar (lambda (err)
                        (list (flycheck-error-line err) (flycheck-error-message err)))
                      flycheck-current-errors)))
    (cl-assert (and (= (length seen) 1)
                    (memq (caar seen) '(2 3))
                    (string-search "timed out after 2s" (cadar seen)))
               nil "errors: %S" seen))
  (princ "pytest checker timeout: ok\n"))

;;; pytest-checker-test.el ends here
