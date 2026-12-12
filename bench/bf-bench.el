;;; bf-bench.el --- Benchmark scenarios -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenarios run inside a real interactive session by bench/run, which
;; passes parameters through the environment:
;;
;;   BF_BENCH_SCENARIO  startup | open-files | scroll | type | move | long-line
;;   BF_BENCH_ARG       scenario argument (directory or file)
;;   BF_BENCH_SETUP     elisp evaluated before the scenario (the variant)
;;   BF_BENCH_OUT       file receiving one line: SECONDS GCS GC-SECONDS
;;   BF_BENCH_PROFILE   optional file receiving the CPU profile call tree

;;; Code:

(require 'profiler)

(defun bf-bench--env (name)
  "Return the environment variable NAME, or nil when unset or empty."
  (let ((value (getenv name)))
    (unless (or (null value) (string-empty-p value))
      value)))

(defun bf-bench--write-result (line)
  "Write LINE to BF_BENCH_OUT."
  (with-temp-file (getenv "BF_BENCH_OUT")
    (insert line "\n")))

(defconst bf-bench--prompt-functions
  '(read-from-minibuffer completing-read read-string read-key read-char
    read-event read-char-choice yes-or-no-p y-or-n-p)
  "Functions that wait for user input, which would hang a benchmark.")

(defun bf-bench--forbid-prompts ()
  "Make every prompt signal an error instead of waiting for input."
  (dolist (fn bf-bench--prompt-functions)
    (advice-add fn :override
                (lambda (&rest args)
                  (error "Prompt during benchmark: %S %S" fn args))
                '((name . bf-bench-no-prompt)))))

(defmacro bf-bench--time (&rest body)
  "Return the seconds taken by BODY, after a garbage collection."
  `(progn
     (garbage-collect)
     (let ((start (float-time)))
       ,@body
       (- (float-time) start))))

(defun bf-bench--git-files (dir limit)
  "Return up to LIMIT files tracked by git in DIR, in a stable order."
  (let ((default-directory (file-name-as-directory dir)))
    (seq-take (seq-filter #'file-regular-p (process-lines "git" "ls-files"))
              limit)))

(defun bf-bench-open-files (dir)
  "Time visiting and killing 200 tracked files of the repository DIR."
  (let ((files (mapcar (lambda (f) (expand-file-name f dir))
                       (bf-bench--git-files dir 200))))
    (bf-bench--time
     (dolist (file files)
       (kill-buffer (find-file-noselect file))))))

(defun bf-bench--visit (file)
  "Visit FILE in a single window, displayed from its start."
  (find-file file)
  (delete-other-windows)
  (goto-char (point-min))
  (redisplay t))

(defun bf-bench-scroll (file)
  "Time scrolling 100 screens of FILE, redisplaying each one."
  (bf-bench--visit file)
  (bf-bench--time
   (dotimes (_ 100)
     (scroll-up-command)
     (redisplay t))))

(defun bf-bench-type (file)
  "Time inserting 200 characters in FILE, redisplaying after each.
The buffer is never saved."
  (bf-bench--visit file)
  (let ((inhibit-read-only t))
    (prog1 (bf-bench--time
            (dotimes (_ 200)
              (insert "x")
              (redisplay t)))
      (set-buffer-modified-p nil))))

(defun bf-bench-move (file)
  "Time moving down 300 lines of FILE as commands, redisplaying each.
Running real commands also runs `pre-command-hook' and
`post-command-hook', which direct function calls would skip.
The key is BF_BENCH_KEY, \"C-n\" by default (\"j\" for evil)."
  (bf-bench--visit file)
  (let ((key (kbd (or (bf-bench--env "BF_BENCH_KEY") "C-n"))))
    (bf-bench--time
     (dotimes (_ 300)
       (execute-kbd-macro key)
       (redisplay t)))))

(defun bf-bench-long-line (file)
  "Time moving across the first, very long, line of FILE."
  (bf-bench--visit file)
  (let ((step (/ (line-end-position) 20)))
    (bf-bench--time
     (dotimes (_ 20)
       (forward-char step)
       (redisplay t))
     (beginning-of-line)
     (redisplay t))))

(defun bf-bench--scenario-seconds ()
  "Run the scenario named by BF_BENCH_SCENARIO and return its seconds."
  (let ((arg (getenv "BF_BENCH_ARG")))
    (pcase (getenv "BF_BENCH_SCENARIO")
      ("startup" (float-time (time-subtract after-init-time before-init-time)))
      ("open-files" (bf-bench-open-files arg))
      ("scroll" (bf-bench-scroll arg))
      ("type" (bf-bench-type arg))
      ("move" (bf-bench-move arg))
      ("long-line" (bf-bench-long-line arg))
      (other (error "Unknown scenario: %S" other)))))

(defun bf-bench--write-profile (file)
  "Write the fully expanded CPU profiler call tree to FILE."
  (profiler-report)
  (with-current-buffer (seq-find (lambda (b)
                                   (string-prefix-p "*CPU-Profiler-Report"
                                                    (buffer-name b)))
                                 (buffer-list))
    (goto-char (point-min))
    (while (not (eobp))
      (profiler-report-expand-entry t)
      (forward-line 1))
    (write-region (point-min) (point-max) file)))

(defun bf-bench--measure ()
  "Run the configured scenario, optionally profiled; return its seconds."
  (when-let* ((setup (bf-bench--env "BF_BENCH_SETUP")))
    (eval (car (read-from-string (concat "(progn " setup ")"))) t))
  (let ((profile (bf-bench--env "BF_BENCH_PROFILE")))
    (when profile (profiler-start 'cpu))
    (prog1 (bf-bench--scenario-seconds)
      (when profile
        (profiler-stop)
        (bf-bench--write-profile profile)))))

(defun bf-bench-run ()
  "Run the scenario described by the BF_BENCH_* environment variables.
Always exits Emacs: an error or a prompt is reported as an ERROR line."
  (bf-bench--forbid-prompts)
  ;; Real repositories ship directory-local variables and large files,
  ;; whose questions would otherwise abort the scenario.
  (setq enable-local-variables :safe
        large-file-warning-threshold nil)
  (condition-case err
      (let ((seconds (bf-bench--measure)))
        (bf-bench--write-result (format "%.6f %d %.6f" seconds gcs-done gc-elapsed)))
    (t (bf-bench--write-result
        (format "ERROR %s" (error-message-string err)))))
  (kill-emacs))

(provide 'bf-bench)
;;; bf-bench.el ends here
