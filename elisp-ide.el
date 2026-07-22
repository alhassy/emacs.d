;;; elisp-ide.el --- Lightweight "IntelliJ-style" runner for Emacs Lisp -*- lexical-binding: t; -*-

;; We want IntelliJ's feel ---green-triangle test runners--- for Emacs
;; Lisp, but Emacs Lisp is self-hosting: there is no external language
;; server to wire up, because `elisp-mode' + `eldoc' + `xref' already
;; give native hovers, signatures, and jump-to-definition.  So "the
;; IDE" reduces to two things `M-x elisp-ide' arms in one shot:
;;
;;   1. Margin ▶ play-buttons that run the `ert-deftest' at point, or
;;      every test in the buffer, without leaving the buffer.
;;
;;   2. Diagnostics ---turning on `flycheck-mode' (preferring whatever
;;      elisp checkers, e.g. `elsa'/`package-lint', are already
;;      installed) or falling back to the built-in `flymake'.
;;
;; This file is deliberately self-contained: it neither `require's nor
;; names `snap' (the project's own `ert-deftest'-generating fixture
;; macros, e.g. `deftest'/`deforgtest' in init-test.el), and it never
;; edits init.org/init.el/init-test.el.  Detection of "is this an ERT
;; test" works by *macro-expansion*, not by text search: a literal
;; regex for `"^(ert-deftest"' would miss every test written via a
;; fixture macro like `deftest', since those forms only become
;; `ert-deftest' after expansion.  We peel off one layer at a time with
;; `macroexpand-1', stopping the instant the head becomes `ert-deftest'
;; ---NOT `macroexpand-all', which would keep going and expand
;; `ert-deftest' itself away into its `ert-set-test' internals, so the
;; symbol `ert-deftest' never survives, defeating the very check we're
;; trying to make.  This recognizes plain `ert-deftest' forms and any
;; fixture-macro wrapper alike, with zero hard dependency: if `snap'
;; isn't loaded in a session, `deftest' simply isn't bound and never
;; appears in such a buffer.
;;
;; Only TOP-LEVEL forms are scanned --- a test buried inside `when',
;; `if', `progn', etc. is invisible to both `elisp-ide' and ERT itself
;; (it would never register, since the wrapping form may never
;; evaluate its body), so no button is drawn for it.  By way of
;; example, the `(when nil (ert-deftest example ...))' block a little
;; below this commentary is INERT documentation, not a runnable test:
;; no button appears beside it, and that's correct, not a bug.
;;
;; Entry points:
;;   `elisp-ide'                      ---turnkey: arm runner + diagnostics.
;;   `elisp-ide-run-test-at-point'    ---run the single test enclosing point.
;;   `elisp-ide-run-test-file'        ---run every test defined in this buffer.
;;   `elisp-ide-run-all-tests'        ---re-run every test ERT currently knows.
;;   `elisp-ide-run-test-file-in-subprocess' ---clean-room `emacs -Q --batch' run.
;;   `elisp-ide-show-usages'          ---find project-wide usages of the
;;                                        definition at point (IntelliJ's
;;                                        "[N usages]"; SLOW, strictly on-demand).
;;   `elisp-ide--show-history'        ---show `git log -L' for just the
;;                                        definition at point, via Magit.
;;   `elisp-ide--show-screenshot'     ---screenshot the definition at point to
;;                                        a PNG, via `posframe' + macOS's
;;                                        `screencapture' (macOS only).
;;
;; The visual play buttons are drawn by `elisp-ide-mode', a minor mode that
;; puts clickable ▶ triangles in the left margin beside each `ert-deftest'
;; (or fixture-macro-generated test) and at the top of the file, plus a
;; "[Usages | History]" annotation (or "[Usages | History | Screenshot]" on
;; macOS, where `elisp-ide--show-screenshot' can actually work) above every
;; top-level `defun'/`defmacro'/`defvar' ---"Usages" finds project-wide
;; callers, "History" shows that definition's own `git log -L', "Screenshot"
;; renders it via a `posframe' child frame captured with `screencapture'.
;; Each segment is independently clickable within the same annotation line.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'xref)

(defgroup elisp-ide nil
  "Run Emacs Lisp ERT tests from Emacs, IntelliJ-style."
  :group 'tools
  :prefix "elisp-ide-")

(defcustom elisp-ide-batch-emacs-command "emacs"
  "Emacs executable used by `elisp-ide-run-test-file-in-subprocess'."
  :type 'string
  :group 'elisp-ide)

;;; ---------------------------------------------------------------------------
;;; Recognizing ERT tests ---by macroexpansion, not by text
;;; ---------------------------------------------------------------------------

(defun elisp-ide--ert-deftest-name (form)
  "If FORM expands to an `ert-deftest', return its test name (a symbol).
Otherwise return nil.  `ert-deftest' is itself a macro ---it expands
\(via `macroexpand-all') all the way down to `ert-set-test' internals,
so the literal symbol `ert-deftest' never survives a full expansion,
not even for a literal `(ert-deftest ...)' form.  We instead expand
ONE layer at a time with `macroexpand-1', stopping the instant the
head becomes `ert-deftest' ---this peels off fixture-macro wrappers
like `deftest'/`deforgtest' without ever expanding `ert-deftest'
itself, recognizing both plain and fixture-generated tests alike.

Wrapped in `ignore-errors': some buffers ---e.g. a tangled `init.el'
using `easy-access-mode''s string-as-accessor `setf' forms like
`(setf (\"c\" org-speed-commands) ...)'--- contain top-level forms that
read back fine as plain lists but choke `macroexpand-1'/`macrop' on
a non-symbol head (`wrong-type-argument symbolp ...').  Such a form is
certainly not an `ert-deftest', so swallowing the error and reporting
\"not a test\" is exactly the right degradation ---surfacing it instead
would abort `elisp-ide-mode' for the whole buffer over an irrelevant
form, as happened when activating it in `init.el'."
  (ignore-errors
    (while (and (consp form) (not (eq (car form) 'ert-deftest))
                (symbolp (car form)) (macrop (car form)))
      (setq form (macroexpand-1 form)))
    (when (and (consp form) (eq (car form) 'ert-deftest))
      (cadr form))))

(defconst elisp-ide--definition-heads
  '(defun defmacro defvar defcustom defsubst defvar-local
    cl-defun cl-defmacro cl-defmethod cl-defgeneric cl-defstruct
    define-minor-mode define-derived-mode)
  "Top-level form heads `elisp-ide' treats as \"a definition\".
Beyond plain `defun'/`defvar', also covers the `cl-lib' definers
\(`cl-defun', `cl-defmacro', ...) and the two `define-*-mode' macros,
since these are exactly as common in real elisp as `defun' itself and
deserve the same Usages/History/Collapse treatment.")

(defun elisp-ide--map-forms (function &optional pos)
  "Call FUNCTION with (FORM . POSITION) for each relevant form in the buffer.
Walks top-level forms via `read', plus ---DEPTH 2--- one level into the
body of any top-level form whose own head is not itself a recognized
definition/test head, so `(with-eval-after-load FEATURE (defun ...))'
style wrapping is visible without a full recursive buffer walk (which
would risk pathological slowness on deeply-nested real code for a
feature that exists purely for IDE-button convenience). FUNCTION
decides for itself whether each FORM is interesting; this just visits
candidates. POSITION is the buffer position FORM begins at, in both
the top-level and depth-2 case.

A malformed form simply stops the scan from that point rather than
erroring out, matching the established behavior of the scanners this
generalizes (`elisp-ide--map-top-level-tests' and
`elisp-ide--map-top-level-definitions', now both built on this)."
  (save-excursion
    (goto-char (or pos (point-min)))
    (condition-case nil
        (while t
          (forward-comment most-positive-fixnum)
          (when (eobp) (signal 'end-of-buffer nil))
          (let* ((start (point))
                 (wrapper-end (save-excursion (forward-sexp) (point)))
                 (form (read (current-buffer))))
            (funcall function form start)
            ;; DEPTH 2: if this top-level form isn't itself a recognized
            ;; head, peek one level into its body for nested definitions
            ;; /tests ---covers `(with-eval-after-load ... (defun ...))',
            ;; `(progn (defun ...))', `(when ... (ert-deftest ...))', etc.
            (unless (and (consp form) (symbolp (car form))
                         (or (memq (car form) elisp-ide--definition-heads)
                             (eq (car form) 'ert-deftest)
                             (and (macrop (car form))
                                  (ignore-errors (elisp-ide--ert-deftest-name form)))))
              (save-excursion
                (goto-char start)
                (ignore-errors
                  (down-list)
                  (while (< (point) wrapper-end)
                    (forward-comment most-positive-fixnum)
                    (when (< (point) wrapper-end)
                      (let* ((inner-start (point))
                             (inner-form (ignore-errors (read (current-buffer)))))
                        (if (consp inner-form)
                            (funcall function inner-form inner-start)
                          (unless inner-form (goto-char wrapper-end)))))))))
            (goto-char wrapper-end)))
      (end-of-buffer nil)
      (end-of-file nil))))

(defun elisp-ide--map-top-level-tests (function)
  "Call FUNCTION with (NAME . POSITION) for each test defined in the buffer.
POSITION is the buffer position where the test's enclosing form begins
---which, since `elisp-ide--map-forms' looks one level into non-definition
wrappers (`with-eval-after-load', `progn', ...), may be nested one
level deep rather than strictly top-level."
  (elisp-ide--map-forms
   (lambda (form pos)
     (when-let* ((name (elisp-ide--ert-deftest-name form)))
       (funcall function name pos)))))

(defun elisp-ide--enclosing-form-at-depth (classify &optional max-depth)
  "Walk outward from point up to MAX-DEPTH list levels (default 2),
returning the buffer position of the nearest enclosing form for which
\(CLASSIFY FORM) is non-nil, or nil if none of the levels match.

`beginning-of-defun' alone only finds the OUTERMOST top-level form
---for `(with-eval-after-load FEATURE (defun NAME ...))', that is the
`with-eval-after-load' wrapper, not the nested `defun' ---so a literal
`(read (current-buffer))' there sees the wrapper, not the definition
point is actually inside. Walking up via `backward-up-list' one level
at a time and classifying each enclosing list directly is what
actually finds the nested definition; MAX-DEPTH bounds this to the
same depth-2 reach as `elisp-ide--map-forms', for the same reason
\(real elisp doesn't nest definitions deeper than this, and an
unbounded walk risks pathological slowness for no real benefit)."
  (save-excursion
    (let ((depth 0) (found nil))
      (while (and (not found) (< depth (or max-depth 2)))
        (condition-case nil
            (progn
              (backward-up-list 1 t t)
              (let ((pos (point)))
                (when-let* ((form (ignore-errors (save-excursion (read (current-buffer)))))
                            (_ (funcall classify form)))
                  (setq found pos))))
          (scan-error (setq depth (or max-depth 2))))
        (setq depth (1+ depth)))
      found)))

(defun elisp-ide--test-at-point ()
  "Return the name of the `ert-deftest' (or fixture-generated test) at point.
Returns nil when point is not inside a recognizable test form (within
`elisp-ide--enclosing-form-at-depth''s depth-2 reach), or when the
enclosing form can't even be read (e.g. unbalanced parens)."
  (save-excursion
    (end-of-line)
    (when-let* ((pos (elisp-ide--enclosing-form-at-depth #'elisp-ide--ert-deftest-name)))
      (goto-char pos)
      (ignore-errors (elisp-ide--ert-deftest-name (read (current-buffer)))))))

(defun elisp-ide--buffer-test-names ()
  "Return a list of every test name defined in the current buffer."
  (let (names)
    (elisp-ide--map-top-level-tests (lambda (name _pos) (push name names)))
    (nreverse names)))

;;; ---------------------------------------------------------------------------
;;; Running tests
;;; ---------------------------------------------------------------------------

;;;###autoload
(defun elisp-ide-run-test-at-point ()
  "Run the single ERT test enclosing point.
Falls back to running the whole file when point is not inside a
recognizable test form."
  (interactive)
  (let ((name (elisp-ide--test-at-point)))
    (if name
        (progn
          (eval-defun nil)
          (message "Running %s" name)
          (ert name))
      (message "No test at point; running whole file")
      (elisp-ide-run-test-file))))

;;;###autoload
(defun elisp-ide-run-test-file ()
  "Run every ERT test defined in the current buffer."
  (interactive)
  (eval-buffer)
  (let ((names (elisp-ide--buffer-test-names)))
    (if names
        (progn
          (message "Running %d test(s) in %s" (length names) (buffer-name))
          (ert `(member ,@names)))
      (user-error "No `ert-deftest' (or fixture-generated test) found in this buffer"))))

;;;###autoload
(defun elisp-ide-run-all-tests ()
  "Re-run every ERT test currently registered, in any buffer.
This is elisp's loose analogue of \"re-run last\": there is no
module/directory to replay, so it simply re-runs everything ERT knows
about, the way `M-: (ert t)' does."
  (interactive)
  (ert t))

;;;###autoload
(defun elisp-ide-run-test-file-in-subprocess ()
  "Run this file's tests in a clean `emacs -Q --batch' subprocess.
Unlike `elisp-ide-run-test-file', this never touches the running
session's state ---useful to verify a file in isolation, mirroring how
`java-ide' runs tests through a separate Gradle process.  Reports
through a dedicated `compile' buffer."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "Buffer has no file")))
         (command (string-join
                   (list elisp-ide-batch-emacs-command
                         "-Q" "--batch"
                         "-l" (shell-quote-argument file)
                         "--eval" (shell-quote-argument
                                   "(ert-run-tests-batch-and-exit)"))
                   " "))
         (compilation-buffer-name-function (lambda (&rest _) "*elisp-ide-test*")))
    (compile command)))

;;; ---------------------------------------------------------------------------
;;; Visual play buttons (margin triangles)
;;; ---------------------------------------------------------------------------

(defun elisp-ide--make-play-button (help action)
  "Return a clickable ▶ string for the margin: HELP tooltip, ACTION on click."
  (let ((map (make-sparse-keymap)))
    (define-key map [left-margin mouse-1] action)
    (define-key map [mouse-1] action)
    (define-key map (kbd "RET") action)
    (propertize "▶"
                'face 'success
                'help-echo help
                'keymap map
                'mouse-face 'highlight)))

(defun elisp-ide--button-overlay (pos help action)
  "Place a margin play button at the line containing POS.
HELP is the tooltip; ACTION is the command run on click."
  (save-excursion
    (goto-char pos)
    (let* ((bol (line-beginning-position))
           (ov (make-overlay bol (1+ bol)))
           (button (elisp-ide--make-play-button help action)))
      (overlay-put ov 'elisp-ide t)
      (overlay-put ov 'before-string
                   (propertize " " 'display `((margin left-margin) ,button)))
      ov)))

(defun elisp-ide--clear-buttons ()
  "Remove all elisp-ide margin overlays from the current buffer."
  (remove-overlays (point-min) (point-max) 'elisp-ide t))

(defun elisp-ide--form-definition-name (form)
  "If FORM is a recognized definition (see `elisp-ide--definition-heads'),
return its name as a string. Otherwise return nil. Shared by every
definition-detecting entry point ---`elisp-ide--map-top-level-definitions',
`elisp-ide--definition-name-at-point'--- so they always agree on what
counts as \"a definition\". Wrapped in `ignore-errors' for the same
reason `elisp-ide--ert-deftest-name' is: some forms read back fine as
plain lists but aren't shaped the way a real definition is (e.g. the
second element isn't a bare symbol), and that's simply \"not a
definition\", not an error worth surfacing."
  (ignore-errors
    (and (consp form)
         (memq (car form) elisp-ide--definition-heads)
         (symbol-name (cadr form)))))

(defun elisp-ide--map-top-level-definitions (function)
  "Call FUNCTION with (NAME . POSITION) for each definition in the buffer.
POSITION may be nested one level deep, not strictly top-level ---see
`elisp-ide--map-forms'. Recognizes every head in
`elisp-ide--definition-heads' via `elisp-ide--form-definition-name'."
  (elisp-ide--map-forms
   (lambda (form pos)
     (when-let* ((name (elisp-ide--form-definition-name form)))
       (funcall function name pos)))))

(declare-function magit-log-setup-buffer "magit-log")
(declare-function magit-log-arguments "magit-log")
(declare-function magit-file-relative-name "magit-git")
(declare-function magit-get-current-branch "magit-git")

(defun elisp-ide--defun-line-range (pos)
  "Return (START-LINE . END-LINE) of the top-level form at buffer position POS.
1-indexed, inclusive, suitable for git's `-L START,END:FILE'. Built on
the standard `thing-at-point' primitive for \"defun\" rather than a
hand-rolled `forward-sexp' walk: `bounds-of-thing-at-point' already
goes through `beginning-of-defun'/`end-of-defun' (honoring
`end-of-defun-function' and friends), so it is the robust, idiomatic
way to ask Emacs \"what are the bounds of the function around here\"."
  (save-excursion
    (goto-char pos)
    (let ((bounds (bounds-of-thing-at-point 'defun)))
      (cons (line-number-at-pos (car bounds))
            (line-number-at-pos (cdr bounds))))))

(defun elisp-ide--show-history (name pos)
  "Show the git log of just the definition NAME (at buffer position POS).

Calls `magit-log-setup-buffer' (the same plumbing
`magit-log-trace-definition' uses) directly with an explicit `-L
START,END:FILE' line range, computed from the buffer via
`forward-sexp' --- NOT with git's `-L :NAME:FILE' funcname syntax,
which `magit-log-trace-definition' normally uses. That syntax requires
a `diff.<driver>.xfuncname' pattern AND a `.gitattributes' entry
mapping `*.el' to it; neither exists by default in a fresh Git
install, or in this very config's own repo (verified: `git
check-attr diff -- elisp-ide.el' reports `unspecified'), so it would
fail with \"no match\" for everyone out of the box. Since `elisp-ide.el'
is self-contained ---no edits to the user's gitconfig or
`.gitattributes'--- and we already have the buffer's own sexp
structure on hand, computing the exact line range ourselves is both
more robust and avoids any setup step entirely.

A no-op with a clear message outside Magit/a Git repo, or for an
unsaved buffer with no FILE to trace."
  (cond
   ((not (fboundp 'magit-log-setup-buffer))
    (user-error "elisp-ide: `magit' is not installed; cannot show history"))
   ((not buffer-file-name)
    (user-error "elisp-ide: buffer has no file to trace history for"))
   (t
    (require 'magit)
    (let* ((file (magit-file-relative-name buffer-file-name))
           (range (elisp-ide--defun-line-range pos))
           (commit (or (magit-get-current-branch) "HEAD")))
      (message "elisp-ide: showing history of `%s' (lines %d-%d)" name (car range) (cdr range))
      (magit-log-setup-buffer
       (list commit)
       (cons (format "-L%d,%d:%s" (car range) (cdr range) file)
             (cl-delete "-L" (car (magit-log-arguments)) :test #'string-prefix-p))
       nil)))))

;; We tried `tecosaur/screenshot' first, but it hard-depends on
;; `x-export-frames' ---an X11-only primitive that doesn't exist AT ALL
;; on NS/macOS Emacs builds (`system-configuration-features' on a
;; macOS build has no "X" entry; `(fboundp 'x-export-frames)' is nil).
;; This is a known, open, unfixed upstream bug:
;; https://github.com/tecosaur/screenshot/issues/13 ---so on macOS it
;; can never work, no matter how `elisp-ide.el' calls it. Rather than
;; install a package that is guaranteed to error on this platform, we
;; roll our own using only stock macOS tooling: render the defun into
;; an undecorated `posframe' child frame (a real dependency-free
;; Emacs primitive, no separate package needed beyond `posframe'
;; itself, which we already require), read that frame's `window-id'
;; frame parameter (on NS builds this *is* the real macOS window
;; number/CGWindowID, not an Emacs-internal handle), then shell out to
;; macOS's built-in `screencapture -l<id>' to grab exactly that window
;; ---no AppleScript/`osascript' needed for the ID itself. The very
;; first capture will prompt macOS for Screen Recording permission
;; (a one-time system dialog, same as any screenshot tool); nothing
;; here needs Accessibility permission.

(declare-function posframe-show "posframe")
(declare-function posframe-delete-frame "posframe")

(defcustom elisp-ide-screenshot-file-directory temporary-file-directory
  "Directory `elisp-ide--show-screenshot' writes its PNG files into."
  :type 'directory
  :group 'elisp-ide)

(defun elisp-ide--screencapture-available-p ()
  "Return non-nil when Screenshot's prerequisites are all met.
Needs macOS's `screencapture' (the platform-specific capture
mechanism; no cross-platform equivalent exists for window-id based
capture) AND `posframe' (used to render the snippet into its own
undecorated frame; an optional package, like `flycheck'/`magit'
elsewhere in this file ---NOT a hard dependency of `elisp-ide.el')."
  (and (eq window-system 'ns)
       (executable-find "screencapture")
       (require 'posframe nil t)
       t))

(defun elisp-ide--show-screenshot (pos)
  "Screenshot the defun at buffer position POS to a PNG, macOS-native.

Renders the defun's text (with its own buffer's font-lock applied)
into an undecorated `posframe' child frame sized to fit, reads that
frame's real macOS window number from its `window-id' frame
parameter, then shells out to `screencapture -o -l<id>' to capture
exactly that window to a PNG under `elisp-ide-screenshot-file-directory'.
See the commentary above this function for why we don't use
`tecosaur/screenshot' (it cannot work on macOS at all, upstream bug
https://github.com/tecosaur/screenshot/issues/13).

Synchronous and fire-and-forget, unlike `tecosaur/screenshot''s
`transient' config menu ---there is no interactive step here, by
design, since we are not reusing its UI."
  (unless (elisp-ide--screencapture-available-p)
    (user-error "elisp-ide: Screenshot needs macOS's `screencapture'; unavailable on this platform"))
  (goto-char pos)
  (let* ((bounds (or (bounds-of-thing-at-point 'defun)
                      (user-error "No definition at point to screenshot")))
         (source-buffer (current-buffer))
         (snippet (buffer-substring (car bounds) (cdr bounds)))
         (render-buffer (generate-new-buffer " *elisp-ide-screenshot*")))
    (with-current-buffer render-buffer
      (insert snippet)
      ;; Reuse the source buffer's major mode so font-lock matches what
      ;; you actually see in the editor, not a generic/no-highlight render.
      (delay-mode-hooks (funcall (buffer-local-value 'major-mode source-buffer)))
      (font-lock-ensure))
    (let* ((frame (posframe-show render-buffer
                                  :min-width 40
                                  :internal-border-width 8
                                  :internal-border-color "gray50"))
           (window-id (frame-parameter frame 'window-id))
           (file (expand-file-name
                  (format-time-string "elisp-ide-screenshot-%Y%m%d-%H%M%S.png")
                  elisp-ide-screenshot-file-directory)))
      (redisplay t)
      ;; `screencapture' needs a beat to see a just-created window; a tiny
      ;; synchronous sleep here is simpler than wiring up a process
      ;; sentinel for what is a sub-second, one-shot CLI call.
      (sleep-for 0.1)
      (unwind-protect
          (let ((status (call-process "screencapture" nil nil nil "-o" "-x"
                                       (format "-l%s" window-id) file)))
            (if (and (eq status 0) (file-exists-p file))
                (progn
                  (kill-new file)
                  (message "elisp-ide: screenshot saved to %s (path copied to kill-ring)" file))
              (user-error "elisp-ide: `screencapture' failed (status %s)" status)))
        (posframe-delete-frame render-buffer)
        (kill-buffer render-buffer)))))

;;; ---------------------------------------------------------------------------
;;; Collapse/Expand ---hiding a defun's body behind a clickable "..."
;;; ---------------------------------------------------------------------------
;;
;; Unlike Usages/History/Screenshot, this one mutates how the buffer is
;; DISPLAYED (not its text ---a `display' overlay, never a deletion), and
;; that display state must survive `elisp-ide--place-buttons' redrawing
;; on every save/idle-refresh. Collapse state needs no separate
;; tracking variable: the fold overlay's mere PRESENCE over a defun's
;; body *is* the state (see `elisp-ide--fold-overlay-at'), and it is
;; tagged `elisp-ide-fold' ---a category distinct from the plain
;; `elisp-ide' tag `elisp-ide--clear-buttons' wipes on every redraw, so
;; collapsing survives typing/saving elsewhere in the buffer.

(defun elisp-ide--fold-overlay-at (pos)
  "Return the `elisp-ide-fold' overlay for the defun starting at POS, or nil.
The fold overlay only covers the BODY (after the arglist), not the
whole defun, so it never sits at POS itself ---hunting across the
defun's full `bounds-of-thing-at-point' extent, not just the single
character at POS, is what actually finds it."
  (catch 'found
    (let ((bounds (save-excursion (goto-char pos) (bounds-of-thing-at-point 'defun))))
      (when bounds
        (dolist (ov (overlays-in (car bounds) (cdr bounds)))
          (when (overlay-get ov 'elisp-ide-fold)
            (throw 'found ov)))))))

(defun elisp-ide--collapse-defun-at (pos)
  "Hide the body of the defun at buffer position POS behind a clickable \"...\".
The header line (up to and including the arglist) stays visible; the
docstring and body collapse into a single clickable \"...\" that expands
back on click. A no-op if POS isn't inside a recognizable definition,
or if it's already collapsed."
  (save-excursion
    (goto-char pos)
    (let ((bounds (bounds-of-thing-at-point 'defun)))
      (unless bounds (user-error "No definition at point to collapse"))
      (unless (elisp-ide--fold-overlay-at (car bounds))
        (goto-char (car bounds))
        (down-list)                    ; into (defun|defmacro NAME (args...) BODY)
        (forward-sexp 3)                ; head, name, arglist
        (let* ((body-start (point))
               ;; `(cdr bounds)' is one past the defun's own closing paren
               ;; (typically the trailing newline); covering all the way to
               ;; it ---not stopping one short--- means the hidden range
               ;; already includes that final ")", so the "...)" display
               ;; string supplies the only closing paren actually shown.
               (body-end (cdr bounds))
               (ov (make-overlay body-start body-end)))
          (when (< body-start body-end)
            (overlay-put ov 'elisp-ide-fold t)
            (overlay-put ov 'evaporate t)
            (overlay-put ov 'display
                         (propertize "...)"
                                     'face 'shadow
                                     'help-echo "Click to expand"
                                     'mouse-face 'highlight
                                     'keymap
                                     (let ((map (make-sparse-keymap))
                                           (action (lambda ()
                                                     (interactive)
                                                     (elisp-ide--expand-defun-at (car bounds)))))
                                       (define-key map [mouse-1] action)
                                       (define-key map (kbd "RET") action)
                                       map)))))))))

(defun elisp-ide--expand-defun-at (pos)
  "Reveal the body of the defun at buffer position POS, undoing a collapse."
  (when-let* ((ov (elisp-ide--fold-overlay-at pos)))
    (delete-overlay ov)))

(defun elisp-ide--defun-collapsed-p (pos)
  "Return non-nil when the defun at buffer position POS is currently collapsed."
  (and (elisp-ide--fold-overlay-at pos) t))

(defun elisp-ide--toggle-collapse (name pos &optional all)
  "Toggle collapse state of the definition NAME at buffer position POS.
With ALL non-nil (the `C-u' prefix from the menu click), toggle EVERY
top-level definition in the buffer to the OPPOSITE of NAME's current
state instead ---so `C-u' on an expanded defun collapses everything,
and `C-u' on a collapsed one expands everything, rather than each
defun flipping independently into a mixed state."
  (if all
      (let ((collapsing (not (elisp-ide--defun-collapsed-p pos))))
        (elisp-ide--map-top-level-definitions
         (lambda (_name p)
           (if collapsing
               (elisp-ide--collapse-defun-at p)
             (elisp-ide--expand-defun-at p))))
        (message "elisp-ide: %s every definition in this buffer"
                 (if collapsing "collapsed" "expanded")))
    (if (elisp-ide--defun-collapsed-p pos)
        (progn (elisp-ide--expand-defun-at pos)
               (message "elisp-ide: expanded `%s'" name))
      (elisp-ide--collapse-defun-at pos)
      (message "elisp-ide: collapsed `%s'" name)))
  ;; Buttons are about to be redrawn (we're called from a button click,
  ;; and `elisp-ide--place-buttons' only re-tags the `elisp-ide' overlay
  ;; category, never `elisp-ide-fold') so the Collapse/Expand label must
  ;; be refreshed here explicitly to reflect the new state immediately.
  (elisp-ide--place-buttons))

(defun elisp-ide--make-collapse-button (name pos)
  "Return a clickable \"Collapse\"/\"Expand\" string for NAME at POS.
Label reflects current state: \"Collapse\" when expanded, \"Expand\"
when collapsed. A `C-u' prefix before the click acts on every
definition in the buffer (see `elisp-ide--toggle-collapse')."
  (let ((map (make-sparse-keymap))
        (action (lambda ()
                  (interactive)
                  (elisp-ide--toggle-collapse name pos current-prefix-arg))))
    (define-key map [mouse-1] action)
    (define-key map (kbd "RET") action)
    (propertize (if (elisp-ide--defun-collapsed-p pos) "Expand" "Collapse")
                'face 'shadow
                'help-echo (format "Toggle folding of `%s' (mouse-1; C-u mouse-1 for all defuns)" name)
                'keymap map
                'mouse-face 'highlight)))

(defun elisp-ide--has-advice-p (name)
  "Return non-nil when the function NAME (a string) currently has any advice."
  (let ((sym (intern-soft name)) (found nil))
    (when (and sym (fboundp sym))
      (advice-mapc (lambda (&rest _) (setq found t)) sym))
    found))

(defun elisp-ide--remove-all-advice (name)
  "Strip every piece of advice off the function NAME (a string).
Immediate, no confirmation ---advice is trivial to reapply by
re-evaluating whatever `advice-add' call installed it, so this is
treated as low-stakes the same way Collapse/Expand is, not a
destructive action worth a `y-or-n-p' gate."
  (let ((sym (intern-soft name)))
    (unless (and sym (fboundp sym))
      (user-error "elisp-ide: `%s' is not a bound function" name))
    (let ((n 0))
      (advice-mapc (lambda (advice-fn _props)
                     (advice-remove sym advice-fn)
                     (setq n (1+ n)))
                   sym)
      (message "elisp-ide: removed %d piece%s of advice from `%s'"
               n (if (= n 1) "" "s") name))))

(defun elisp-ide--make-usages-and-history-button (name pos)
  "Return a clickable \"[Usages | History | Screenshot | Collapse | ...]\" string.
For NAME at POS. Independently-clickable segments in one annotation:
\"Usages\" runs the on-demand `xref' search (see the \"N usages\"
commentary above), \"History\" runs `elisp-ide--show-history',
\"Screenshot\" (when `elisp-ide--screencapture-available-p', i.e. on
macOS) runs `elisp-ide--show-screenshot', \"Collapse\"/\"Expand\"
toggles `elisp-ide--toggle-collapse', and ---only when NAME is a
function that currently has advice on it--- \"Remove advice\" strips
all of it via `elisp-ide--remove-all-advice'. None does anything until
clicked ---they are all either slow/external-process-bound or, for
Screenshot/Collapse/Remove-advice, inherently interactive/mutating, so
none is auto-computed."
  (let ((usages-map (make-sparse-keymap))
        (history-map (make-sparse-keymap))
        (usages-action
         (lambda ()
           (interactive)
           (message "elisp-ide: searching for usages of `%s' (project-wide, may take a few seconds)..." name)
           (elisp-ide--find-usages-async
            name
            (lambda (results) (elisp-ide--show-xref-results name results)))))
        (history-action
         (lambda () (interactive) (elisp-ide--show-history name pos))))
    (define-key usages-map [mouse-1] usages-action)
    (define-key usages-map (kbd "RET") usages-action)
    (define-key history-map [mouse-1] history-action)
    (define-key history-map (kbd "RET") history-action)
    (concat
     "["
     (propertize "Usages"
                 'face 'shadow
                 'help-echo (format "Find project-wide usages of `%s' (mouse-1)" name)
                 'keymap usages-map
                 'mouse-face 'highlight)
     (propertize " | " 'face 'shadow)
     (propertize "History"
                 'face 'shadow
                 'help-echo (format "Show git log -L for `%s' (mouse-1)" name)
                 'keymap history-map
                 'mouse-face 'highlight)
     (if (elisp-ide--screencapture-available-p)
         (let ((screenshot-map (make-sparse-keymap))
               (screenshot-action
                (lambda () (interactive) (elisp-ide--show-screenshot pos))))
           (define-key screenshot-map [mouse-1] screenshot-action)
           (define-key screenshot-map (kbd "RET") screenshot-action)
           (concat
            (propertize " | " 'face 'shadow)
            (propertize "Screenshot"
                        'face 'shadow
                        'help-echo (format "Screenshot `%s' to a PNG via macOS's screencapture (mouse-1)" name)
                        'keymap screenshot-map
                        'mouse-face 'highlight)))
       "")
     (propertize " | " 'face 'shadow)
     (elisp-ide--make-collapse-button name pos)
     (if (elisp-ide--has-advice-p name)
         (let ((advice-map (make-sparse-keymap))
               (advice-action
                (lambda ()
                  (interactive)
                  (elisp-ide--remove-all-advice name)
                  ;; The button's own visibility depends on whether NAME
                  ;; still has advice, so (unlike Usages/History/Screenshot,
                  ;; which never change their own future visibility) this
                  ;; one must trigger a redraw the same way Collapse/Expand
                  ;; does, or the now-stale "Remove advice" segment would
                  ;; linger until the next unrelated save/idle-refresh.
                  (elisp-ide--place-buttons))))
           (define-key advice-map [mouse-1] advice-action)
           (define-key advice-map (kbd "RET") advice-action)
           (concat
            (propertize " | " 'face 'shadow)
            (propertize "Remove advice"
                        'face 'shadow
                        'help-echo (format "Strip all advice from `%s' (mouse-1)" name)
                        'keymap advice-map
                        'mouse-face 'highlight)))
       "")
     "]")))

(defun elisp-ide--place-buttons ()
  "Scan the buffer and draw play/usages buttons beside each definition."
  (elisp-ide--clear-buttons)
  (when (elisp-ide--buffer-test-names)
    ;; A button at the top of the file ---runs every test in the buffer.
    (save-excursion
      (goto-char (point-min))
      (elisp-ide--button-overlay
       (point) "Run all tests in this file (mouse-1)"
       (lambda () (interactive) (elisp-ide-run-test-file)))))
  ;; A button on every recognized test form, regardless of which macro
  ;; (`ert-deftest', `deftest', `deforgtest', ...) defined it.
  (elisp-ide--map-top-level-tests
   (lambda (name pos)
     (elisp-ide--button-overlay
      pos (format "Run %s (mouse-1)" name)
      (let ((target pos))
        (lambda ()
          (interactive)
          (save-excursion
            (goto-char target)
            (elisp-ide-run-test-at-point)))))))
  ;; A "[Usages | History]" annotation above every top-level definition, so
  ;; both the slow project-wide xref search (see commentary further below)
  ;; and the `git log -L' for just this definition are one click away,
  ;; instead of requiring `M-x elisp-ide-show-usages' by name.
  (elisp-ide--map-top-level-definitions
   (lambda (name pos)
     (save-excursion
       (goto-char pos)
       (let* ((indent (current-indentation))
              (ov (make-overlay pos pos)))
         (overlay-put ov 'elisp-ide t)
         (overlay-put ov 'before-string
                      (concat (make-string indent ?\s)
                              (elisp-ide--make-usages-and-history-button name pos)
                              "\n")))))))

(defcustom elisp-ide-refresh-idle-delay 0.5
  "Seconds of idle time before `elisp-ide-mode' redraws its play buttons.
Buttons must redraw on every keystroke that could add/remove a test
---typing a fresh `ert-deftest' should grow a ▶ without requiring a
save first--- but redrawing on every command is wasteful for a large
buffer.  An idle timer is the same tradeoff `eldoc'/`flycheck' already
make in this config."
  :type 'number
  :group 'elisp-ide)

(defvar-local elisp-ide--refresh-timer nil
  "The buffer-local idle timer driving `elisp-ide--place-buttons'.")

(defun elisp-ide--schedule-refresh (&rest _)
  "Redraw play buttons after `elisp-ide-refresh-idle-delay' idle seconds.
Reschedules on every call rather than letting several timers pile up,
so a burst of keystrokes collapses into a single redraw once typing
pauses.  Takes/ignores `after-change-functions' arguments (BEG END
LEN) so it can be hooked there directly."
  (when elisp-ide--refresh-timer
    (cancel-timer elisp-ide--refresh-timer))
  (let ((buffer (current-buffer)))
    (setq elisp-ide--refresh-timer
          (run-with-idle-timer
           elisp-ide-refresh-idle-delay nil
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (elisp-ide--place-buttons))))))))

;;;###autoload
(define-minor-mode elisp-ide-mode
  "Minor mode adding clickable ▶ run-buttons in the margin beside ERT tests.

Buttons appear next to every recognized test (an `ert-deftest' form, or
anything that macroexpands to one) and at the top of the file (runs
every test in the buffer).  Refreshes on save and ---so a freshly-typed
test gets its button without saving first--- after
`elisp-ide-refresh-idle-delay' seconds of idle time.

The \"Screenshot\" segment of the usages/history annotation appears
automatically whenever `elisp-ide--screencapture-available-p' is true
(macOS with `screencapture' on PATH) ---no install step, since it is
built entirely from stock Emacs (`posframe', already a dependency) and
stock macOS tooling, never a third-party package."
  :lighter " ▶Elisp"
  :group 'elisp-ide
  (if elisp-ide-mode
      (progn
        (set-window-margins (selected-window) (1+ (or (car (window-margins)) 0)))
        (setq left-margin-width (max 2 (or left-margin-width 0)))
        (set-window-buffer (selected-window) (current-buffer))
        (elisp-ide--place-buttons)
        (add-hook 'after-save-hook #'elisp-ide--place-buttons nil t)
        (add-hook 'after-change-functions #'elisp-ide--schedule-refresh nil t))
    (elisp-ide--clear-buttons)
    (when elisp-ide--refresh-timer
      (cancel-timer elisp-ide--refresh-timer)
      (setq elisp-ide--refresh-timer nil))
    (remove-hook 'after-save-hook #'elisp-ide--place-buttons t)
    (remove-hook 'after-change-functions #'elisp-ide--schedule-refresh t)))

;;;###autoload
(defun elisp-ide-maybe-enable ()
  "Enable `elisp-ide-mode' in Emacs Lisp test buffers.
Targets files matching the `*-test.el'/`*-tests.el'/`tests.el'
convention already used in this config (`init-test.el') and its
sibling packages (e.g. `org-special-block-extras/tests.el')."
  (when (and buffer-file-name
             (string-match-p "\\(?:-tests?\\.el\\|/tests\\.el\\)\\'" buffer-file-name))
    (elisp-ide-mode 1)))

(add-hook 'emacs-lisp-mode-hook #'elisp-ide-maybe-enable)

;;; ---------------------------------------------------------------------------
;;; "N usages" overlays ---on demand, via xref (SLOW: see commentary below)
;;; ---------------------------------------------------------------------------
;;
;; IntelliJ pre-builds a project-wide symbol index, so its inline
;; "[N usages]" annotation is instant for every method, all the time.
;; Emacs Lisp has no such index: `elisp-mode's xref backend
;; (`elisp--xref-backend') answers "find references" by literally
;; grepping the project directory (and, if you're not careful about
;; scope, unrelated trees too) for the symbol's name, then filtering
;; matches. Measured on this very machine: a single symbol search
;; across `~/.emacs.d' took **3+ seconds** and still surfaced textual
;; hits (e.g. docstring/comment mentions), not a precise call-graph.
;;
;; That cost is why this feature is STRICTLY ON-DEMAND, never
;; auto-computed:
;;
;;   - It is NOT wired into `elisp-ide--place-buttons' or any
;;     idle/after-save hook the way test play-buttons are. Test
;;     detection is a cheap in-buffer sexp scan; usage-counting is an
;;     expensive project-wide search. Auto-running it for every
;;     top-level `defun' on file open or on every keystroke would make
;;     opening a file take tens of seconds for a file with a few dozen
;;     functions.
;;   - Each invocation of `elisp-ide-show-usages' computes exactly ONE
;;     symbol's count, asynchronously (`elisp-ide--count-usages-async'),
;;     so Emacs never blocks while the grep runs.
;;   - There is no bulk "compute usages for the whole file" command for
;;     the same reason ---if you want that, invoke
;;     `elisp-ide-show-usages' on each definition you actually care
;;     about, paying the cost only where you asked for it.
;;
;; Scope: project-wide (via `project-current', mirroring `xref's own
;; default and IntelliJ's project-wide count) rather than
;; current-buffer-only, since a single-file scope would silently miss
;; every cross-file caller and undersell the real usage count. Outside
;; a recognized project, falls back to the buffer's directory.
;;
;; Why no caching, and why no real index (yet): IntelliJ's trick is
;; INDEXING ---pay a slow cost once, up front, then answer every later
;; "N usages" query from that index in milliseconds. We deliberately
;; don't do that here. A real index would mean walking every `.el'
;; file under the project root, regexp-scanning each for call-sites,
;; and keeping a symbol -> locations hash table alive for the
;; session ---invalidated per-file on save, rebuilt incrementally. That
;; is a genuine feature in its own right (cache invalidation,
;; incremental rebuilds, memory tradeoffs) and deserves its own
;; design, not a bolt-on here. Even the smaller halfway-house ---caching
;; just the LAST computed count per symbol so a second click on the
;; same definition is instant--- was deliberately left out for the same
;; reason: a cached count can go stale the moment ANY file in the
;; project changes a call-site, and silently showing a stale number is
;; worse than the honest "recomputing..." message we show today. So:
;; every click recomputes fresh, on purpose, until indexing is
;; designed properly.

(declare-function project-root "project")

(defun elisp-ide--usages-search-root ()
  "Return the directory `elisp-ide-show-usages' should search under.
Prefers the current `project.el' project root (mirroring `xref's own
default and IntelliJ's project-wide scope); falls back to the buffer's
directory outside a recognized project."
  (if-let* ((project (project-current)))
      (project-root project)
    default-directory))

(defun elisp-ide--find-usages-async (symbol-name callback)
  "Asynchronously find project-wide usages of SYMBOL-NAME.
Calls CALLBACK with a list of (FILE LINE SUMMARY) once the
(slow ---see the commentary above this section) `xref' search
completes.  Runs in a subprocess via `xref-references-in-directory'
from a throwaway Emacs batch process scoped to
`elisp-ide--usages-search-root', so the live session never blocks
while the grep runs.  The definition's own line is excluded from the
result ---IntelliJ's \"N usages\" counts call sites, not the
declaration.

Calls `xref-references-in-directory' directly rather than the generic
`xref-backend-references' ---the latter's default method calls
`(project-current t)', whose second arg means \"prompt to create a
project if none is found\"; in a `--batch' subprocess with no TTY that
prompt hangs forever."
  (let* ((root (elisp-ide--usages-search-root))
         (script
          (format "%S"
                   `(progn
                      (require 'xref)
                      (let* ((default-directory ,root)
                             (xrefs (xref-references-in-directory
                                     ,symbol-name default-directory)))
                        (dolist (x xrefs)
                          (let* ((loc (xref-item-location x))
                                 (file (xref-location-group loc))
                                 (line (xref-location-line loc))
                                 (summary (substring-no-properties
                                           (xref-item-summary x))))
                            ;; Exclude the symbol's own `defun'/`defvar' line:
                            ;; a grep-based search always matches it, but
                            ;; IntelliJ's "usages" excludes the declaration.
                            (unless (string-match-p
                                     ,(format "\\`(def[a-z-]*[ \t]+%s\\_>"
                                              (regexp-quote symbol-name))
                                     summary)
                              (prin1 (list file line summary))
                              (terpri))))))))
         (buffer (generate-new-buffer " *elisp-ide-usages*")))
    (make-process
     :name "elisp-ide-usages"
     :buffer buffer
     :command (list elisp-ide-batch-emacs-command "-Q" "--batch" "--eval" script)
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let ((results (with-current-buffer buffer
                           (goto-char (point-min))
                           (let (forms)
                             (condition-case nil
                                 (while t (push (read (current-buffer)) forms))
                               (end-of-file nil))
                             (nreverse forms)))))
           (kill-buffer buffer)
           (funcall callback results)))))))

(defun elisp-ide--definition-name-at-point ()
  "Return the name the definition at point defines.
See `elisp-ide--definition-heads' for which heads count.
Uses `elisp-ide--enclosing-form-at-depth' (depth-2: also finds e.g. a
`defun' nested one level inside `(with-eval-after-load ...)'), not a
single `beginning-of-defun' jump to the outermost form. Returns nil
when nothing within reach is a recognizable definition, or when
reading/inspecting errors (see `elisp-ide--ert-deftest-name' for why
that can happen on an otherwise-valid buffer)."
  (save-excursion
    (end-of-line)
    (when-let* ((pos (elisp-ide--enclosing-form-at-depth #'elisp-ide--form-definition-name)))
      (goto-char pos)
      (ignore-errors (elisp-ide--form-definition-name (read (current-buffer)))))))

(defun elisp-ide--show-xref-results (name results)
  "Display RESULTS (as returned by `elisp-ide--find-usages-async') via `xref'.
Rebuilds proper `xref-item' objects so the results buffer gets `xref's
usual clickable jump-to-location for free, the same UI `M-?' shows."
  (if (null results)
      (message "elisp-ide: `%s' has no usages" name)
    (xref-show-xrefs
     (lambda ()
       (mapcar (lambda (r)
                 (cl-destructuring-bind (file line summary) r
                   (xref-make summary (xref-make-file-location file line 0))))
               results))
     nil)))

;;;###autoload
(defun elisp-ide-show-usages ()
  "Find and display project-wide usages of the definition at point.

SLOW by nature (see the commentary above this section) ---runs `xref's
project-wide reference search in a background subprocess and opens the
results in the standard `xref' buffer once it completes, rather than
blocking. Invoke this explicitly, per definition; it is never run
automatically. See also the \"Usages\" half of the `[Usages | History]'
button `elisp-ide-mode' places above each definition, which calls this
same search but starts from a click instead of `M-x'."
  (interactive)
  (let ((name (elisp-ide--definition-name-at-point)))
    (unless name
      (user-error "No `defun'/`defmacro'/`defvar' definition at point"))
    (message "elisp-ide: searching for usages of `%s' (project-wide, may take a few seconds)..." name)
    (elisp-ide--find-usages-async
     name
     (lambda (results) (elisp-ide--show-xref-results name results)))))

;;; ---------------------------------------------------------------------------
;;; Eldoc ---showing the docstring at call sites, not just definitions
;;; ---------------------------------------------------------------------------
;;
;; Native elisp eldoc (`elisp-eldoc-funcall') hovers over a DEFINITION
;; show the signature; hovers over a CALL SITE show... also just the
;; signature, never the docstring. This is genuine, deliberate Emacs
;; behavior (confirmed directly: `elisp-eldoc-funcall' calls back with
;; only the arglist string, e.g. "(NAME)", plus `:thing'/`:face' for
;; the function name --- no docstring text anywhere in that call), NOT
;; something `elisp-ide.el' broke. IntelliJ shows both signature and
;; doc at every reference, so we add a second eldoc backend that
;; contributes just the docstring's first line, and switch this
;; buffer's `eldoc-documentation-strategy' to a COMPOSING one
;; (`eldoc-documentation-compose') so our line renders ALONGSIDE the
;; native signature rather than racing/replacing it.

(defun elisp-ide--eldoc-docstring (callback)
  "Eldoc backend contributing the first line of the symbol's docstring.
Meant for `eldoc-documentation-functions', alongside the native
`elisp-eldoc-funcall'/`elisp-eldoc-var-docstring' ---this only adds
what they leave out (the docstring text itself at a CALL site, not
just the signature), so it is deliberately narrow: one line, not the
whole docstring, to stay eldoc-area sized rather than ballooning into
a multi-line popup."
  (when-let* ((sym (car (elisp--fnsym-in-current-sexp)))
              (doc (cond ((fboundp sym) (documentation sym t))
                         ((boundp sym) (documentation-property sym 'variable-documentation t))))
              (first-line (car (split-string doc "\n"))))
    (funcall callback first-line :thing sym :face 'font-lock-function-name-face)))

;;; ---------------------------------------------------------------------------
;;; Diagnostics ---arming flycheck (or flymake) for hover-style feedback
;;; ---------------------------------------------------------------------------
;;
;; There is no jdtls-style language server to start for elisp ---`eldoc'
;; (extended by `elisp-ide--eldoc-docstring' above) and `xref' already
;; give native hovers and jump-to-def.  The closest analogue to jdtls's
;; semantic checks is whatever static-analysis checker is already
;; installed (`flycheck-elsa', `package-lint'); we just need to ensure
;; `flycheck-mode' (or, failing that, the built-in `flymake') is
;; actually turned on, the way `java-ide' auto-arms eglot.  No
;; install-on-demand step: unlike `jdtls', there is no missing-binary
;; problem to solve ---these are just ELPA packages the user already
;; has, or doesn't, and we degrade quietly either way.

(declare-function flycheck-mode "flycheck")

;;;###autoload
(defun elisp-ide-start-checks ()
  "Turn on diagnostics for the current Emacs Lisp buffer.

Prefers `flycheck-mode' (which will pick up `elsa'/`package-lint' if
those checkers happen to be configured) when `flycheck' is available;
otherwise falls back to the built-in `flymake-mode'."
  (interactive)
  (cond
   ((fboundp 'flycheck-mode) (flycheck-mode 1))
   (t (flymake-mode 1))))

;;; ---------------------------------------------------------------------------
;;; Turnkey entry point
;;; ---------------------------------------------------------------------------

;;;###autoload
(defun elisp-ide ()
  "Turnkey IntelliJ-style setup for the current Emacs Lisp buffer.

Arms the margin test-runner (`elisp-ide-mode') and diagnostics
(`elisp-ide-start-checks'), ensures `eldoc-mode' is on for hovers, and
adds `elisp-ide--eldoc-docstring' (composing alongside the native
backend) so call sites show the docstring, not just the signature.
This is the single command to invoke ---no language server, no theme,
no install step: Emacs is already its own server for Emacs Lisp."
  (interactive)
  (unless (derived-mode-p 'emacs-lisp-mode 'lisp-interaction-mode)
    (user-error "`elisp-ide' only applies to Emacs Lisp buffers"))
  (elisp-ide-mode 1)
  (elisp-ide-start-checks)
  (add-hook 'eldoc-documentation-functions #'elisp-ide--eldoc-docstring nil t)
  (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose)
  (eldoc-mode 1))

(provide 'elisp-ide)
;;; elisp-ide.el ends here
