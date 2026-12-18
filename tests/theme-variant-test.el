;;; theme-variant-test.el --- Tests for the Kanagawa variant switch -*- lexical-binding: t; -*-

;; The configuration follows the system appearance with Kanagawa: Wave (the
;; dark variant) and Lotus (the light one).
;;
;; kanagawa-themes ships one theme per variant (`kanagawa-wave',
;; `kanagawa-lotus').  So the switch runs `load-theme' on the theme for the
;; appearance, preceded by `disable-theme' on every currently enabled theme:
;; `load-theme' stacks rather than replaces, and a lingering theme would leave
;; faces Kanagawa does not specify showing through with the wrong colours.
;;
;; `my/theme-for-appearance' is the pure appearance -> theme map the whole
;; switch is built on; `my/apply-theme-for-appearance' is the effectful part
;; that loads it and repairs the faces `load-theme' re-specs, including
;; flattening the mode-line back to `default''s background with a top rule
;; (`my/apply-modeline-face').  `my/kanagawa-color' reads a palette role from
;; the enabled variant for the face helpers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'config-test-helper (expand-file-name "config-test-helper.el"
                                               (file-name-directory
                                                (or load-file-name buffer-file-name))))

(defvar kanagawa-themes-wave-colors)
(defvar kanagawa-themes-lotus-colors)

(defmacro theme-variant-test--with-stubbed-helpers (bindings &rest body)
  "Run BODY with every face-repair helper stubbed to `ignore'.
BINDINGS are extra `cl-letf' bindings that take precedence over the stubs."
  (declare (indent 1))
  `(cl-letf* (((symbol-function 'my/apply-diff-hl-faces) #'ignore)
              ((symbol-function 'my/apply-fringe-face) #'ignore)
              ((symbol-function 'my/apply-font-faces) #'ignore)
              ((symbol-function 'my/apply-modeline-face) #'ignore)
              ((symbol-function 'my/apply-centaur-tabs-faces) #'ignore)
              ((symbol-function 'my/apply-tab-bar-faces) #'ignore)
              ((symbol-function 'my/kanagawa-fix-org-hide) #'ignore)
              ((symbol-function 'enable-theme) #'ignore)
              ,@bindings)
     ,@body))

(ert-deftest theme-variant/light-is-lotus ()
  "A light appearance selects the Lotus theme."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  ;; Act
  (let ((theme (my/theme-for-appearance 'light)))
    ;; Assert
    (should (eq theme 'kanagawa-lotus))))

(ert-deftest theme-variant/dark-is-wave ()
  "A dark appearance selects the Wave theme."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  ;; Act
  (let ((theme (my/theme-for-appearance 'dark)))
    ;; Assert
    (should (eq theme 'kanagawa-wave))))

(ert-deftest theme-variant/unknown-defaults-to-wave ()
  "Anything other than `light' falls back to the dark Wave theme.
The no-detection path in the auto-dark block relies on this."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  ;; Act
  (let ((theme (my/theme-for-appearance nil)))
    ;; Assert
    (should (eq theme 'kanagawa-wave))))

(ert-deftest theme-variant/apply-disables-enabled-themes-and-loads-the-variant ()
  "The switch disables every enabled theme, then loads the appearance's theme."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  (cfg-test-load-defun 'my/apply-theme-for-appearance)
  (let (disabled loaded)
    (theme-variant-test--with-stubbed-helpers
        (((symbol-function 'disable-theme)
          (lambda (theme) (push theme disabled)))
         ((symbol-function 'load-theme)
          (lambda (theme &rest _) (push theme loaded)))
         ((symbol-value 'custom-enabled-themes) '(kanagawa-lotus)))
      ;; Act
      (my/apply-theme-for-appearance 'dark)
      ;; Assert
      (should (equal disabled '(kanagawa-lotus)))
      (should (equal loaded '(kanagawa-wave))))))

(ert-deftest theme-variant/apply-loads-lotus-for-light ()
  "A light appearance loads `kanagawa-lotus' without a confirmation prompt."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  (cfg-test-load-defun 'my/apply-theme-for-appearance)
  (let (load-args)
    (theme-variant-test--with-stubbed-helpers
        (((symbol-function 'disable-theme) #'ignore)
         ((symbol-function 'load-theme)
          (lambda (&rest args) (setq load-args args)))
         ((symbol-value 'custom-enabled-themes) nil))
      ;; Act
      (my/apply-theme-for-appearance 'light)
      ;; Assert
      (should (equal load-args '(kanagawa-lotus t t))))))

(ert-deftest theme-variant/apply-repairs-org-hide-before-enabling ()
  "The switch loads the theme without enabling it, repairs `org-hide', then
enables it.  Enabling first would hit the `org-hide'/`org-indent' cycle."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  (cfg-test-load-defun 'my/apply-theme-for-appearance)
  (let (steps)
    (theme-variant-test--with-stubbed-helpers
        (((symbol-function 'disable-theme) #'ignore)
         ((symbol-function 'load-theme)
          (lambda (theme &rest _) (push (list 'load theme) steps)))
         ((symbol-function 'my/kanagawa-fix-org-hide)
          (lambda (theme) (push (list 'fix theme) steps)))
         ((symbol-function 'enable-theme)
          (lambda (theme) (push (list 'enable theme) steps)))
         ((symbol-value 'custom-enabled-themes) nil))
      ;; Act
      (my/apply-theme-for-appearance 'dark)
      ;; Assert
      (should (equal (nreverse steps)
                     '((load kanagawa-wave)
                       (fix kanagawa-wave)
                       (enable kanagawa-wave)))))))

(ert-deftest theme-variant/fix-org-hide-copies-the-org-indent-spec ()
  "`org-hide' gets the theme's own `org-indent' spec instead of inheriting it."
  ;; Arrange
  (cfg-test-load-defun 'my/kanagawa-fix-org-hide)
  (let ((theme (make-symbol "test-theme"))
        (indent-spec '((t (:foreground "#1F1F28" :background "#1F1F28")))))
    (put theme 'theme-settings
         (list (list 'theme-face 'org-hide theme '((t (:inherit org-indent))))
               (list 'theme-face 'org-indent theme indent-spec)
               (list 'theme-face 'org-done theme '((t (:foreground "#ffffff"))))))
    ;; Act
    (my/kanagawa-fix-org-hide theme)
    ;; Assert
    (let* ((settings (get theme 'theme-settings))
           (spec-of (lambda (face) (nth 2 (assq face (mapcar #'cdr settings))))))
      (should (= (length settings) 3))
      (should (equal (funcall spec-of 'org-hide) indent-spec))
      (should (equal (funcall spec-of 'org-done)
                     '((t (:foreground "#ffffff"))))))))

(ert-deftest theme-variant/fix-org-hide-is-a-no-op-without-org-indent ()
  "A theme that does not specify `org-indent' keeps its `org-hide' spec."
  ;; Arrange
  (cfg-test-load-defun 'my/kanagawa-fix-org-hide)
  (let ((theme (make-symbol "test-theme"))
        (hide-spec '((t (:foreground "#000000")))))
    (put theme 'theme-settings
         (list (list 'theme-face 'org-hide theme hide-spec)))
    ;; Act
    (my/kanagawa-fix-org-hide theme)
    ;; Assert
    (should (equal (get theme 'theme-settings)
                   (list (list 'theme-face 'org-hide theme hide-spec))))))

(ert-deftest theme-variant/real-themes-load-without-an-org-hide-cycle ()
  "Both real variants enable, and a new frame's `org-hide' recalculates,
without the inheritance-cycle error.  A new frame recalculates `org-hide'
while `org-indent' still has org-indent.el's `(:inherit org-hide)' spec;
that is the state Corfu's popup frame hit.  Skipped when kanagawa-themes is
not on the `load-path' (the unit-test `emacs-nox')."
  ;; Arrange
  (skip-unless (require 'kanagawa-themes nil t))
  (require 'org-indent)
  (cfg-test-load-defun 'my/kanagawa-fix-org-hide)
  (let ((custom-theme-load-path
         (cons (file-name-directory (locate-library "kanagawa-themes"))
               custom-theme-load-path))
        (frame (selected-frame))
        (enabled custom-enabled-themes))
    (unwind-protect
        (dolist (theme '(kanagawa-wave kanagawa-lotus))
          (mapc #'disable-theme custom-enabled-themes)
          ;; Act
          (load-theme theme t t)
          (my/kanagawa-fix-org-hide theme)
          (enable-theme theme)
          (face-spec-reset-face 'org-hide frame)
          (face-spec-set-2 'org-indent frame '(:inherit org-hide))
          (face-spec-recalc 'org-hide frame)
          ;; Assert
          (should (eq (face-attribute 'org-hide :inherit frame) 'unspecified))
          (should (equal (face-attribute 'org-hide :foreground frame)
                         (face-attribute 'default :background frame))))
      (mapc #'disable-theme custom-enabled-themes)
      (mapc #'enable-theme (reverse enabled)))))

(ert-deftest theme-variant/apply-repairs-the-themed-faces ()
  "Loading a variant re-applies the diff-hl, fringe, font, mode-line,
centaur-tabs and tab-bar faces.  `load-theme' re-specs `default', the diff-hl
faces, the fringe, the mode-line and both selected tabs, so every helper must
run on each switch."
  ;; Arrange
  (cfg-test-load-defun 'my/theme-for-appearance)
  (cfg-test-load-defun 'my/apply-theme-for-appearance)
  (let (calls)
    (theme-variant-test--with-stubbed-helpers
        (((symbol-function 'disable-theme) #'ignore)
         ((symbol-function 'load-theme) #'ignore)
         ((symbol-value 'custom-enabled-themes) nil)
         ((symbol-function 'my/apply-diff-hl-faces)
          (lambda () (push 'diff-hl calls)))
         ((symbol-function 'my/apply-fringe-face)
          (lambda () (push 'fringe calls)))
         ((symbol-function 'my/apply-font-faces)
          (lambda () (push 'fonts calls)))
         ((symbol-function 'my/apply-modeline-face)
          (lambda () (push 'modeline calls)))
         ((symbol-function 'my/apply-centaur-tabs-faces)
          (lambda () (push 'centaur-tabs calls)))
         ((symbol-function 'my/apply-tab-bar-faces)
          (lambda () (push 'tab-bar calls))))
      ;; Act
      (my/apply-theme-for-appearance 'dark)
      ;; Assert
      (dolist (helper '(diff-hl fringe fonts modeline centaur-tabs tab-bar))
        (should (memq helper calls))))))

(ert-deftest theme-variant/kanagawa-color-reads-the-lotus-palette ()
  "With `kanagawa-lotus' enabled, roles resolve from the Lotus palette."
  ;; Arrange
  (cfg-test-load-defun 'my/kanagawa-color)
  (let ((kanagawa-themes-wave-colors '((fg "#wave-fg")))
        (kanagawa-themes-lotus-colors '((fg "#lotus-fg")))
        (custom-enabled-themes '(kanagawa-lotus)))
    ;; Act
    (let ((color (my/kanagawa-color 'fg)))
      ;; Assert
      (should (equal color "#lotus-fg")))))

(ert-deftest theme-variant/kanagawa-color-defaults-to-the-wave-palette ()
  "Without `kanagawa-lotus' enabled, roles resolve from the Wave palette.
This matches `my/theme-for-appearance', which falls back to Wave."
  ;; Arrange
  (cfg-test-load-defun 'my/kanagawa-color)
  (let ((kanagawa-themes-wave-colors '((fg "#wave-fg")))
        (kanagawa-themes-lotus-colors '((fg "#lotus-fg")))
        (custom-enabled-themes nil))
    ;; Act
    (let ((color (my/kanagawa-color 'fg)))
      ;; Assert
      (should (equal color "#wave-fg")))))

(ert-deftest theme-variant/kanagawa-color-roles-exist-in-the-package ()
  "Every role the config asks `my/kanagawa-color' for exists in both palettes.
A misspelt role returns nil, and the face silently loses its colour.  Skipped
when kanagawa-themes is not on the `load-path' (the unit-test `emacs-nox')."
  ;; Arrange
  (skip-unless (require 'kanagawa-themes nil t))
  (cfg-test-load-defun 'my/kanagawa-color)
  (let (roles missing)
    (dolist (form (cfg-test-read-forms))
      (dolist (call (cfg-test-find-all form 'my/kanagawa-color))
        (let ((arg (nth 1 call)))
          (when (eq (car-safe arg) 'quote)
            (cl-pushnew (cadr arg) roles)))))
    ;; Act
    (dolist (theme '(kanagawa-wave kanagawa-lotus))
      (let ((custom-enabled-themes (list theme)))
        (dolist (role roles)
          (unless (stringp (my/kanagawa-color role))
            (push (cons theme role) missing)))))
    ;; Assert
    (should roles)
    (should (null missing))))

(ert-deftest theme-variant/modeline-face-matches-default-background ()
  "The mode-line faces get `default''s background, no box, and a keyword overline.
The `bar' faces blend into that background instead of losing the segment
outright, and the cached bar images are refreshed so the colour actually
changes visibly."
  ;; Arrange
  (cfg-test-load-defun 'my/apply-modeline-face)
  (let (calls refreshed)
    (cl-letf (((symbol-function 'face-attribute)
               (lambda (face attr &rest _)
                 (cond ((and (eq face 'default) (eq attr :background)) "#123456")
                       (t nil))))
              ((symbol-function 'my/kanagawa-color)
               (lambda (role)
                 (should (symbolp role))
                 (when (eq role 'syn-keyword) "#957FB8")))
              ((symbol-function 'facep) (lambda (_face) t))
              ((symbol-function 'doom-modeline-refresh-bars)
               (lambda () (setq refreshed t)))
              ((symbol-function 'set-face-attribute)
               (lambda (face _frame &rest plist) (push (cons face plist) calls))))
      ;; Act
      (my/apply-modeline-face)
      ;; Assert
      (dolist (face '(mode-line mode-line-active mode-line-inactive))
        (let ((plist (cdr (assq face calls))))
          (should (equal (plist-get plist :background) "#123456"))
          (should (null (plist-get plist :box)))
          (should (equal (plist-get plist :overline) "#957FB8"))))
      (dolist (face '(doom-modeline-bar doom-modeline-bar-inactive))
        (let ((plist (cdr (assq face calls))))
          (should (equal (plist-get plist :background) "#123456"))))
      (should refreshed))))

(ert-deftest theme-variant/package-is-in-the-closure ()
  "flake.nix ships `kanagawa-themes' and no other theme package.
Both variants come from the one package, which also holds the palettes
`my/kanagawa-color' reads."
  ;; Arrange / Act
  (let ((packages (cfg-test-nix-list "dotemacsPackageList")))
    ;; Assert
    (should (member "kanagawa-themes" packages))
    (dolist (stale '("catppuccin-theme" "doom-themes" "modus-themes" "tokyo-night"))
      (should-not (member stale packages)))))

(ert-deftest theme-variant/no-stale-theme-symbols-remain ()
  "No symbol from a previous theme package survives in the tangled config.
Prose that mentions them does not reach config.el; this checks the code,
which would otherwise call now-void functions the moment the package leaves
the closure."
  ;; Arrange / Act
  (let ((code (prin1-to-string (cfg-test-read-forms)))
        offenders)
    (dolist (symbol '("catppuccin-color" "catppuccin-flavor" "catppuccin-theme"
                      "doom-color" "doom-themes-" "doom-dracula"
                      "doom-solarized-light" "my/apply-gnus-group-news-low-fix"
                      "tokyo-night-get-color" "tokyo-night-flat-mode-line"
                      "my/tokyo-night-variant-for" "my/apply-tokyo-night-variant"
                      "modus-themes-load-theme" "modus-themes-get-color-value"
                      "my/modus-variant-for" "my/apply-modus-variant"))
      (when (string-match-p (regexp-quote symbol) code) (push symbol offenders)))
    ;; Assert
    (should (null offenders))))

(ert-deftest theme-variant/no-other-theme-is-loaded ()
  "Every literal `load-theme' call names a Kanagawa Wave or Lotus theme.
A second theme loaded via plain `load-theme' would show through wherever
Kanagawa leaves a face unspecified."
  ;; Arrange / Act
  (let (offenders)
    (dolist (form (cfg-test-read-forms))
      (dolist (call (cfg-test-find-all form 'load-theme))
        (let ((arg (nth 1 call)))
          ;; Only literal `(load-theme 'foo ...)' calls can be judged here.
          (when (and (eq (car-safe arg) 'quote)
                     (not (memq (cadr arg) '(kanagawa-wave kanagawa-lotus))))
            (push (cadr arg) offenders)))))
    ;; Assert
    (should (null offenders))))

(ert-deftest theme-variant/auto-dark-loads-after-kanagawa ()
  "`use-package auto-dark' waits for `kanagawa-themes'.
Its `:config' calls `my/apply-theme-for-appearance', which is defined in the
`kanagawa-themes' block and calls `my/kanagawa-color'."
  ;; Arrange / Act
  (let (form)
    (dolist (f (cfg-test-read-forms))
      (dolist (up (cfg-test-find-all f 'use-package))
        (when (eq (nth 1 up) 'auto-dark) (setq form up))))
    ;; Assert
    (should form)
    (should (eq (cadr (memq :after form)) 'kanagawa-themes))))

(provide 'theme-variant-test)
;;; theme-variant-test.el ends here
