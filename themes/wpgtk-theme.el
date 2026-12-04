;;; wpgtk-theme.el ---  Dynamic color theme, specially made for wpgtk -*- lexical-binding: t; -*-

;; based on: <https://github.com/warreq/xres-theme>
;;
;; Version: 0.1
;; Keywords: color, theme
;; Package-Requires: ((emacs "24"))

;; Initially with the help of emacs-theme-generator, <https://github.com/mswift42/theme-creator>.
;; Modified directly from Nasser Alshammari's spacemacs theme

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.

;; This file is not part of Emacs.

;;; Code:

(require 'cl-lib)

(defgroup wpgtk-theme nil
  "Xres-theme options."
  :group 'faces)

(defcustom wpgtk-theme-comment-bg nil
  "Use a background for comment lines."
  :type 'boolean
  :group 'wpgtk-theme)

(defcustom wpgtk-theme-org-height t
  "Use varying text heights for org headings."
  :type 'boolean
  :group 'wpgtk-theme)

(defun ui-or-true-color ()
  (or (display-graphic-p)
	  (> (tty-display-color-cells) 256)))

(defun get-hex-or-term (n)
  "Gets N hex or a term color depending on whether we're using an GUI or not."
  (cond ((eq n 0)  (if (ui-or-true-color) "#0c0a09"  "black"))
        ((eq n 1)  (if (ui-or-true-color) "#906E65"  "red"))
        ((eq n 2)  (if (ui-or-true-color) "#9D867E"  "green"))
        ((eq n 3)  (if (ui-or-true-color) "#767684"  "yellow"))
        ((eq n 4)  (if (ui-or-true-color) "#938E93"  "blue"))
        ((eq n 5)  (if (ui-or-true-color) "#A89996"  "magenta"))
        ((eq n 6)  (if (ui-or-true-color) "#B1A39F"  "cyan"))
        ((eq n 7)  (if (ui-or-true-color) "#c2c1c1"  "white"))
        ((eq n 8)  (if (ui-or-true-color) "#28211e"  "brightblack"))
        ((eq n 9)  (if (ui-or-true-color) "#cb8573"  "brightred"))
        ((eq n 10) (if (ui-or-true-color) "#dea591" "brightgreen"))
        ((eq n 11) (if (ui-or-true-color) "#8989bb" "brightyellow"))
        ((eq n 12) (if (ui-or-true-color) "#d1a5d1" "brightblue"))
        ((eq n 13) (if (ui-or-true-color) "#eeb9ae" "brightmagenta"))
        ((eq n 14) (if (ui-or-true-color) "#fbc7b8" "brightcyan"))
        ((eq n 15) (if (ui-or-true-color) "#fefcfc" "brightwhite"))
		((eq n 16) (if (ui-or-true-color) "#a784a7" "brightcyan"))
		((eq n 17) (if (ui-or-true-color) "#725a72" "cyan"))))

(defun wpgtk-theme--hex-p (color)
  "Return non-nil when COLOR looks like a #RRGGBB string."
  (and (= (length color) 7)
       (string-prefix-p "#" color)
       (string-to-number (substring color 1) 16)))

(defun wpgtk-theme--channels (color)
  "Return the red, green and blue values of the #RRGGBB string COLOR."
  (mapcar (lambda (start)
            (string-to-number (substring color start (+ start 2)) 16))
          '(1 3 5)))

(cl-defun wpgtk-theme--tint (base tint ratio &key (fallback nil fallback-p))
  "Tint BASE with TINT by RATIO (0-1), where 0 is BASE and 1 is TINT.
When either color is not #RRGGBB the tint can't be computed, so return
:fallback.  It is required, and may be nil to mean \"no color\"."
  (unless fallback-p
    (error "wpgtk-theme--tint: :fallback is required"))
  (if (and (wpgtk-theme--hex-p base) (wpgtk-theme--hex-p tint))
      (apply #'format "#%02x%02x%02x"
             (cl-mapcar (lambda (b tn)
                          (round (+ (* (- 1 ratio) b) (* ratio tn))))
                        (wpgtk-theme--channels base)
                        (wpgtk-theme--channels tint)))
    fallback))

(defun create-wpgtk-theme (variant theme-name)
  (let* ((class '((class color) (min-colors 16)))
         ;; The 16 ANSI colors, named like the terminal colors.  Everything
         ;; below derives from these, so there are no duplicate aliases.
         (black           (get-hex-or-term 0))
         (red             (get-hex-or-term 1))
         (green           (get-hex-or-term 2))
         (yellow          (get-hex-or-term 3))
         (blue            (get-hex-or-term 4))
         (magenta         (get-hex-or-term 5))
         (cyan            (get-hex-or-term 6))
         (white           (get-hex-or-term 7))
         (brightblack     (get-hex-or-term 8))
         (brightred       (get-hex-or-term 9))
         (brightgreen     (get-hex-or-term 10))
         (brightyellow    (get-hex-or-term 11))
         (brightblue      (get-hex-or-term 12))
         (brightmagenta   (get-hex-or-term 13))
         (brightcyan      (get-hex-or-term 14))
         (brightwhite     (get-hex-or-term 15))
         (base            brightwhite)
         (cursor          white)
         (bg1             black)
         (bg2             brightblack)
         (bg3             (wpgtk-theme--tint brightblack black 0.40 :fallback brightblack))
         (bg4             (wpgtk-theme--tint brightblack black 0.30 :fallback brightblack))
         (key1            brightcyan)
         (key2            brightcyan)
         (builtin         brightmagenta)
         (keyword         brightblue)
         (const           brightcyan)
         (comment         yellow)
         (comment-bg      black)
         (func            brightmagenta)
         (str             brightyellow)
         (type            brightcyan)
         (comp            brightmagenta)
         (var             brightgreen)
         (err             brightred)
         (war             brightyellow)
         (inf             brightyellow)
         (suc             brightgreen)
         (active1         (get-hex-or-term 16))
         (active2         (get-hex-or-term 17))
         (inactive        brightblack)
         (diff-add-bg     (wpgtk-theme--tint brightgreen black 0.78 :fallback nil))
         (diff-add-hl     (wpgtk-theme--tint brightgreen black 0.68 :fallback nil))
         (diff-add-refine (wpgtk-theme--tint brightgreen black 0.5 :fallback brightgreen))
         (diff-del-bg     (wpgtk-theme--tint brightred black 0.78 :fallback nil))
         (diff-del-hl     (wpgtk-theme--tint brightred black 0.68 :fallback nil))
         (diff-del-refine (wpgtk-theme--tint brightred black 0.5 :fallback brightred))
         (diff-chg-bg     (wpgtk-theme--tint brightyellow black 0.78 :fallback nil))
         (diff-chg-refine (wpgtk-theme--tint brightyellow black 0.5 :fallback brightyellow))
         (m-line-brdr     brightblack)
         (org-block-bg    brightblack)
         (org-h1-bg       brightblack)
         (org-h2-bg       black)
         (org-h3-bg       black)
         (org-h4-bg       black)
         (highlight       brightcyan))

    (custom-theme-set-faces
     theme-name

;;;;; basics
     `(cursor ((,class (:background ,cursor))))
     `(default ((,class (:background ,bg1 :foreground ,base))))
     `(default-italic ((,class (:italic t))))
     `(error ((,class (:foreground ,err))))
     `(eval-sexp-fu-flash ((,class (:background ,suc :foreground ,bg1))))
     `(eval-sexp-fu-flash-error ((,class (:background ,err :foreground ,bg1))))
     `(font-lock-builtin-face ((,class (:foreground ,builtin))))
     `(font-lock-comment-face ((,class (:foreground ,comment :italic t))))
     `(font-lock-constant-face ((,class (:foreground ,const))))
     `(font-lock-doc-face ((,class (:foreground ,comment))))
     `(font-lock-function-name-face ((,class (:foreground ,func :bold t))))
     `(font-lock-keyword-face ((,class (:bold ,class :foreground ,keyword))))
     `(font-lock-negation-char-face ((,class (:foreground ,const))))
     `(font-lock-preprocessor-face ((,class (:foreground ,func))))
     `(font-lock-reference-face ((,class (:foreground ,const))))
     `(font-lock-string-face ((,class (:foreground ,str))))
     `(font-lock-type-face ((,class (:foreground ,type :bold t))))
     `(font-lock-variable-name-face ((,class (:foreground ,var))))
     `(font-lock-warning-face ((,class (:foreground ,war :background ,bg1))))
     `(fringe ((,class (:background ,bg2 :foreground ,base))))
     `(highlight ((,class (:foreground ,base :background ,bg3))))
	 `(highlight-indentation-face ((,class (:background ,bg2))))
     `(hl-line ((,class (:background ,bg2))))
     `(isearch ((,class (:bold t :foreground ,bg1 :background ,inf))))
     `(lazy-highlight ((,class (:background ,bg2))))
     `(link ((,class (:foreground ,comment :underline t))))
     `(link-visited ((,class (:foreground ,comp :underline t))))
     `(match ((,class (:background ,bg1 :foreground ,inf :weight bold))))
     `(minibuffer-prompt ((,class (:bold t :foreground ,keyword))))
     `(page-break-lines ((,class (:foreground ,active2))))
     `(region ((,class (:background ,highlight :foreground ,bg1))))
     `(secondary-selection ((,class (:background ,bg3))))
     `(show-paren-match ((,class (:background ,active2))))
     `(success ((,class (:foreground ,suc))))
     `(vertical-border ((,class (:foreground ,bg1 :background, bg2))))
     `(warning ((,class (:foreground ,war ))))

;;;;; anzu-mode
     `(anzu-mode-line ((,class (:foreground ,brightyellow :weight bold))))

;;;;; company
     `(company-echo-common ((,class (:background ,base :foreground ,bg1))))
     `(company-preview ((,class (:background ,bg1 :foreground ,key1))))
     `(company-preview-common ((,class (:background ,bg2 :foreground ,keyword))))
     `(company-preview-search ((,class (:background ,bg2 :foreground ,brightgreen))))
     `(company-scrollbar-bg ((,class (:background ,bg2))))
     `(company-scrollbar-fg ((,class (:background ,comp))))
     `(company-template-field ((,class (:inherit region))))
     `(company-tooltip ((,class (:background ,bg2 :foreground ,base))))
     `(company-tooltip-annotation ((,class (:background ,bg2 :foreground ,brightcyan))))
     `(company-tooltip-common ((,class (:background ,active2 :foreground ,bg1))))
     `(company-tooltip-common-selection ((,class (:foreground ,bg1))))
     `(company-tooltip-mouse ((,class (:inherit highlight))))
     `(company-tooltip-search ((,class (:inherit match))))
     `(company-tooltip-selection ((,class (:background ,active1 :foreground, bg1))))

;;;;; diff
     `(diff-added             ((,class :background ,diff-add-bg :foreground ,brightgreen)))
     `(diff-changed           ((,class :background ,diff-chg-bg :foreground ,inf)))
     `(diff-indicator-added   ((,class :background ,diff-add-bg :foreground ,brightgreen)))
     `(diff-indicator-changed ((,class :background ,diff-chg-bg :foreground ,inf)))
     `(diff-indicator-removed ((,class :background ,diff-del-bg :foreground ,brightred)))
     `(diff-refine-added      ((,class :background ,diff-add-refine :foreground ,base)))
     `(diff-refine-changed    ((,class :background ,diff-chg-refine :foreground ,base)))
     `(diff-refine-removed    ((,class :background ,diff-del-refine :foreground ,base)))
     `(diff-removed           ((,class :background ,diff-del-bg :foreground ,brightred)))

;;;;; dired
     `(dired-directory ((,class (:foreground ,key1 :background ,bg1 :weight bold))))
     `(dired-flagged ((,class (:foreground ,brightred))))
     `(dired-header ((,class (:foreground ,comp :weight bold))))
     `(dired-ignored ((,class (:inherit shadow))))
     `(dired-mark ((,class (:foreground ,comp :weight bold))))
     `(dired-marked ((,class (:foreground ,brightmagenta :weight bold))))
     `(dired-perm-write ((,class (:foreground ,base :underline t))))
     `(dired-symlink ((,class (:foreground ,brightcyan :background ,bg1 :weight bold))))
     `(dired-warning ((,class (:foreground ,war))))

;;;;; ediff
     `(ediff-current-diff-A ((,class(:background ,org-h1-bg :foreground ,inf))))
     `(ediff-current-diff-Ancestor ((,class(:background ,org-h2-bg :foreground ,str))))
     `(ediff-current-diff-B ((,class(:background ,org-h4-bg :foreground ,brightyellow))))
     `(ediff-current-diff-C ((,class(:background ,org-h3-bg :foreground ,brightgreen))))
     `(ediff-even-diff-A ((,class(:background ,bg3))))
     `(ediff-even-diff-Ancestor ((,class(:background ,bg3))))
     `(ediff-even-diff-B ((,class(:background ,bg3))))
     `(ediff-even-diff-C ((,class(:background ,bg3))))
     `(ediff-fine-diff-A ((,class(:background unspecified :bold t :underline t))))
     `(ediff-fine-diff-Ancestor ((,class(:background unspecified :bold t :underline t))))
     `(ediff-fine-diff-B ((,class(:background unspecified :bold t :underline t))))
     `(ediff-fine-diff-C ((,class(:background unspecified :bold t :underline t))))
     `(ediff-odd-diff-A ((,class(:background ,bg4))))
     `(ediff-odd-diff-Ancestor ((,class(:background ,bg4))))
     `(ediff-odd-diff-B ((,class(:background ,bg4))))
     `(ediff-odd-diff-C ((,class(:background ,bg4))))

;;;;; ein
     `(ein:cell-input-area((,class (:background ,bg2))))
     `(ein:cell-input-prompt ((,class (:foreground ,(if (eq variant 'dark) suc brightgreen)))))
     `(ein:cell-output-prompt ((,class (:foreground ,err))))
     `(ein:notification-tab-normal ((,class (:foreground ,builtin))))
     `(ein:notification-tab-selected ((,class (:foreground ,(if (eq variant 'dark) suc brightgreen) :bold t))))

;;;;; eldoc
     `(eldoc-highlight-function-argument ((,class (:foreground ,(if (eq variant 'dark) suc brightred) :bold t))))

;;;;; erc
     `(erc-input-face ((,class (:foreground ,func))))
     `(erc-my-nick-face ((,class (:foreground ,key1))))
     `(erc-nick-default-face ((,class (:foreground ,inf))))
     `(erc-nick-prefix-face ((,class (:foreground ,brightyellow))))
     `(erc-notice-face ((,class (:foreground ,str))))
     `(erc-prompt-face ((,class (:foreground ,(if (eq variant 'dark) suc brightgreen) :bold t))))
     `(erc-timestamp-face ((,class (:foreground ,builtin))))

;;;;; eshell
     `(eshell-ls-archive ((,class (:foreground ,brightred :weight bold))))
     `(eshell-ls-backup ((,class (:inherit font-lock-comment-face))))
     `(eshell-ls-clutter ((,class (:inherit font-lock-comment-face))))
     `(eshell-ls-directory ((,class (:foreground ,inf :weight bold))))
     `(eshell-ls-executable ((,class (:foreground ,suc :weight bold))))
     `(eshell-ls-missing ((,class (:inherit font-lock-warning-face))))
     `(eshell-ls-product ((,class (:inherit font-lock-doc-face))))
     `(eshell-ls-special ((,class (:foreground ,brightyellow :weight bold))))
     `(eshell-ls-symlink ((,class (:foreground ,brightcyan :weight bold))))
     `(eshell-ls-unreadable ((,class (:foreground ,base))))
     `(eshell-prompt ((,class (:foreground ,keyword :weight bold))))

;;;;; flycheck/flymake
     `(flycheck-error ((,class (:foreground ,bg1 :background ,err))))
     `(flycheck-error-list-checker-name ((,class (:foreground ,keyword))))
     `(flycheck-fringe-error ((,class (:foreground ,err :weight bold))))
     `(flycheck-fringe-info ((,class (:foreground ,inf :weight bold))))
     `(flycheck-fringe-warning ((,class (:foreground ,war :weight bold))))
     `(flycheck-info ((,class (:foreground ,bg1 :background ,brightyellow :bold t :underline t))))
     `(flycheck-warning ((,class (:foreground ,bg1 :background ,brightmagenta))))
	 `(flymake-warning ((,class (:inherit flycheck-warning))))
	 `(lsp-flycheck-warning-unnecessary-face ((,class (:inherit flycheck-warning))))
	 `(flymake-error ((,class (:inherit flycheck-error))))

;;;;; gptel
     `(gptel-context-highlight-face ((,class (:background ,bg2))))

;;;;; git-gutter-fr
     `(git-gutter-fr:added ((,class (:foreground ,brightgreen :weight bold))))
     `(git-gutter-fr:deleted ((,class (:foreground ,war :weight bold))))
     `(git-gutter-fr:modified ((,class (:foreground ,inf :weight bold))))

;;;;; git-timemachine
     `(git-timemachine-minibuffer-detail-face ((,class (:foreground ,inf :bold t :background ,org-h1-bg))))

;;;;; gnus
     `(gnus-emphasis-highlight-words ((,class (:background ,(if (eq variant 'dark) err suc) :foreground ,(when (eq variant 'light) bg1)))))
     `(gnus-header-content ((,class (:foreground ,keyword))))
     `(gnus-header-from ((,class (:foreground ,var))))
     `(gnus-header-name ((,class (:foreground ,comp))))
     `(gnus-header-subject ((,class (:foreground ,func :bold t))))
     `(gnus-summary-cancelled ((,class (:background ,(if (eq variant 'dark) err suc) :foreground ,bg1))))

;;;;; guide-key
     `(guide-key/highlight-command-face ((,class (:foreground ,base))))
     `(guide-key/key-face ((,class (:foreground ,key1))))
     `(guide-key/prefix-command-face ((,class (:foreground ,key2 :weight bold))))

;;;;; helm
     `(helm-bookmark-directory ((,class (:inherit helm-ff-directory))))
     `(helm-bookmark-file ((,class (:foreground ,base))))
     `(helm-bookmark-gnus ((,class (:foreground ,comp))))
     `(helm-bookmark-info ((,class (:foreground ,comp))))
     `(helm-bookmark-man ((,class (:foreground ,comp))))
     `(helm-bookmark-w3m ((,class (:foreground ,comp))))
     `(helm-buffer-directory ((,class (:foreground ,base :background ,bg1))))
     `(helm-buffer-file ((,class (:foreground ,base :background ,bg1))))
     `(helm-buffer-not-saved ((,class (:foreground ,comp :background ,bg1))))
     `(helm-buffer-process ((,class (:foreground ,builtin :background ,bg1))))
     `(helm-buffer-saved-out ((,class (:foreground ,base :background ,bg1))))
     `(helm-buffer-size ((,class (:foreground ,base :background ,bg1))))
     `(helm-candidate-number ((,class (:background ,bg1 :foreground ,inf :bold t))))
     `(helm-ff-directory ((,class (:foreground ,key1 :background ,bg1 :weight bold))))
     `(helm-ff-dotted-directory ((,class (:foreground ,key1 :background ,bg1 :weight bold))))
     `(helm-ff-executable ((,class (:foreground ,suc :background ,bg1 :weight normal))))
     `(helm-ff-file ((,class (:foreground ,base :background ,bg1 :weight normal))))
     `(helm-ff-invalid-symlink ((,class (:foreground ,brightred :background ,bg1 :weight bold))))
     `(helm-ff-prefix ((,class (:foreground ,bg1 :background ,keyword :weight normal))))
     `(helm-ff-symlink ((,class (:foreground ,brightcyan :background ,bg1 :weight bold))))
     `(helm-grep-cmd-line ((,class (:foreground ,base :background ,bg1))))
     `(helm-grep-file ((,class (:foreground ,base :background ,bg1))))
     `(helm-grep-finish ((,class (:foreground ,base :background ,bg1))))
     `(helm-grep-lineno ((,class (:foreground ,base :background ,bg1))))
     `(helm-grep-match ((,class (:foreground unspecified :background unspecified :inherit helm-match))))
     `(helm-grep-running ((,class (:foreground ,func :background ,bg1))))
     `(helm-header ((,class (:foreground ,base :background ,bg1 :underline unspecified :box unspecified))))
     `(helm-header-line-left-margin ((,class (:foreground ,inf :background unspecified))))
     `(helm-match ((,class (:inherit match))))
     `(helm-match-item ((,class (:inherit match))))
     `(helm-moccur-buffer ((,class (:foreground ,func :background ,bg1))))
     `(helm-selection ((,class (:background ,highlight :foreground, bg1 :extend t))))
     `(helm-selection-line ((,class (:background ,bg2))))
     `(helm-M-x-key ((,class (:foreground ,func))))
     `(helm-separator ((,class (:foreground ,comp :background ,bg1))))
     `(helm-source-header ((,class (:background ,comp :foreground ,bg1 :bold t :extend t))))
     `(helm-time-zone-current ((,class (:foreground ,builtin :background ,bg1))))
     `(helm-time-zone-home ((,class (:foreground ,comp :background ,bg1))))
     `(helm-visible-mark ((,class (:foreground ,bg1 :background ,bg3))))

;;;;; helm-swoop
     `(helm-swoop-target-line-block-face ((,class (:foreground ,base :background ,highlight))))
     `(helm-swoop-target-line-face ((,class (:foreground ,base :background ,highlight))))
     `(helm-swoop-target-word-face ((,class (:foreground ,bg1 :background ,suc))))

;;;;; ivy
     `(ivy-current-match ((,class (:foreground ,bg1 :background ,highlight))))

;;;;; sh
     `(sh-heredoc ((,class (:foreground ,inf))))

;;;;; ido
     `(ido-first-match ((,class (:foreground ,comp :bold t))))
     `(ido-only-match ((,class (:foreground ,(if (eq variant 'dark) suc brightred) :bold t))))
     `(ido-subdir ((,class (:foreground ,key1))))
     `(ido-vertical-match-face ((,class (:foreground ,comp :underline nil))))

;;;;; info
     `(info-header-xref ((,class (:foreground ,func :underline t))))
     `(info-menu ((,class (:foreground ,suc))))
     `(info-node ((,class (:foreground ,func :bold t))))
     `(info-quoted-name ((,class (:foreground ,builtin))))
     `(info-reference-item ((,class (:background nil :underline t :bold t))))
     `(info-string ((,class (:foreground ,str))))
     `(info-title-1 ((,class (:height 1.4 :bold t))))
     `(info-title-2 ((,class (:height 1.3 :bold t))))
     `(info-title-3 ((,class (:height 1.3))))
     `(info-title-4 ((,class (:height 1.2))))

;;;;; linum-mode
     `(linum ((,class (:foreground ,base :background ,bg2))))
     `(nlinum ((,class (:foreground ,base :background ,bg2))))
     `(line-number ((,class (:foreground ,base :background ,bg2))))

;;;;; magit
     `(magit-tag ((,class :background nil :foreground ,brightyellow)))
     `(magit-blame-culprit ((,class :background ,org-h4-bg :foreground ,brightyellow)))
     `(magit-blame-header  ((,class :background ,org-h4-bg :foreground ,brightgreen)))
     `(magit-blame-sha1    ((,class :background ,org-h4-bg :foreground ,func)))
     `(magit-blame-subject ((,class :background ,org-h4-bg :foreground ,brightyellow)))
     `(magit-blame-time    ((,class :background ,org-h4-bg :foreground ,brightgreen)))
     `(magit-blame-name    ((,class :background ,org-h4-bg :foreground ,brightyellow)))
     `(magit-blame-heading ((,class :background ,org-h4-bg :foreground ,brightgreen)))
     `(magit-blame-hash    ((,class :background ,org-h4-bg :foreground ,func)))
     `(magit-blame-summary ((,class :background ,org-h4-bg :foreground ,brightyellow)))
     `(magit-blame-date    ((,class :background ,org-h4-bg :foreground ,brightgreen)))
	 `(magit-branch-local    ((,class :background nil :foreground , func)))
	 `(magit-branch-remote    ((,class :background nil :foreground ,brightgreen)))
	 `(magit-branch ((,class (:foreground ,const :weight bold))))
     `(magit-diff-added             ((,class :background ,diff-add-bg :foreground ,brightgreen)))
     `(magit-diff-added-highlight   ((,class :background ,diff-add-hl :foreground ,brightgreen)))
     `(magit-diff-removed           ((,class :background ,diff-del-bg :foreground ,brightred)))
     `(magit-diff-removed-highlight ((,class :background ,diff-del-hl :foreground ,brightred)))
     `(magit-diff-context ((,class (:background nil :foreground ,base))))
     `(magit-diff-context-highlight ((,class (:background ,bg3 :foreground ,base))))
     `(magit-diff-file-header ((,class (:background nil :foreground ,str))))
     `(magit-diff-hunk-header ((,class (:background nil :foreground ,builtin))))
     `(magit-hash ((,class (:foreground ,base))))
     `(magit-hunk-heading           ((,class (:background ,bg3))))
     `(magit-hunk-heading-highlight ((,class (:background ,bg3))))
     `(magit-diff-hunk-heading           ((,class (:foreground ,brightcyan))))
     `(magit-diff-hunk-heading-highlight ((,class (:background ,bg3 :foreground ,brightcyan))))
     `(magit-item-highlight ((,class :background ,bg2)))
     `(magit-log-author ((,class (:foreground ,base))))
     `(magit-log-head-label-head ((,class (:background ,brightyellow :foreground ,bg1 :bold t))))
     `(magit-log-head-label-local ((,class (:background ,inf :foreground ,bg1 :bold t))))
     `(magit-log-head-label-remote ((,class (:background ,suc :foreground ,bg1 :bold t))))
     `(magit-log-head-label-tags ((,class (:background ,brightmagenta :foreground ,bg1 :bold t))))
     `(magit-log-head-label-wip ((,class (:background ,brightcyan :foreground ,bg1 :bold t))))
     `(magit-log-sha1 ((,class (:foreground ,str))))
     `(magit-process-ng ((,class (:foreground ,war :weight bold))))
     `(magit-process-ok ((,class (:foreground ,func :weight bold))))
     `(magit-section-heading        ((,class (:foreground ,keyword :weight bold))))
     `(magit-section-highlight      ((,class (:background ,bg2))))
     `(magit-section-title ((,class (:background ,bg1 :foreground ,builtin :weight bold))))
     `(magit-header-line ((,class (:background ,brightcyan :foreground ,bg1 :weight bold))))

;;;;; header-line
     `(header-line           ((,class (:foreground ,white :background ,bg1))))
     `(header-line-highlight ((,class (:foreground ,bg1 :background ,brightcyan))))

;;;;; mode-line
     `(mode-line-active    ((,class (:foreground ,bg1 :background ,active1 :box ,m-line-brdr))))
     `(mode-line-inactive  ((,class (:foreground ,white :background ,bg2   :box ,m-line-brdr))))

;;;;; mode-line
     `(sml/modified    ((,class (:foreground ,bg1 :background ,brightred))))

;;;;; neotree
     `(neo-dir-link-face ((,class (:foreground ,inf :weight bold))))
     `(neo-expand-btn-face ((,class (:foreground ,base))))
     `(neo-file-link-face ((,class (:foreground ,base))))
     `(neo-root-dir-face ((,class (:foreground ,func :weight bold))))

;;;;; org
     `(org-agenda-clocking ((,class (:foreground ,comp))))
     `(org-agenda-date ((,class (:foreground ,var :height 1.1))))
     `(org-agenda-date-today ((,class (:weight bold :foreground ,keyword :height 1.3))))
     `(org-agenda-date-weekend ((,class (:weight normal :foreground ,base))))
     `(org-agenda-done ((,class (:foreground ,(if (eq variant 'dark) suc brightgreen) :bold t))))
     `(org-agenda-structure ((,class (:weight bold :foreground ,comp))))
     `(org-block ((,class (:foreground ,base))))
     `(org-block-begin-line ((,class (:foreground ,func :background ,org-h1-bg))))
     `(org-block-end-line ((,class (:foreground ,func :background ,org-h1-bg))))
     `(org-meta-line ((,class (:foreground ,func :background ,org-h1-bg))))
     `(org-clock-overlay ((,class (:foreground ,comp))))
     `(org-code ((,class (:foreground ,brightcyan))))
     `(org-column ((,class (:background ,bg2))))
     `(org-column-title ((,class (:background ,highlight))))
     `(org-date ((,class (:underline t :foreground ,var) )))
     `(org-date-selected ((,class (:background ,func :foreground ,bg1) )))
     `(org-document-info-keyword ((,class (:foreground ,str))))
     `(org-document-title ((,class (:foreground ,func :weight bold :height ,(if wpgtk-theme-org-height 1.4 1.0) :underline t))))
     `(org-done ((,class (:foreground ,(if (eq variant 'dark) suc brightgreen) :bold t :background ,org-h3-bg))))
     `(org-ellipsis ((,class (:foreground ,builtin))))
     `(org-footnote  ((,class (:underline t :foreground ,base))))
     `(org-hide ((,class (:foreground ,bg1))))
     `(org-level-1 ((,class (:bold t :foreground ,inf :height ,(if wpgtk-theme-org-height 1.3 1.0) :background ,org-h1-bg))))
     `(org-level-2 ((,class (:bold t :foreground ,brightred :height ,(if wpgtk-theme-org-height 1.2 1.0) :background ,org-h2-bg))))
     `(org-level-3 ((,class (:bold nil :foreground ,brightgreen :height ,(if wpgtk-theme-org-height 1.1 1.0) :background ,org-h3-bg))))
     `(org-level-4 ((,class (:bold nil :foreground ,brightyellow :background ,org-h4-bg))))
     `(org-level-5 ((,class (:bold nil :foreground ,inf))))
     `(org-level-6 ((,class (:bold nil :foreground ,str))))
     `(org-level-7 ((,class (:bold nil :foreground ,brightgreen))))
     `(org-level-8 ((,class (:bold nil :foreground ,brightyellow))))
     `(org-link ((,class (:underline t :foreground ,comment))))
     `(org-mode-line-clock-overrun ((,class (:foreground ,err))))
     `(org-priority ((,class (:foreground ,war :bold t))))
     `(org-quote ((,class (:inherit org-block :slant italic))))
     `(org-scheduled ((,class (:foreground ,comp))))
     `(org-scheduled-today ((,class (:foreground ,func :weight bold :height 1.2))))
     `(org-sexp-date ((,class (:foreground ,base))))
     `(org-special-keyword ((,class (:foreground ,func))))
     `(org-table ((,class (:foreground ,base :background ,org-h2-bg))))
     `(org-todo ((,class (:foreground ,war :bold t :background ,org-h4-bg))))
     `(org-verbatim ((,class (:foreground ,inf))))
     `(org-verse ((,class (:inherit org-block :slant italic))))
     `(org-warning ((,class (:foreground ,err))))


;;;;; lsp-ui
	 `(lsp-ui-doc-background ((,class (:background, bg2))))
	 `(lsp-ui-doc-background ((,class (:background, bg2))))

;;;;; enhanced-ruby
     `(enh-ruby-op-face ((,class (:foreground ,func))))
     `(enh-ruby-regex-face ((,class (:foreground ,str))))
     `(enh-ruby-regex-delim-face ((,class (:foreground ,str))))
     `(enh-ruby-heredoc-delimiter-face ((,class (:foreground ,inf))))

;;;;; powerline
     `(powerline-active1 ((,class (:background ,active2 :foreground ,base))))
     `(powerline-active2 ((,class (:background ,active2 :foreground ,base))))
     `(powerline-inactive1 ((,class (:background ,bg2 :foreground ,base))))
     `(powerline-inactive2 ((,class (:background ,bg2 :foreground ,base))))

;;;;; rainbow-delimiters
     `(rainbow-delimiters-depth-1-face ((,class :foreground ,inf)))
     `(rainbow-delimiters-depth-2-face ((,class :foreground ,func)))
     `(rainbow-delimiters-depth-3-face ((,class :foreground ,str)))
     `(rainbow-delimiters-depth-4-face ((,class :foreground ,brightgreen)))
     `(rainbow-delimiters-depth-5-face ((,class :foreground ,brightyellow)))
     `(rainbow-delimiters-depth-6-face ((,class :foreground ,inf)))
     `(rainbow-delimiters-depth-7-face ((,class :foreground ,func)))
     `(rainbow-delimiters-depth-8-face ((,class :foreground ,str)))
     `(rainbow-delimiters-unmatched-face ((,class :foreground ,war)))

;;;;; smartparens
     `(sp-pair-overlay-face ((,class (:background ,highlight :foreground ,bg1))))
     `(sp-show-pair-match-face ((,class (:foreground ,(if (eq variant 'dark) suc brightred) :weight bold :underline t))))

;;;;; term
     `(term ((,class (:foreground ,base :background ,bg1))))
     `(term-color-black ((,class (:background ,black :foreground ,black))))
     `(term-color-red ((,class (:background ,red :foreground ,red))))
     `(term-color-green ((,class (:background ,green :foreground ,green))))
     `(term-color-yellow ((,class (:background ,yellow :foreground ,yellow))))
     `(term-color-blue ((,class (:background ,blue :foreground ,blue))))
     `(term-color-magenta ((,class (:background ,magenta :foreground ,magenta))))
     `(term-color-cyan ((,class (:background ,cyan :foreground ,cyan))))
     `(term-color-white ((,class (:background ,white :foreground ,white))))
     `(term-color-bright-black ((,class (:background ,brightblack :foreground ,brightblack))))
     `(term-color-bright-red ((,class (:background ,brightred :foreground ,brightred))))
     `(term-color-bright-green ((,class (:background ,brightgreen :foreground ,brightgreen))))
     `(term-color-bright-yellow ((,class (:background ,brightyellow :foreground ,brightyellow))))
     `(term-color-bright-blue ((,class (:background ,brightblue :foreground ,brightblue))))
     `(term-color-bright-magenta ((,class (:background ,brightmagenta :foreground ,brightmagenta))))
     `(term-color-bright-cyan ((,class (:background ,brightcyan :foreground ,brightcyan))))
     `(term-color-bright-white ((,class (:background ,brightwhite :foreground ,brightwhite))))

;;;;; vterm
     `(vterm ((,class (:foreground ,base :background ,bg1))))
     `(vterm-color-black ((,class (:background ,black :foreground ,black))))
     `(vterm-color-red ((,class (:background ,red :foreground ,red))))
     `(vterm-color-green ((,class (:background ,green :foreground ,green))))
     `(vterm-color-yellow ((,class (:background ,yellow :foreground ,yellow))))
     `(vterm-color-blue ((,class (:background ,blue :foreground ,blue))))
     `(vterm-color-magenta ((,class (:background ,magenta :foreground ,magenta))))
     `(vterm-color-cyan ((,class (:background ,cyan :foreground ,cyan))))
     `(vterm-color-white ((,class (:background ,white :foreground ,white))))
     `(vterm-color-bright-black ((,class (:background ,brightblack :foreground ,brightblack))))
     `(vterm-color-bright-red ((,class (:background ,brightred :foreground ,brightred))))
     `(vterm-color-bright-green ((,class (:background ,brightgreen :foreground ,brightgreen))))
     `(vterm-color-bright-yellow ((,class (:background ,brightyellow :foreground ,brightyellow))))
     `(vterm-color-bright-blue ((,class (:background ,brightblue :foreground ,brightblue))))
     `(vterm-color-bright-magenta ((,class (:background ,brightmagenta :foreground ,brightmagenta))))
     `(vterm-color-bright-cyan ((,class (:background ,brightcyan :foreground ,brightcyan))))
     `(vterm-color-bright-white ((,class (:background ,brightwhite :foreground ,brightwhite))))

;;;;; which-key
     `(which-key-command-description-face ((,class (:foreground ,base))))
     `(which-key-group-description-face ((,class (:foreground ,key2))))
     `(which-key-key-face ((,class (:foreground ,func :bold t))))
     `(which-key-separator-face ((,class (:background unspecified :foreground ,str))))
     `(which-key-special-key-face ((,class (:background ,func :foreground ,bg1))))

;;;;; other, need more work
     `(ac-completion-face ((,class (:underline t :foreground ,keyword))))
     `(elixir-atom-face ((,class (:foreground ,func))))
     `(ffap ((,class (:foreground ,base))))
     `(flx-highlight-face ((,class (:foreground ,comp :underline nil))))
     `(font-latex-bold-face ((,class (:foreground ,comp))))
     `(font-latex-italic-face ((,class (:foreground ,key2 :italic t))))
     `(font-latex-match-reference-keywords ((,class (:foreground ,const))))
     `(font-latex-match-variable-keywords ((,class (:foreground ,var))))
     `(font-latex-string-face ((,class (:foreground ,str))))
     `(icompletep-determined ((,class :foreground ,builtin)))
     `(js2-external-variable ((,class (:foreground ,comp  ))))
     `(js2-error ((,class (:foreground ,err))))
     `(js2-function-param ((,class (:foreground ,const))))
     `(js2-function-call ((,class (:inherit ,font-lock-function-name-face))))
     `(js2-jsdoc-html-tag-delimiter ((,class (:foreground ,str))))
     `(js2-jsdoc-html-tag-name ((,class (:foreground ,key1))))
     `(js2-jsdoc-value ((,class (:foreground ,str))))
     `(js2-private-function-call ((,class (:foreground ,const))))
     `(js2-private-member ((,class (:foreground ,base))))
     `(js3-error-face ((,class (:underline ,war))))
     `(js3-external-variable-face ((,class (:foreground ,var))))
     `(js3-function-param-face ((,class (:foreground ,key2))))
     `(js3-instance-member-face ((,class (:foreground ,const))))
     `(js3-jsdoc-tag-face ((,class (:foreground ,keyword))))
     `(js3-warning-face ((,class (:underline ,keyword))))
     `(mu4e-cited-1-face ((,class (:foreground ,base))))
     `(mu4e-cited-7-face ((,class (:foreground ,base))))
     `(mu4e-header-marks-face ((,class (:foreground ,comp))))
     `(mu4e-view-url-number-face ((,class (:foreground ,comp))))
     `(py-variable-name-face ((,class (:foreground ,var))))
     `(slime-repl-inputed-output-face ((,class (:foreground ,comp))))
	 `(sh-quoted-text ((,class (:foreground ,func))))
     `(trailing-whitespace ((,class :foreground unspecified :background ,err)))
     `(undo-tree-visualizer-current-face ((,class :foreground ,builtin)))
     `(undo-tree-visualizer-default-face ((,class :foreground ,base)))
     `(undo-tree-visualizer-register-face ((,class :foreground ,comp)))
     `(undo-tree-visualizer-unmodified-face ((,class :foreground ,var)))
     `(web-mode-builtin-face ((,class (:inherit ,font-lock-builtin-face))))
     `(web-mode-comment-face ((,class (:inherit ,font-lock-comment-face :italic t))))
     `(web-mode-constant-face ((,class (:inherit ,font-lock-constant-face))))
     `(web-mode-doctype-face ((,class (:inherit ,font-lock-comment-face :italic t))))
     `(web-mode-function-name-face ((,class (:inherit ,font-lock-function-name-face))))
     `(web-mode-html-attr-name-face ((,class (:foreground ,func))))
     `(web-mode-html-attr-value-face ((,class (:foreground ,keyword))))
     `(web-mode-html-tag-face ((,class (:foreground ,var))))
     `(web-mode-html-tag-bracket-face ((,class (:foreground ,keyword))))
     `(web-mode-current-element-highlight-face ((,class (:foreground ,var :background ,bg2))))
     `(web-mode-keyword-face ((,class (:foreground ,keyword))))
     `(web-mode-json-context-face ((,class (:foreground ,builtin))))
     `(web-mode-json-key-face ((,class (:foreground ,keyword))))
     `(web-mode-string-face ((,class (:foreground ,str))))
     `(web-mode-symbol-face ((,class (:foreground ,func))))
     `(web-mode-type-face ((,class (:inherit ,font-lock-type-face))))
     `(web-mode-warning-face ((,class (:inherit ,font-lock-warning-face)))))))

(deftheme wpgtk "Theme for wpgtk template system")
(create-wpgtk-theme 'dark 'wpgtk)
(provide-theme 'wpgtk)

;; Local Variables:
;; no-byte-compile: t
;; End:

;;; wpgtk-theme.el ends here
