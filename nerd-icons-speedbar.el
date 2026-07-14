;;; nerd-icons-speedbar.el --- Shows nerd-icons for each entry in speedbar -*- lexical-binding: t; -*-

;; Author: Akane
;; Keywords: files, icons, speedbar
;; Package-Requires: ((emacs "25.1") (nerd-icons "0.0.1"))
;; URL: https://github.com/Akane-6730/nerd-icons-speedbar

;;; Commentary:

;; To use this package, simply install and add this to your init.el
;; (require 'nerd-icons-speedbar)
;; (add-hook 'speedbar-mode-hook 'nerd-icons-speedbar-mode)

;;; Code:

(require 'speedbar)
(require 'nerd-icons)

(defgroup nerd-icons-speedbar nil
  "Nerd-icons glyphs for speedbar."
  :group 'speedbar
  :prefix "nerd-icons-speedbar-")

(defcustom nerd-icons-speedbar-directory-face 'dired-directory
  "Face directory icons inherit from.
Set to nil to keep the color `nerd-icons' returns."
  :type '(choice (const :tag "Do not remap" nil) face))

(defcustom nerd-icons-speedbar-hidden-markers
  '("%" "#" "<M>" "<d>" "<i>" "//")
  "Alist keys whose glyph should render as empty display.
Speedbar suffixes rows with small status indicators (%, #, //, ...);
listing them here hides the underlying character so only the leading
file-type icon remains.  Expanders ([+], <+>, ...) are always shown."
  :type '(repeat string))

(defvar nerd-icons-speedbar--item nil
  "Row file path or buffer in scope during `speedbar-make-tag-line'.")

(defun nerd-icons-speedbar--icon-for-dir (file)
  "Return a nerd-icons directory glyph for FILE, honoring the face knob."
  (if nerd-icons-speedbar-directory-face
      (nerd-icons-icon-for-dir
       file :face nerd-icons-speedbar-directory-face)
    (nerd-icons-icon-for-dir file)))

(defun nerd-icons-speedbar--icon-for-file (item)
  "Return a nerd-icons glyph for file or buffer ITEM."
  (cond ((buffer-live-p item)
         (with-current-buffer item
           (nerd-icons-icon-for-buffer)))
        ((stringp item)
         (nerd-icons-icon-for-file item))))

(defun nerd-icons-speedbar--alist ()
  "Return the nerd-icons variant of `speedbar-expand-image-button-alist'.
Keys in `nerd-icons-speedbar-hidden-markers' get an empty display."
  (mapcar
   (lambda (cell)
     (if (member (car cell) nerd-icons-speedbar-hidden-markers)
         (cons (car cell) "")
       cell))
   `(("<+>" . nerd-icons-speedbar--icon-for-dir)
     ("<->" . nerd-icons-speedbar--icon-for-dir)
     ("< >" . nerd-icons-speedbar--icon-for-dir)
     ("[+]" . nerd-icons-speedbar--icon-for-file)
     ("[-]" . nerd-icons-speedbar--icon-for-file)
     ("[?]" . nerd-icons-speedbar--icon-for-file)
     ("[ ]" . nerd-icons-speedbar--icon-for-file)
     ("{+}" . ,(nerd-icons-faicon "nf-fa-tags"))
     ("{-}" . ,(nerd-icons-faicon "nf-fa-tags"))
     ("<M>" . ,(nerd-icons-codicon "nf-cod-mail"))
     ("<d>" . ,(nerd-icons-codicon "nf-cod-book"))
     ("<i>" . ,(nerd-icons-codicon "nf-cod-info"))
     (" =>" . ,(nerd-icons-faicon "nf-fa-tag"))
     (" +>" . ,(nerd-icons-faicon "nf-fa-tag"))
     (" ->" . ,(nerd-icons-faicon "nf-fa-tag"))
     (">"   . ,(nerd-icons-faicon "nf-fa-tag"))
     ("@"   . ,(nerd-icons-faicon "nf-fa-tag"))
     ("  @" . ,(nerd-icons-faicon "nf-fa-tag"))
     ("*"   . ,(nerd-icons-devicon "nf-dev-git_branch"))
     ("#"   . ,(nerd-icons-codicon "nf-cod-file_binary"))
     ("!"   . ,(nerd-icons-mdicon "nf-md-update"))
     ("//"  . ,(format "%s " (nerd-icons-mdicon "nf-md-label_outline")))
     ("%"   . ,(nerd-icons-codicon "nf-cod-lock")))))

(defun nerd-icons-speedbar--insert (start length)
  "Insertion override honoring string and function alist values.
START/LENGTH span the button text."
  (when speedbar-use-images
    (let* ((text (buffer-substring-no-properties
                  start (+ start length)))
           (entry (cdr (assoc text speedbar-expand-image-button-alist)))
           (display (cond ((stringp entry) entry)
                          ((functionp entry)
                           (let ((item
                                  (or nerd-icons-speedbar--item
                                      (ignore-errors
                                        (speedbar-line-file)))))
                             (and item (funcall entry item)))))))
      (when display
        ;; Clear `speedbar-button-face' so the glyph keeps its own face.
        (add-text-properties start (+ start length)
                             (list 'display display
                                   'face nil
                                   'rear-nonsticky '(display face)))))))

(defun nerd-icons-speedbar--tag-line-advice (orig &rest args)
  "Bind the row's label and view kind, then call ORIG with ARGS.
`speedbar-make-tag-line' passes the row label at arg 4 and the tag
function at arg 5; the latter identifies buffer-view rows via
`speedbar-buffer-click'."
  (let* ((label (nth 4 args))
         (nerd-icons-speedbar--item
          (cond ((eq (nth 5 args) 'speedbar-buffer-click)
                 (get-buffer label))
                ((stringp label)
                 (expand-file-name label)))))
    (apply orig args)))

(defvar nerd-icons-speedbar--saved nil
  "Settings captured before `nerd-icons-speedbar-mode' was enabled.")

(defun nerd-icons-speedbar--install ()
  "Enable nerd-icons rendering; save state for `--uninstall'."
  (setq nerd-icons-speedbar--saved
        (list (cons 'alist speedbar-expand-image-button-alist)
              (cons 'use-images speedbar-use-images)))
  (setq speedbar-use-images t
        speedbar-expand-image-button-alist (nerd-icons-speedbar--alist))
  (advice-add 'speedbar-insert-image-button-maybe :override
              #'nerd-icons-speedbar--insert)
  (advice-add 'speedbar-make-tag-line :around
              #'nerd-icons-speedbar--tag-line-advice))

(defun nerd-icons-speedbar--uninstall ()
  "Undo `--install' and restore the saved settings."
  (advice-remove 'speedbar-insert-image-button-maybe
                 #'nerd-icons-speedbar--insert)
  (advice-remove 'speedbar-make-tag-line
                 #'nerd-icons-speedbar--tag-line-advice)
  (setq speedbar-expand-image-button-alist
        (alist-get 'alist nerd-icons-speedbar--saved)
        speedbar-use-images
        (alist-get 'use-images nerd-icons-speedbar--saved)
        nerd-icons-speedbar--saved nil))

;;;###autoload
(define-minor-mode nerd-icons-speedbar-mode
  "Minor mode to render speedbar entries with nerd-icons glyphs."
  :global t
  :group 'nerd-icons-speedbar
  (if nerd-icons-speedbar-mode
      (nerd-icons-speedbar--install)
    (nerd-icons-speedbar--uninstall)))

(provide 'nerd-icons-speedbar)
;;; nerd-icons-speedbar.el ends here
