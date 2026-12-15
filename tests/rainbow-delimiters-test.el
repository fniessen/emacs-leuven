;;; rainbow-delimiters-test.el --- Nested delimiter tests -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest leuven-rainbow-delimiters-highlight-nested-pairs ()
  (skip-unless (featurep 'rainbow-delimiters))
  (with-temp-buffer
    (insert "(list (list [a]))")
    (emacs-lisp-mode)
    (should rainbow-delimiters-mode)
    (font-lock-ensure)
    (dolist (pair '((1 17 rainbow-delimiters-depth-1-face)
                    (7 16 rainbow-delimiters-depth-2-face)
                    (13 15 rainbow-delimiters-depth-3-face)))
      (dolist (position (butlast pair))
        (let ((face (get-text-property position 'face)))
          (should (if (listp face)
                      (memq (car (last pair)) face)
                    (eq (car (last pair)) face))))))))

(ert-deftest leuven-rainbow-delimiters-cycle-after-five-levels ()
  (skip-unless (featurep 'rainbow-delimiters))
  (with-temp-buffer
    (insert "((((((((((x))))))))))")
    (emacs-lisp-mode)
    (font-lock-ensure)
    (dotimes (index 10)
      (let* ((depth (1+ index))
             (expected (intern (format "rainbow-delimiters-depth-%d-face"
                                       (1+ (% index 5))))))
        (dolist (position (list depth (- (point-max) depth)))
          (let ((face (get-text-property position 'face)))
            (should (if (listp face)
                        (memq expected face)
                      (eq expected face)))))))))

(provide 'rainbow-delimiters-test)

;;; rainbow-delimiters-test.el ends here
