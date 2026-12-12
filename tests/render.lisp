(defpackage #:org-templater-test
  (:documentation "The org-templater tests.")
  (:use #:cl)
  (:export #:run))

(in-package #:org-templater-test)

(defun config (&rest plist)
  "Return a hash table that maps each key in PLIST to its value."
  (let ((table (make-hash-table :test #'eq)))
    (loop for (key value) on plist by (lambda (tail) (nthcdr 2 tail))
          do (setf (gethash key table) value))
    table))

(defun render (template &rest plist)
  "Render TEMPLATE with a config made from the keys and values in PLIST."
  (org-templater:render :template template :config (apply #'config plist)))

(defun test-output-profiles ()
  "Check the prompt projection after structural rendering and interpolation."
  (dolist (case '(("" "")
                  ("#+TITLE: metadata" "")
                  ("#+TITLE: metadata~%" "")
                  (" ~C#+TITLE: metadata~%body~%" "body~%")
                  ("~%~%body" "body")
                  ("~%~%body~%~%tail~%" "body~%~%tail~%")
                  ("first~%#+TITLE: metadata" "first")
                  ("first~%#+TITLE: metadata~%" "first~%")
                  ("first~%#+TITLE: metadata~%~%last" "first~%~%last")
                  ("~%  body~%" "  body~%")
                  ("~% ~%" " ~%")
                  ("~C#+TITLE: body~%" "~C#+TITLE: body~%" #\Return)
                  ("ordinary #+TITLE: body~%" "ordinary #+TITLE: body~%")))
    (destructuring-bind (source expected &optional (character #\Tab)) case
      (let ((source   (format nil source character))
            (expected (format nil expected character)))
        (assert (string= expected
                         (org-templater:render :template source :output-profile ':prompt))))))
  (assert
   (string=
    (org-templater:render
     :template       (format nil "#+TITLE: metadata~%#+begin_when :show~%* Visible~%:PROPERTIES:~%:WHEN: :show~%:END:~%{{{:body}}}~%#+end_when~%* Hidden~%:PROPERTIES:~%:WHEN: :hide~%:END:~%secret~%")
     :config         (config :show t :body (format nil "~%  #+GENERATED: remove~%kept~%~%tail"))
     :output-profile ':prompt)
    (format nil "* Visible~%~%kept~%~%tail~%")))
  (assert (string= (org-templater:render :template     "{{{:body}}}"
                                       :config         (config :body (format nil "#+VALUE~%text~%"))
                                       :output-profile ':prompt)
                   (format nil "text~%")))
  t)

(defun test-named-blocks ()
  "Check raw adjacent-header lookup, body rendering, and typed selection errors."
  (let ((source (format nil "#+begin_when :hidden~%#+begin_comment~%#+name: fixture~%#+begin_onboarding_text~%{{{:current}}}/{{{:count}}}~%{{{:action}}}~%#+end_onboarding_text~%#+end_comment~%#+end_when~%{{{:unclosed")))
    (assert (string= (org-templater:render-named-block
                      :template   source
                      :name       "fixture"
                      :block-type "onboarding_text"
                      :config     (config :current 2 :count 19 :action "Continue"))
                    (format nil "2/19~%Continue"))))
  (dolist (case '(("#+name: fixture~%#+begin_text~%#+end_text~%" "")
                  ("#+NAME: FIXTURE~%#+BEGIN_TEXT~%first~%~%last~%#+END_TEXT" "first~%~%last")
                  ("#+name: decoy~%#+begin_text~%wrong~%#+end_text~%#+name: fixture~%#+begin_other~%wrong~%#+end_other~%#+name: fixture~%#+begin_text~%first~%#+end_text~%#+name: fixture~%#+begin_text~%second~%#+end_text~%" "first")
                  ("#+name: fixture~%#+begin_text~%~%line~%~%#+end_text~%" "~%line~%")))
    (destructuring-bind (source expected) case
      (assert (string= (org-templater:render-named-block
                        :template (format nil source) :name "fixture" :block-type "text")
                      (format nil expected)))))
  (assert (string= (org-templater:render-named-block
                    :template (format nil "#+name: fixture~%#+begin_text~%~%#+TITLE: metadata~%{{{:body}}}~%#+end_text~%")
                    :name "fixture" :block-type "text"
                    :config (config :body "body") :output-profile ':prompt)
                  "body"))
  (dolist (case '(("" org-templater:named-block-missing-error)
                  ("#+name: other~%#+begin_text~%body~%#+end_text" org-templater:named-block-missing-error)
                  ("#+name: fixture~%#+begin_other~%body~%#+end_other" org-templater:named-block-missing-error)
                  ("#+name: fixture~%~%#+begin_text~%body~%#+end_text" org-templater:named-block-missing-error)
                  (" #+name: fixture~%#+begin_text~%body~%#+end_text" org-templater:named-block-missing-error)
                  ("#+name: fixture~%#+begin_text extra~%body~%#+end_text" org-templater:named-block-missing-error)
                  ("#+name: fixture~%#+begin_text~%body" org-templater:named-block-unclosed-error)
                  ("#+name: fixture~%#+begin_text~%body~%#+end_other" org-templater:named-block-unclosed-error)))
    (destructuring-bind (source condition-type) case
      (let ((condition (handler-case
                          (org-templater:render-named-block
                           :template (format nil source) :name "fixture" :block-type "text")
                        (org-templater:named-block-error (condition)
                          condition))))
        (assert (typep condition condition-type))
        (assert (string= "fixture" (org-templater:named-block-error-name condition)))
        (assert (string= "text" (org-templater:named-block-error-block-type condition))))))
  (dolist (arguments '((:template "" :name nil :block-type "text")
                       (:template "" :name "fixture" :block-type 3)))
    (assert (handler-case
                (progn (apply #'org-templater:render-named-block arguments) nil)
              (org-templater:render-argument-type-error () t))))
  t)

(defun run ()
  "Run the render tests.
Signal an error when one fails, and return t when all pass."
  (assert (string= (render "Hello {{{:name}}}." :name "AL")
                   "Hello AL."))
  (assert (string= (render "X{{{:absent}}}Y")
                   "XY"))
  (assert (string= (render (format nil "#+begin_when :hurry-up-p~%HURRY~%#+end_when~%AFTER~%")
                           :hurry-up-p t)
                   (format nil "HURRY~%AFTER~%")))
  (assert (string= (render (format nil "#+begin_when :ste-p~%STE~%#+end_when~%AFTER~%"))
                   (format nil "AFTER~%")))
  (assert (string= (render (format nil "* Hurry~%:PROPERTIES:~%:WHEN: :hurry-up-p~%:END:~%body~%* Next~%kept~%")
                           :hurry-up-p t)
                   (format nil "* Hurry~%body~%* Next~%kept~%")))
  (assert (string= (render (format nil "* Hidden~%:PROPERTIES:~%:WHEN: :immutable-p~%:END:~%secret~%** Child~%also~%* Next~%kept~%")
                           :immutable-p nil)
                   (format nil "* Next~%kept~%")))
  (assert (string= (render (format nil "* Shown~%:PROPERTIES:~%:WHEN: :show~%:CUSTOM: yes~%:END:~%body~%")
                           :show t)
                   (format nil "* Shown~%:PROPERTIES:~%:CUSTOM: yes~%:END:~%body~%")))
  (handler-case
      (progn
        (render (format nil "* A~%:PROPERTIES:~%:WHEN: :a~%  :when: :b~%:END:"))
        (error "Expected duplicate WHEN to signal."))
    (org-templater:template-error (condition)
      (assert (typep condition 'org-templater:duplicate-when-property-error))
      (assert (string= "  :when: :b" (org-templater:duplicate-when-property-error-line condition)))))
  (dolist (text (list (format nil "#+begin_when :x~%Hi~%#+end_when~%{{{:x")
                      (format nil "* Hide~%:PROPERTIES:~%:WHEN: :hide~%:END:~%same {{{:x~%* Next~%same {{{:x")))
    (handler-case
        (progn (render text) (error "Expected an unclosed placeholder."))
      (org-templater:placeholder-unclosed-error (condition)
        (assert (= (search "{{{" text :from-end t)
                   (org-templater:placeholder-unclosed-error-position condition))))))
  (let ((text (format nil "  #+BEGIN_when :show~%    {{{:a}}}{{{:b}}}!~%  #+end_WHEN~%   ~%")))
    (assert (string= (render text :show t :a "one" :b 2) (format nil "    one2!~%   ~%")))
    (assert (string= (render text) (format nil "   ~%"))))
  (dolist (planning '("SCHEDULED: <2026-12-11 Fri>"
                      "  CLOSED: [2026-12-11 Fri 16:00]"
                      "DEADLINE: <2026-12-11 Fri> SCHEDULED: <2026-12-10 Thu>"))
    (let ((text (format nil "* A~%~A~%:PROPERTIES:~%:WHEN: :show~%:END:~%body~%* Peer" planning)))
      (assert (string= (render text) "* Peer"))
      (assert (string= (render text :show t) (format nil "* A~%~A~%body~%* Peer" planning)))))
  (let ((text (format nil "* A~%CLOSED: for repairs~%:PROPERTIES:~%:WHEN: :show~%:END:")))
    (assert (string= (render text) text)))
  (dolist (next '("* Peer" "** Child"))
    (handler-case
        (progn
          (render (format nil "* A~%:PROPERTIES:~%~A~%:PROPERTIES:~%:WHEN: :show~%:END:" next))
          (error "Expected an unclosed drawer under A."))
      (org-templater:property-drawer-unclosed-error (condition)
        (assert (string= "* A" (org-templater:property-drawer-unclosed-error-heading condition))))))
  (handler-case
      (progn
        (render "{{{:bad key}}}")
        (error "Expected invalid placeholder to signal."))
    (org-templater:placeholder-invalid-error (condition)
      (assert (string= (org-templater:placeholder-invalid-error-text condition)
                       ":bad key"))))
  (loop for (arguments condition-type)
          in `(((:template ,(format nil "#+end_when~%"))
                org-templater:when-block-end-error)
               ((:template ,(format nil "#+begin_when :a~%"))
                org-templater:when-block-unclosed-error)
               ((:template ,(format nil "#+begin_when a~%#+end_when~%"))
                org-templater:when-condition-error)
               ((:template ,(format nil "* H~%:PROPERTIES:~%"))
                org-templater:property-drawer-unclosed-error)
               ((:template "{{{:a")
                org-templater:placeholder-unclosed-error)
               (()
                org-templater:render-source-error)
               ((:template "a" :template-path "b")
                org-templater:render-source-error)
               ((:template "a" :config 3)
                org-templater:render-argument-type-error)
               ((:template 4)
                org-templater:render-argument-type-error)
               ((:template "a" :output-profile :unknown)
                org-templater:render-argument-type-error))
        do (assert (eq (handler-case
                           (progn
                             (apply #'org-templater:render arguments)
                             nil)
                         (error (condition)
                           (type-of condition)))
                       condition-type)))
  (test-output-profiles)
  (test-named-blocks)
  t)
