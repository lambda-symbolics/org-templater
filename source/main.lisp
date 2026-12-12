(defpackage #:org-templater
  (:documentation "Render Org templates with placeholders and conditional sections.")
  (:use #:cl)
  (:export #:render
           #:render-named-block
           #:named-block-error
           #:named-block-error-name
           #:named-block-error-block-type
           #:named-block-missing-error
           #:named-block-unclosed-error
           #:template-error
           #:when-condition-error
           #:when-condition-error-text
           #:when-block-end-error
           #:when-block-end-error-line
           #:when-block-unclosed-error
           #:when-block-unclosed-error-depth
           #:property-drawer-unclosed-error
           #:property-drawer-unclosed-error-heading
           #:duplicate-when-property-error
           #:duplicate-when-property-error-line
           #:placeholder-invalid-error
           #:placeholder-invalid-error-text
           #:placeholder-unclosed-error
           #:placeholder-unclosed-error-position
           #:render-source-error
           #:render-source-error-template
           #:render-source-error-template-path
           #:render-argument-type-error
           #:render-argument-type-error-argument))

(in-package #:org-templater)

(defparameter +whitespace+
  '(#\Space #\Tab #\Return #\Newline)
  "The characters that count as whitespace in templates.")

(defun whitespace-char-p (char)
  "Return true when CHAR is a space, tab, carriage return, or newline."
  (member char +whitespace+ :test #'char=))

(defun trim (string)
  "Return STRING without leading and trailing whitespace."
  (string-trim +whitespace+ string))

(defun trim-left (string)
  "Return STRING without leading whitespace."
  (string-left-trim +whitespace+ string))

(defun string-prefix-p (prefix string)
  "Return true when STRING starts with PREFIX, ignoring case."
  (and (<= (length prefix) (length string))
       (string-equal prefix string :end2 (length prefix))))

(defun split-lines (string)
  "Split STRING at its newlines and return the list of lines.
Return as a second value whether STRING ends with a newline."
  (let ((lines  '())
        (start  0)
        (length (length string)))
    (loop for end = (position #\Newline string :start start)
          while end
          do (push (subseq string start end) lines)
             (setf start (1+ end)))
    (when (< start length)
      (push (subseq string start) lines))
    (values (nreverse lines)
            (and (plusp length)
                 (char= (char string (1- length)) #\Newline)))))

(defun join-lines (lines trailing-newline-p)
  "Join LINES with newlines into one string.
End it with a newline when TRAILING-NEWLINE-P is true."
  (if (null lines)
      ""
      (with-output-to-string (out)
        (loop for line in lines
              for firstp = t then nil
              do (unless firstp
                   (write-char #\Newline out))
                 (write-string line out))
        (when trailing-newline-p
          (write-char #\Newline out)))))

(defun parse-block-directive (line prefix)
  "Parse LINE as an Org block line that starts with PREFIX, such as #+begin_.
Return the block name in lower case, the trimmed rest of the line, and true.
Return nil when LINE is not such a line."
  (let* ((offset (position-if-not #'whitespace-char-p line))
         (start  (and offset (+ offset (length prefix)))))
    (when (and start (< start (length line))
               (string-equal prefix line :start2 offset :end2 start))
      (let ((end (or (position-if #'whitespace-char-p line :start start)
                     (length line))))
        (when (> end start)
          (values (string-downcase (subseq line start end))
                  (trim (subseq line end))
                  t))))))

(defun parse-condition (text)
  "Parse TEXT as a when condition, a keyword with an optional value.
Return the keyword, the value text, and whether TEXT has a value."
  (let* ((text       (trim text))
         (split      (position-if #'whitespace-char-p text))
         (key-text   (if split (subseq text 0 split) text))
         (value-text (and split (trim (subseq text split)))))
    (unless (and (> (length key-text) 1)
                 (char= (char key-text 0) #\:))
      (error 'when-condition-error :text text))
    (values (intern (string-upcase (subseq key-text 1)) "KEYWORD")
            value-text
            (and value-text (plusp (length value-text))))))

(defun condition-true-p (text config)
  "Return true when the condition TEXT holds in CONFIG.
A bare key holds when its value is true. A key with a value holds when the
printed CONFIG value equals that value, ignoring case."
  (multiple-value-bind (key expected expectedp)
      (parse-condition text)
    (multiple-value-bind (value presentp)
        (gethash key config)
      (and presentp
           (if expectedp
               (string-equal (princ-to-string value) expected)
               value)))))

(defun process-when-blocks (lines config)
  "Return LINES without the #+begin_when blocks whose conditions fail in CONFIG.
The begin and end lines of every when block go too. Lines inside other
blocks pass through unchanged."
  (let ((out          (make-array 16 :adjustable t :fill-pointer 0))
        (active-stack '())
        (opaque-block nil))
    (labels ((activep ()
               (if active-stack (first active-stack) t))

             (emit (line)
               (vector-push-extend line out)))
      (dolist (line lines)
        (if opaque-block
            (progn
              (when (activep)
                (emit line))
              (multiple-value-bind (name args foundp)
                  (parse-block-directive line "#+end_")
                (declare (ignore args))
                (when (and foundp (string-equal name opaque-block))
                  (setf opaque-block nil))))
            (multiple-value-bind (name args beginp)
                (parse-block-directive line "#+begin_")
              (cond
                (beginp
                 (if (string-equal name "when")
                     (push (and (activep)
                                (condition-true-p args config))
                           active-stack)
                     (progn
                       (when (activep)
                         (emit line))
                       (setf opaque-block name))))
                (t
                 (multiple-value-bind (end-name end-args endp)
                     (parse-block-directive line "#+end_")
                   (declare (ignore end-args))
                   (if (and endp (string-equal end-name "when"))
                       (if active-stack
                           (pop active-stack)
                           (error 'when-block-end-error :line line))
                       (when (activep)
                         (emit line)))))))))
      (when active-stack
        (error 'when-block-unclosed-error :depth (length active-stack)))
      (coerce out 'list))))

(defun heading-level (line)
  "Return the number of stars that start the Org heading LINE.
Return nil when LINE is not a heading."
  (let ((length (length line))
        (level  0))
    (loop while (and (< level length)
                     (char= (char line level) #\*))
          do (incf level))
    (when (and (plusp level)
               (< level length)
               (member (char line level) '(#\Space #\Tab) :test #'char=))
      level)))

(defun heading-levels (lines)
  "Return a vector of the heading level of each line in the vector LINES.
Lines that are not headings, and lines inside blocks, get nil."
  (let* ((length       (length lines))
         (levels       (make-array length :initial-element nil))
         (opaque-block nil))
    (dotimes (i length levels)
      (let ((line (aref lines i)))
        (if opaque-block
            (multiple-value-bind (name args foundp)
                (parse-block-directive line "#+end_")
              (declare (ignore args))
              (when (and foundp (string-equal name opaque-block))
                (setf opaque-block nil)))
            (multiple-value-bind (name args beginp)
                (parse-block-directive line "#+begin_")
              (declare (ignore args))
              (if beginp
                  (setf opaque-block name)
                  (setf (aref levels i) (heading-level line)))))))))

(defun planning-line-p (line)
  "Recognize an Org planning keyword followed by a timestamp at the start of LINE."
  (let* ((text (trim-left line))
         (key  (find-if (lambda (prefix) (string-prefix-p prefix text))
                        '("SCHEDULED:" "DEADLINE:" "CLOSED:")))
         (open (and key (position-if-not #'whitespace-char-p text :start (length key))))
         (end  (and open (case (char text open)
                           (#\< (position #\> text :start open))
                           (#\[ (position #\] text :start open))))))
    (and end
         (> (- end open) 10)
         (loop for i from 1 to 10
               for char = (char text (+ open i))
               always (if (or (= i 5) (= i 8))
                          (char= char #\-)
                          (digit-char-p char))))))

(defun property-drawer-range (lines levels heading-index)
  "Find the property drawer under HEADING-INDEX, stopping at the next heading in LEVELS.
Return the indexes of its PROPERTIES and END lines, and true. Return nil
when the heading has no drawer."
  (let ((start  (1+ heading-index))
        (length (length lines)))
    (when (and (< start length) (planning-line-p (aref lines start)))
      (incf start))
    (when (and (< start length)
               (string-equal (trim (aref lines start)) ":PROPERTIES:"))
      (loop for end from (1+ start) below length
            until (aref levels end)
            when (string-equal (trim (aref lines end)) ":END:")
              do (return-from property-drawer-range
                   (values start end t)))
      (error 'property-drawer-unclosed-error
             :heading (aref lines heading-index)))))

(defun when-property (line)
  "Parse LINE as a WHEN property line.
Return the property value and true, or nil for any other line."
  (let ((line (trim line)))
    (when (and (> (length line) 2)
               (char= (char line 0) #\:))
      (let ((end (position #\: line :start 1)))
        (when (and end
                   (string-equal (subseq line 1 end) "WHEN"))
          (values (trim (subseq line (1+ end))) t))))))

(defun drawer-condition (lines start end)
  "Read the property drawer between the lines START and END of LINES.
Return the WHEN condition text, whether the drawer has one, and the list of
its other lines."
  (let ((condition   nil)
        (foundp      nil)
        (other-lines '()))
    (loop for i from (1+ start) below end
          for line = (aref lines i)
          do (multiple-value-bind (value whenp)
                 (when-property line)
               (if whenp
                   (if foundp
                       (error 'duplicate-when-property-error :line line)
                       (setf condition value
                             foundp t))
                   (push line other-lines))))
    (values condition foundp (nreverse other-lines))))

(defun subtree-end (levels start level)
  "Return the index in LEVELS where the subtree of the heading at START ends.
That is the next heading of LEVEL or lower, or the length of LEVELS."
  (loop for i from (1+ start) below (length levels)
        for next-level = (aref levels i)
        when (and next-level (<= next-level level))
          do (return i)
        finally (return (length levels))))

(defun process-heading-whens (lines config)
  "Return LINES without the subtrees whose WHEN property fails in CONFIG.
Kept headings lose the WHEN property, and lose their drawer when nothing
else is in it."
  (let* ((lines  (coerce lines 'vector))
         (levels (heading-levels lines))
         (out    (make-array 16 :adjustable t :fill-pointer 0))
         (i      0))
    (labels ((emit (line)
               (vector-push-extend line out)))
      (loop while (< i (length lines))
            for level = (aref levels i)
            do (if (null level)
                   (progn
                     (emit (aref lines i))
                     (incf i))
                   (multiple-value-bind (drawer-start drawer-end drawer-p)
                       (property-drawer-range lines levels i)
                     (if (not drawer-p)
                         (progn
                           (emit (aref lines i))
                           (incf i))
                         (multiple-value-bind (condition conditionp other-lines)
                             (drawer-condition lines drawer-start drawer-end)
                           (cond
                             ((not conditionp)
                              (emit (aref lines i))
                              (incf i))
                             ((not (condition-true-p condition config))
                              (setf i (subtree-end levels i level)))
                             (t
                              (loop for j from i below drawer-start
                                    do (emit (aref lines j)))
                              (when (some (lambda (line)
                                            (plusp (length (trim line))))
                                          other-lines)
                                (emit (aref lines drawer-start))
                                (dolist (line other-lines)
                                  (emit line))
                                (emit (aref lines drawer-end)))
                              (setf i (1+ drawer-end)))))))))
      (coerce out 'list))))

(defun placeholder-key (text)
  "Return the keyword that the placeholder TEXT names."
  (let ((text (trim text)))
    (unless (and (> (length text) 1)
                 (char= (char text 0) #\:)
                 (not (position-if #'whitespace-char-p text)))
      (error 'placeholder-invalid-error :text text))
    (intern (string-upcase (subseq text 1)) "KEYWORD")))

(defun template-position (position lines kept)
  "Map POSITION in the joined KEPT lines back to the original template.
Both filters retain the original line objects from LINES in order."
  (loop with offset = 0
        for line in lines
        for width = (1+ (length line))
        do (when (eq line (first kept))
             (when (< position width)
               (return (+ offset position)))
             (decf position width)
             (pop kept))
           (incf offset width)))

(defun interpolate (string config &key lines kept)
  "Replace each {{{:key}}} placeholder in STRING with its value in CONFIG.
Keys that are missing or nil become empty text."
  (let ((first (search "{{{" string)))
    (unless first
      (return-from interpolate string))
    (with-output-to-string (out)
      (loop with position = 0
            for start = first then (search "{{{" string :start2 position)
            while start
            do (write-string string out :start position :end start)
               (let ((end (search "}}}" string :start2 (+ start 3))))
                 (unless end
                   (error 'placeholder-unclosed-error
                          :position (template-position start lines kept)))
                 (let ((value (gethash (placeholder-key (subseq string (+ start 3) end))
                                       config)))
                   (when value
                     (princ value out)))
                 (setf position (+ end 3)))
            finally (write-string string out :start position)))))

(defun read-file-string (path)
  "Return the contents of the file at PATH as a string."
  (with-open-file (in path :direction :input :element-type 'character)
    (with-output-to-string (out)
      (loop for char = (read-char in nil nil)
            while char
            do (write-char char out)))))

(defun org-keyword-line-p (line)
  "Return true when LINE starts with #+ after only spaces or tabs."
  (let ((line (string-left-trim '(#\Space #\Tab) line)))
    (and (>= (length line) 2)
         (char= (char line 0) #\#)
         (char= (char line 1) #\+))))

(defun project-output (text output-profile)
  "Apply OUTPUT-PROFILE to fully rendered TEXT."
  (ecase output-profile
    (:org
     text)
    (:prompt
     (multiple-value-bind (lines trailing-newline-p)
         (split-lines text)
       (string-left-trim
        '(#\Newline)
        (join-lines (remove-if #'org-keyword-line-p lines) trailing-newline-p))))))

(defun render-source (&key template template-path config output-profile)
  "Validate render arguments and return the supplied raw template text."
  (when (eql (null template) (null template-path))
    (error 'render-source-error :template      template
                                :template-path template-path))
  (unless (hash-table-p config)
    (error 'render-argument-type-error :argument      ':config
                                       :datum         config
                                       :expected-type 'hash-table))
  (unless (member output-profile '(:org :prompt))
    (error 'render-argument-type-error :argument      ':output-profile
                                       :datum         output-profile
                                       :expected-type '(member :org :prompt)))
  (let ((source (if template template (read-file-string template-path))))
    (unless (stringp source)
      (error 'render-argument-type-error :argument      ':template
                                         :datum         source
                                         :expected-type 'string))
    source))

(defun render (&key template template-path
                   (config (make-hash-table :test #'eq))
                   (output-profile ':org))
  "Render an Org template and return the result as a string.
Take the template from the string TEMPLATE or from the file at TEMPLATE-PATH,
and supply exactly one of them. CONFIG maps keywords to values. Drop inactive
when blocks and heading subtrees, then fill in {{{:key}}} placeholders.
OUTPUT-PROFILE :ORG preserves the rendered Org text. :PROMPT then removes
keyword lines beginning #+ after spaces or tabs, including lines introduced
by values, and trims only initial newlines. Preserve internal blank lines
and the rendered final newline when any lines survive the projection."
  (let ((source (render-source :template       template
                               :template-path  template-path
                               :config         config
                               :output-profile output-profile)))
    (multiple-value-bind (lines trailing-newline-p)
        (split-lines source)
      (let ((kept (process-heading-whens (process-when-blocks lines config) config)))
        (project-output
         (interpolate (join-lines kept trailing-newline-p) config :lines lines :kept kept)
         output-profile)))))

(defun named-block-body (source name block-type)
  "Extract the first adjacent NAME and BLOCK-TYPE header pair from raw SOURCE.
Match complete directive lines case-insensitively, including inside comments.
Join the selected body without adding a final newline."
  (let ((name-line  (concatenate 'string "#+name: " name))
        (begin-line (concatenate 'string "#+begin_" block-type))
        (end-line   (concatenate 'string "#+end_" block-type))
        (named-p    nil)
        (collect-p  nil)
        (lines      nil))
    (dolist (line (split-lines source))
      (cond
        ((and collect-p (string-equal line end-line))
         (return-from named-block-body (join-lines (nreverse lines) nil)))
        (collect-p
         (push line lines))
        ((and named-p (string-equal line begin-line))
         (setf collect-p t))
        (t
         (setf named-p (string-equal line name-line)))))
    (error (if collect-p 'named-block-unclosed-error 'named-block-missing-error)
           :name name :block-type block-type)))

(defun render-named-block (&key template template-path name block-type
                               (config (make-hash-table :test #'eq))
                               (output-profile ':org))
  "Find NAME of BLOCK-TYPE in raw template text, then render only its body.
Supply TEMPLATE or TEMPLATE-PATH as for RENDER. Match the first exact,
case-insensitive #+name: NAME line immediately followed by #+begin_BLOCK-TYPE.
Selection precedes document rendering and includes headers inside comments.
Signal NAMED-BLOCK-MISSING-ERROR or NAMED-BLOCK-UNCLOSED-ERROR when selection
fails. CONFIG and OUTPUT-PROFILE have the same meanings as in RENDER."
  (dolist (argument (list (cons ':name name) (cons ':block-type block-type)))
    (unless (stringp (rest argument))
      (error 'render-argument-type-error :argument      (first argument)
                                         :datum         (rest argument)
                                         :expected-type 'string)))
  (let ((source (render-source :template       template
                               :template-path  template-path
                               :config         config
                               :output-profile output-profile)))
    (render :template       (named-block-body source name block-type)
            :config         config
            :output-profile output-profile)))

;;;; -- Conditions --

(define-condition template-error (error)
  ()
  (:documentation "The parent of every condition a malformed template signals."))

(define-condition when-condition-error (template-error)
  ((text :initarg       :text
         :reader        when-condition-error-text
         :documentation "The condition text that does not start with a keyword."))
  (:report (lambda (condition stream)
             (format stream "Invalid condition ~S."
                     (when-condition-error-text condition))))
  (:documentation "Signalled when a when condition does not name a keyword."))

(define-condition when-block-end-error (template-error)
  ((line :initarg       :line
         :reader        when-block-end-error-line
         :documentation "The #+end_when line with no open block."))
  (:report (lambda (condition stream)
             (format stream "Unmatched #+end_when line ~S."
                     (when-block-end-error-line condition))))
  (:documentation "Signalled when an #+end_when line has no open #+begin_when block."))

(define-condition when-block-unclosed-error (template-error)
  ((depth :initarg       :depth
          :reader        when-block-unclosed-error-depth
          :documentation "How many #+begin_when blocks are still open at the end."))
  (:report (lambda (condition stream)
             (format stream "~D unclosed #+begin_when block~:P."
                     (when-block-unclosed-error-depth condition))))
  (:documentation "Signalled when the template ends inside a #+begin_when block."))

(define-condition property-drawer-unclosed-error (template-error)
  ((heading :initarg       :heading
            :reader        property-drawer-unclosed-error-heading
            :documentation "The heading line that owns the drawer."))
  (:report (lambda (condition stream)
             (format stream "Unclosed property drawer under heading ~S."
                     (property-drawer-unclosed-error-heading condition))))
  (:documentation "Signalled when a heading's property drawer has no :END: line."))

(define-condition duplicate-when-property-error (template-error)
  ((line :initarg       :line
         :reader        duplicate-when-property-error-line
         :documentation "The repeated WHEN property line."))
  (:report (lambda (condition stream)
             (format stream "Duplicate :WHEN: property ~S."
                     (duplicate-when-property-error-line condition))))
  (:documentation "Signalled when a drawer contains more than one WHEN property."))

(define-condition placeholder-invalid-error (template-error)
  ((text :initarg       :text
         :reader        placeholder-invalid-error-text
         :documentation "The text between the placeholder braces."))
  (:report (lambda (condition stream)
             (format stream "Invalid placeholder ~S."
                     (placeholder-invalid-error-text condition))))
  (:documentation "Signalled when a placeholder does not hold a single keyword."))

(define-condition placeholder-unclosed-error (template-error)
  ((position :initarg       :position
             :reader        placeholder-unclosed-error-position
             :documentation "The index of the opening braces in the template."))
  (:report (lambda (condition stream)
             (format stream "Unclosed placeholder starting at position ~D."
                     (placeholder-unclosed-error-position condition))))
  (:documentation "Signalled when a placeholder has no closing braces."))

(define-condition render-source-error (error)
  ((template      :initarg       :template
                  :reader        render-source-error-template
                  :documentation "The template string passed to render, or nil.")
   (template-path :initarg       :template-path
                  :reader        render-source-error-template-path
                  :documentation "The template path passed to render, or nil."))
  (:report (lambda (condition stream)
             (format stream "Supply exactly one of :TEMPLATE or :TEMPLATE-PATH, got ~S and ~S."
                     (render-source-error-template condition)
                     (render-source-error-template-path condition))))
  (:documentation "Signalled when render gets both a template and a path, or neither."))

(define-condition render-argument-type-error (type-error)
  ((argument :initarg       :argument
             :reader        render-argument-type-error-argument
             :documentation "The keyword that names the render argument."))
  (:report (lambda (condition stream)
             (format stream "~S must be of type ~S, got ~S."
                     (render-argument-type-error-argument condition)
                     (type-error-expected-type condition)
                     (type-error-datum condition))))
  (:documentation "Signalled when a render argument has the wrong type."))

(define-condition named-block-error (template-error)
  ((name       :initarg       :name
               :reader        named-block-error-name
               :documentation "The requested name directive's value.")
   (block-type :initarg       :block-type
               :reader        named-block-error-block-type
               :documentation "The requested begin/end block type."))
  (:documentation "The parent of failed raw named-block selections."))

(define-condition named-block-missing-error (named-block-error)
  ()
  (:report (lambda (condition stream)
             (format stream "Missing named ~A block ~S."
                     (named-block-error-block-type condition)
                     (named-block-error-name condition))))
  (:documentation "Signalled when no adjacent name and block headers match."))

(define-condition named-block-unclosed-error (named-block-error)
  ()
  (:report (lambda (condition stream)
             (format stream "Unclosed named ~A block ~S."
                     (named-block-error-block-type condition)
                     (named-block-error-name condition))))
  (:documentation "Signalled when the first matching block has no end line."))
