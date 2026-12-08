(in-package #:websearch-protocol)

(defclass search-hit ()
  ((url :initarg :url :accessor search-hit-url :initform nil)
   (title :initarg :title :accessor search-hit-title :initform nil)
   (snippet :initarg :snippet :accessor search-hit-snippet :initform nil)
   (rank :initarg :rank :accessor search-hit-rank :initform nil)
   (source :initarg :source :accessor search-hit-source :initform nil)))

(defun search-hit-p (object)
  (typep object 'search-hit))

(defun make-search-hit (&key url title snippet rank source)
  (make-instance 'search-hit
                 :url url :title title :snippet snippet
                 :rank rank :source source))

(defclass websearch-backend () ())

(defun websearch-backend-p (object)
  (typep object 'websearch-backend))

(defvar *websearch-backend* nil
  "Current WEBSEARCH-BACKEND, or NIL.")

(defun %ensure-backend (&optional (backend *websearch-backend*))
  (or backend
      (restart-case
          (error 'websearch-error
                 :message "*websearch-backend* is nil — bind a backend")
        (use-value (supplied)
          :report "Use a supplied websearch backend"
          :interactive (lambda ()
                         (format *query-io* "Websearch backend: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          supplied))))

(defgeneric search-web (backend query &key count freshness site)
  (:documentation "Search QUERY via BACKEND. → list of SEARCH-HIT.
   COUNT limits hits. FRESHNESS is :day/:week/:month/:year or a string
   (SearXNG time_range). SITE restricts to a hostname (appended as site:)."))

(defgeneric fetch-page (backend url)
  (:documentation "Fetch URL and return extracted readable text."))

(defmethod search-web :around (backend query &key count freshness site)
  (declare (ignore count freshness site))
  (call-with-websearch-restarts (lambda () (call-next-method))))

(defmethod fetch-page :around (backend url)
  (declare (ignore url))
  (call-with-websearch-restarts (lambda () (call-next-method))))

(defmethod search-web ((backend null) query &key count freshness site)
  (search-web (%ensure-backend backend) query
              :count count :freshness freshness :site site))

(defmethod fetch-page ((backend null) url)
  (fetch-page (%ensure-backend backend) url))

;;; --- helpers ---------------------------------------------------------------

(defun %as-list (object)
  (cond
    ((null object) nil)
    ((and (vectorp object) (not (stringp object))) (coerce object 'list))
    ((listp object) object)
    (t (list object))))

(defun %jget (object key)
  "Lookup KEY on a JSON object (hash-table string keys, or plist/alist)."
  (let ((keys (etypecase key
                (string (list key))
                (symbol (list (string-downcase (symbol-name key))
                              (symbol-name key)
                              key)))))
    (cond
      ((hash-table-p object)
       (dolist (k keys)
         (multiple-value-bind (val present) (gethash k object)
           (when present (return-from %jget val))))
       nil)
      ((and (consp object) (keywordp (car object)))
       (getf object (if (keywordp key)
                        key
                        (intern (string-upcase (string key)) :keyword))))
      ((listp object)
       (dolist (k keys)
         (let ((cell (assoc k object :test #'equal)))
           (when cell (return-from %jget (cdr cell)))))
       nil)
      (t nil))))

(defun %body-string (body)
  "Response BODY as a string: UTF-8, or Latin-1 when the octets are not UTF-8."
  (cond
    ((stringp body) body)
    ((null body) "")
    ((and (vectorp body) (not (stringp body)))
     (handler-case (encoding-protocol:decode body :encoding :utf-8 :strict t)
       (encoding-protocol:encoding-error ()
         (encoding-protocol:decode body :encoding :latin-1))))
    (t (princ-to-string body))))

(defvar *search-web-timeout* 45
  "Seconds for SearXNG /search. Passed as http-protocol request :timeout.")

(defvar *fetch-page-timeout* 20
  "Seconds for fetch-page GET. Fat/binary URLs must not hang the caller.")

(defun %http-get (url &key params headers timeout)
  "GET URL through http-protocol:SEND on *HTTP-BACKEND* (and *HTTP-CLIENT*, or a
   fresh client). TIMEOUT is a number, plist, or HTTP-TIMEOUT (see http-protocol)."
  (let ((backend http-protocol:*http-backend*))
    (unless backend
      (error 'websearch-error
             :message "http-protocol *http-backend* is not bound"))
    (let ((client (or http-protocol:*http-client*
                      (http-protocol:make-http-client backend)))
          (request (apply #'http-protocol:make-http-request
                          :method :get :url url
                          (append (when params (list :params params))
                                  (when headers (list :headers headers))
                                  (when timeout (list :timeout timeout))))))
      (handler-case (http-protocol:send backend client request)
        (websearch-error (c)
          (error c))
        (error (c)
          (error 'websearch-error
                 :message (format nil "http GET failed: ~a" c)))))))

(defun %response-status (response)
  (http-protocol:response-status response))

(defun %response-body (response)
  (http-protocol:response-body response))

(defun %check-http-status (status)
  (cond
    ((or (null status) (<= 200 status 299)) nil)
    ((member status '(401 403 451))
     (error 'websearch-denied
            :status status
            :message (format nil "websearch denied (HTTP ~a)" status)))
    (t
     (error 'websearch-http-error
            :status status
            :message (format nil "HTTP ~a" status)))))

(defun %json-decode (source)
  (unless json-protocol:*json-backend*
    (error 'websearch-error
           :message "json-protocol *json-backend* is unbound"))
  (json-protocol:decode source))

;;; --- page text -------------------------------------------------------------

(defparameter +skipped-elements+ '("script" "style" "noscript" "template")
  "Elements whose content is not page text.")

(defparameter +inline-elements+
  '("a" "abbr" "b" "bdi" "bdo" "cite" "code" "data" "dfn" "em" "i" "kbd" "mark"
    "q" "s" "samp" "small" "span" "strong" "sub" "sup" "time" "u" "var")
  "Elements that do not break words; any other element is a word boundary.")

(defun %page-text (node)
  "Readable text of html-protocol NODE: text nodes in document order, script /
   style / noscript / template and comments dropped, whitespace collapsed."
  (let ((out (make-string-output-stream))
        (last-space t))
    (labels ((emit (string)
               (loop for ch across string
                     do (if (or (member ch '(#\Space #\Tab #\Newline #\Return #\Page))
                             (= (char-code ch) 160))
                            (unless last-space
                              (write-char #\Space out)
                              (setf last-space t))
                            (progn (write-char ch out)
                                   (setf last-space nil)))))
             (walk (n)
               (cond
                 ((html-protocol:html-text-p n)
                  (emit (html-protocol:html-text-data n)))
                 ((html-protocol:html-element-p n)
                  (let* ((name (html-protocol:html-element-name n))
                         (block-p (not (member name +inline-elements+
                                               :test #'string-equal))))
                    (unless (member name +skipped-elements+ :test #'string-equal)
                      (when block-p (emit " "))
                      (mapc #'walk (html-protocol:html-element-children n))
                      (when block-p (emit " ")))))
                 ((html-protocol:html-document-p n)
                  (mapc #'walk (html-protocol:html-document-children n))))))
      (walk node))
    (string-trim '(#\Space) (get-output-stream-string out))))

(defun strip-html-tags (html)
  "Readable text of HTML (a string or UTF-8 octets), parsed with html-protocol.
   Drops comments and script/style/noscript/template; collapses whitespace."
  (%page-text (html-protocol:parse (%body-string html))))

(defun %doc-extract-package ()
  (or (find-package :doc-extract-protocol)
      (find-package :stack-doc-extract)))

(defun %extract-via-doc-extract (html &optional url)
  "Soft-call doc-extract-protocol:EXTRACT-TEXT when that package exists.
   Do not hard-depend — the protocol may be created in parallel."
  (declare (ignore url))
  (let* ((pkg (%doc-extract-package))
         (extract (and pkg (or (find-symbol "EXTRACT-TEXT" pkg)
                               (find-symbol "EXTRACT" pkg))))
         (backend (and pkg (find-symbol "*DOC-EXTRACT-BACKEND*" pkg))))
    (when (and extract (fboundp extract))
      (cond
        ((and backend (boundp backend) (symbol-value backend))
         (ignore-errors (funcall extract (symbol-value backend) html)))
        (t (ignore-errors (funcall extract html)))))))

(defun extract-page-text (html &key url)
  "Extract readable text. Prefer doc-extract-protocol when loaded (optional,
   found at run time: it is a heavy system), else STRIP-HTML-TAGS through
   html-protocol."
  (or (and (%doc-extract-package)
           (%extract-via-doc-extract html url))
      (strip-html-tags html)))

(defun %url-path (url)
  "Path of URL (no query or fragment), or NIL when it does not parse."
  (ignore-errors (quri:uri-path (quri:uri (or url "")))))

(defun %media-type (content-type)
  "Lowercased type/subtype of CONTENT-TYPE, or NIL when absent or malformed."
  (when (and content-type (plusp (length (string content-type))))
    (let ((mt (ignore-errors (mime-protocol:parse-media-type (string content-type)))))
      (and mt (string-downcase (format nil "~a/~a"
                                       (mime-protocol:media-type-type mt)
                                       (mime-protocol:media-type-subtype mt)))))))

(defun %textual-media-type-p (mt)
  (and mt
       (or (eql 0 (search "text/" mt))
           (search "html" mt)
           (search "+xml" mt)
           (search "/xml" mt)
           (search "json" mt)
           (search "javascript" mt))))

(defun %url-media-type (url)
  "→ (values type encoding) guessed from URL's path (mime-protocol:guess-type)."
  (let ((path (%url-path url)))
    (if (and path (plusp (length path)))
        (mime-protocol:guess-type path)
        (values nil nil))))

(defun %binary-url-p (url)
  "True for archives / media fetch-page must not download: a compressed
   suffix (.gz, .tgz …) or a known type that is neither text nor PDF."
  (multiple-value-bind (type encoding) (%url-media-type url)
    (or (and encoding t)
        (and type
             (not (%textual-media-type-p type))
             (not (%pdf-media-type-p type))))))

(defun %url-looks-like-pdf (url)
  (%pdf-media-type-p (values (%url-media-type url))))

(defun %pdf-media-type-p (mt)
  (and mt (search "pdf" mt)))

(defun extract-fetched-page (body &key content-type url)
  "Extract text from a fetched body. HTML/text → EXTRACT-PAGE-TEXT.
   PDF → doc-extract when that package exists, else NIL (do not run the
   HTML stripper on binary). Other binary media → NIL."
  (let ((mt (%media-type content-type)))
    (cond
      ((or (%pdf-media-type-p mt) (and (null mt) (%url-looks-like-pdf url)))
       (and (%doc-extract-package)
            (%extract-via-doc-extract body url)))
      ((or (null mt) (%textual-media-type-p mt))
       (extract-page-text body :url url))
      (t nil))))

(defun %response-header (response name)
  (http-protocol:response-header response name))
