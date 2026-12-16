;;;; Prototype for OM_MSCORE / OM8 / LispWorks.
(in-package :om)

(defclass* mscx-file (object-in-box named-object)
  ((contents :initform nil :accessor mscx-contents :accessor contents)
   (pathname :initform nil :accessor mscx-pathname))
  (:icon *mscx-file-icon-id*)
  (:documentation "Persistent MuseScore document. SELF accepts a pathname or a convertible object."))

(defclass mscx-file-box (OMBoxEditCall) ())
(defclass mscx-file-frame (boxEditorFrame) ())
(defmethod get-type-of-ed-box ((self mscx-file)) 'mscx-file-box)
(defmethod get-frame-class ((self mscx-file-box)) 'mscx-file-frame)
(defmethod class-has-editor-p ((self mscx-file)) t)
(defmethod get-super-default-value ((type (eql 'mscx-file)))
  (make-instance 'mscx-file))

(defun mscx-read-contents (path)
  (with-open-file (in path :direction :input
			   :element-type 'character
			   :external-format :utf-8)
    (with-output-to-string (out nil :element-type 'character)
      (loop for ch = (read-char in nil nil) while ch do (write-char ch out)))))

;; (defun mscx-read-contents (path)
;;   (with-open-file (in path :direction :input)
;;     (with-output-to-string (out)
;;       (loop for ch = (read-char in nil nil) while ch do (write-char ch out)))))

(defun mscx-import-file (path)
  (let* ((path (truename path)) (obj (make-instance 'mscx-file)))
    (unless (string-equal (pathname-type path) "mscx")
      (error "Not an MSCX file: ~A" path))
    (setf (mscx-contents obj) (mscx-read-contents path)
          (mscx-pathname obj) path
          (name obj) (pathname-name path))
    obj))

(defun mscx-update-file (obj &key (ask t))
  ;; Never discard the embedded copy if the working file disappeared.
  (let ((path (mscx-pathname obj)))
    (when (and path (probe-file path))
      (let ((text (mscx-read-contents path)))
        (unless (equal text (mscx-contents obj))
          (when (or (not ask)
                    (om-y-or-n-dialog (format nil "Update embedded MSCX from ~A?" path)))
            (setf (mscx-contents obj) text))))))
  obj)

(defun mscx-write-file (obj path)
  (unless (mscx-contents obj) (error "No MSCX contents."))
  (let ((exists (probe-file path)))
    (when (and exists
               (not (om-y-or-n-dialog (format nil "Overwrite ~A?" path))))
      (return-from mscx-write-file nil))
    (with-open-file (out path :direction :output
			      :element-type 'character
			      :external-format :utf-8
                              :if-exists (if exists :supersede :error)
                              :if-does-not-exist :create)
      (write-string (mscx-contents obj) out)))
  (setf (mscx-pathname obj) (truename path)))

(defun mscx-suggest-path (obj)
  (make-pathname :name (string (or (name obj) "score")) :type "mscx"
                 :defaults (outfile "score.mscx")))

(defun mscx-save-as (obj)
  (let ((path (catch-cancel
                (om-choose-new-file-dialog :prompt "Save MSCX as"
                  :directory (mscx-suggest-path obj)
                  :name (file-namestring (mscx-suggest-path obj))))))
    (when path (mscx-write-file obj (make-pathname :type "mscx" :defaults path)))))

(defun mscx-open-file (obj)
  (let ((path (mscx-pathname obj)))
    (cond ((and path (probe-file path))
           ;; Never overwrite a divergent disk file on open.
           (mscx-update-file obj)
           (unless (equal (mscx-read-contents path) (mscx-contents obj))
             (return-from mscx-open-file nil)))
          (t (setf path (mscx-save-as obj))))
    (when path (om-run-application path) path)))

;; Persist the embedded document, not a dependency on an external file.
;; Restore detached: a saved patch is an archive, not a live attachment.
(defun mscx-restore (name contents &optional pathname)
  (let ((obj (make-instance 'mscx-file)))
    (setf (name obj) name
          (mscx-pathname obj) pathname
          (mscx-contents obj)
          (etypecase contents
            (null nil)
            (string (copy-seq contents))
            (list (map '(vector character) #'code-char contents))))
    obj))

(defmethod omNG-save ((self mscx-file) &optional values?)
  (declare (ignore values?))
  `(mscx-restore
    ',(name self)
    ',(map 'list #'char-code (mscx-contents self))
    ,(mscx-pathname self)))

(defmethod omNG-copy ((self mscx-file))
  `(mscx-restore
    ',(name self)
    ',(map 'list #'char-code (mscx-contents self))
    nil))

(defmethod objfromobjs ((source pathname) (target mscx-file))
  (mscx-import-file source))
(defmethod objfromobjs ((source mscx-file) (target mscx-file))
  (eval (omNG-copy source)))

(defun mscx-lock-box (box)
  (let ((frame (first (frames box))))
    (when frame
      (when (lock-button frame) (remove-lock-button frame))
      (add-lock-button frame)))
  (setf (allow-lock box) "x"))

;; (defun mscx-import-box (box)
;;   (let ((path (catch-cancel (om-choose-file-dialog :prompt "Import MSCX"))))
;;     (when path
;;       (let ((obj (mscx-import-file path)))
;;         (setf (value box) obj (name box) (name obj))
;;         (mscx-lock-box box)
;;         obj))))

(defun mscx-import-box (box)
  (let ((path (catch-cancel (om-choose-file-dialog :prompt "Import MSCX"))))
    (when path
      (let* ((obj (mscx-import-file path))
             (frame (first (frames box)))
             (new-name (if frame
			   (unique-name-from-list-new (name obj)
						      (remove box
							      (get-elements
							       (object (om-view-container frame)))))
			   (name obj))))
        (setf (value box) obj
              (name box) new-name
              (name obj) new-name)
        (mscx-lock-box box)
        obj))))

(defmethod omNG-box-value ((self mscx-file-box) &optional (numout 0))
  (if (or (allow-lock self) (connected? (first (inputs self))))
      (call-next-method)
    (let ((obj (mscx-import-box self)))
      (if obj (rep-editor obj numout) (om-abort)))))

(defmethod OpenObjectEditor ((self mscx-file-box))
  (let ((obj (value self)))
    (unless (and obj (mscx-contents obj))
      (setf obj (omNG-box-value self 0)))
    (when (and obj (mscx-open-file obj)) (mscx-lock-box self))))

;; Synchronize only at user-facing box operations, not generic object copy.
(defmethod omNG-copy :before ((self mscx-file-box))
  (when (typep (value self) 'mscx-file) (mscx-update-file (value self))))
(defmethod omNG-save :before ((self mscx-file-box) &optional values?)
  (declare (ignore values?))
  (when (typep (value self) 'mscx-file) (mscx-update-file (value self))))

(defmethod om-get-menu-context ((frame mscx-file-frame))
  (let ((box (object frame)))
    (append (boxframe-default-list frame)
            (list (om-new-leafmenu "Import MSCX" (lambda () (mscx-import-box box)))
                  (om-new-leafmenu "Open in MuseScore" (lambda () (OpenObjectEditor box)))
                  (om-new-leafmenu "Update from file"
                    (lambda () (mscx-update-file (value box)) (mscx-lock-box box)))
                  (om-new-leafmenu "Save MSCX as"
                    (lambda () (mscx-save-as (value box))))))))
