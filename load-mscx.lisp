;;;========================
;;; OpenMusic export MSCX 
;;;========================
;;;
;;; Anders Vinjar - 2026
;;; 
;;; Time-stamp: <2026-10-08 12:56:45 andersvi>
;;
;; requires some existing code in OMs 'import-export/export-mxml.lisp'
;; 
;;;; Load after OpenMusic's standard MusicXML import/export helpers.
;;;; 

(defvar *mscx-icon-id* 18001)
(defvar *mscx-file-icon-id* 18002)

(defun register-mscx-icon (directory icon)
  (let ((handle (om-load-icon icon directory)))
    (when handle
      (pushnew (list icon handle)
               (icon-resources *om-package-tree*)
               :key #'car :test #'eql))
    handle))

(mapcar #'(lambda (icon) (register-mscx-icon
			  (merge-pathnames "resources/icon/" *load-truename*)
			  icon))
	(list *mscx-icon-id*
	      *mscx-file-icon-id*))

(let ((directory (make-pathname :name nil :type nil :defaults *load-truename*)))
  (dolist (name '("mscx-instrument-mappings.lisp"
		  "mscx-expression.lisp"
		  "export-mscx.lisp"
		  "import-mscx.lisp"
		  "muse-strings.lisp"
		  "mscx-file.lisp"
		  ))
    (load (merge-pathnames name directory))))
