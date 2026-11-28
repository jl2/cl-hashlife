;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :cl-hashlife)


(defun make-life (name-or-path)
  "Create a life game from a file name or path.
Searches *game-file-dirs*, so full paths can be left off."
  (read-game-file name-or-path))

(defun make-hashlife (name-or-path-or-life)
  "Construct a Hashlife quadtree node from a file name or path.
Searches *game-file-dirs*, so full paths can be left off.
Like `make-life`, but constructs a Hashlife quadtree."
  (hl:construct
   (ctypecase name-or-path-or-life
     (string (read-game-file name-or-path-or-life))
     (pathname (read-game-file name-or-path-or-life))
     (list name-or-path-or-life))))


(defgeneric show-life (node &key
                              min-x min-y
                              max-x max-y
                              stream
                              level)
  (:documentation "Pretty print a life game to stream."))


(defmethod show-life ((node string)
                      &key
                        min-x min-y
                        max-x max-y
                        (stream t)
                        (level 0))
  (show-life (make-life node)
             :min-x min-x
             :min-y min-y
             :max-x max-x
             :max-y max-y
             :stream stream
             :level level))

(defgeneric show-life-iteration (node n
                                 &key
                                   min-x min-y
                                   max-x max-y
                                   stream level)
  (:documentation "Pretty print a life game iteration to stream."))

(defmethod show-life-iteration ((node string)
                                n
                                &key
                                  min-x min-y
                                  max-x max-y
                                  (stream t) (level 0))
  (show-life-iteration (make-life node) n
                        :min-x min-x
                            :min-y min-y
                            :max-x max-x
                            :max-y max-y
                            :stream stream :level level
                       ))


(defun show-all-life-files-in-directory (&key
                                           (directory (car *game-file-dirs*))
                                           (filter uiop/pathname:*wild-file-for-directory*)
                                           (size-limit-in-bytes (* 100 1024))
                                           (stream t))
  "Find all supported Life files in directory matching filter and size-limit-in-bytes and show them on stream."
  (loop :for file-name :in (uiop:directory-files directory filter)
        :for fname = (concatenate 'string
                                  (pathname-name file-name)
                                  "."
                                  (pathname-type file-name))
        :for fsize = (with-open-file (stream file-name) (file-length stream))
        :for life = (cond ((or (null size-limit-in-bytes)
                               (and size-limit-in-bytes (< fsize size-limit-in-bytes)))
                           (make-life fname))
                          (t nil))
        :do
           (format stream "~a (~a):~%" file-name fname)
           (when life
             (hl:show-life life :stream stream))
           (format stream "~a~%~%" (make-string 120 :initial-element #\#))))
