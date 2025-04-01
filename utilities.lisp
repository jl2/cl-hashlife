;; baseline.lisp

;; Copyright (c) 2023 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

;; Permission to use, copy, modify, and/or distribute this software for any
;; purpose with or without fee is hereby granted, provided that the above
;; copyright notice and this permission notice appear in all copies.

;; THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
;; WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
;; MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
;; ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
;; WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
;; ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
;; OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.

(in-package :cl-hashlife)


(defun make-life (name-or-path)
  "Create a life game from a file name or path.
Searches *game-file-dirs*, so full paths can be left off."
  (read-game-file name-or-path))

(defun make-hashlife (name-or-path)
  "Construct a Hashlife quadtree node from a file name or path.
Searches *game-file-dirs*, so full paths can be left off.
Like `make-life`, but constructs a Hashlife quadtree."
  (hl:construct (read-game-file name-or-path)))


(defgeneric show-life-iteration (node n &optional stream level)
  (:documentation "Pretty print a life game iteration to stream."))

(defmethod show-life-iteration ((node string)
                                n
                                &optional (stream t) (level 0))
  (show-life-iteration (make-hashlife node) n stream level))



(defgeneric show-life (node &optional stream level)
  (:documentation "Pretty print a life game to stream."))


(defmethod show-life ((node string)
                      &optional (stream t) (level 0))
  (show-life (make-life node) stream level))


(defun show-all-life-files-in-directory (&key
                                           (directory (car *game-file-dirs*))
                                           (filter uiop/pathname:*wild-file-for-directory*)
                                           (size-limit-in-bytes (* 100 1024))
                                           (stream t))
  "Create"
  (loop :for file-name :in (uiop:directory-files directory filter)
        :for fname = (concatenate 'string
                                  (pathname-name file-name)
                                  "."
                                  (pathname-type file-name))
        :for fsize = (with-open-file (stream file-name) (file-length stream))
        :for life = (when (< fsize size-limit-in-bytes)
                      (make-life fname))
        :when life
          :do
             (format stream "~a (~a):~%" file-name fname)
             (hl:show-life life stream)
             (format stream "~a~%~%" (make-string 120 :initial-element #\#))))
