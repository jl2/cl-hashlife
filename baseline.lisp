;; Copyright (c) 2026 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :cl-hashlife)

(defparameter *baseline-temp-table* (make-hash-table :test 'equalp :size 100)
  "Avoid excessive hash table allocation in baseline-life.")

(defmethod show-life-iteration ((node list)
                                  n
                                  &key
                                    min-x min-y
                                    max-x max-y
                                    (stream t) (level 0))
    (loop
      :for current = node
        :then (iterate-baseline-life current)
      :for i :to n
      :do
         (show-life current :min-x min-x
                            :min-y min-y
                            :max-x max-x
                            :max-y max-y
                            :stream stream :level level)
      :finally (return current)))



(defmethod show-life ((pts list)
                           &key
                             min-x min-y
                             max-x max-y
                             (stream t)
                             (level 0))
  "Write a life cell pattern to stream."
  (declare (type (or  stream t) stream)
           (type (or null integer) min-x max-x min-y max-y)
           (type list pts)
           (type fixnum level))
  (flet ((normalize (x)
           (declare (type fixnum x))
           (the fixnum (ash x level))))
    (let ((cnt 0)
          (remaining-pts (sort pts
                               #'pt-<)))
      (declare (type fixnum cnt)
               (type list remaining-pts))
      (cond
        ((and min-x min-y max-x max-y)
         (format t "Looping from ~a to ~a x and  ~a to ~a y~%"
                 (normalize (min min-x max-x)) (normalize (max min-x max-x))
                 (normalize (min min-y max-y)) (normalize (max min-y max-y)))
         (loop
           :for real-x :from (normalize (min min-x max-x)) :below (normalize (max min-x max-x))
           :do
              (loop
                :for real-y :from (normalize (min min-y max-y)) :below (normalize (max min-y max-y))
                :for elem = (2d-pt real-x real-y)
                :do
                   (if-let ((it (find elem remaining-pts :test #'pt-=)))
                     (progn
                       (setf remaining-pts (remove elem remaining-pts :test #'pt-=))
                       (incf cnt)
                       (with-slots (gray) it
                         (declare (type number gray))
                         (cond ((> gray 0.7)
                                (format stream "██"))
                               ((> gray 0.5)
                                (format stream "▒▒"))
                               ((> gray 0.2)
                                (format stream "░░"))
                               (t (format t "bad?~%")))))
                     (format stream "  "))
                )))
        (t
         (multiple-value-bind (game-min-x game-min-y game-max-x game-max-y) (game-bounds remaining-pts)
           (declare (type fixnum game-min-x game-min-y game-max-x game-max-y))
           
           (loop
             :for real-y fixnum :from game-min-y
               :to game-max-y
             :do
                (loop
                  :for real-x fixnum :from game-min-x :to game-max-x
                  :for elem = (2d-pt real-x real-y)
                  :do
                     (if-let ((it (find elem remaining-pts :test #'pt-=)))
                       (progn
                         (setf remaining-pts (remove elem remaining-pts :test #'pt-=))
                         (incf cnt)
                         (with-slots (gray) it
                           (declare (type number gray))
                           (cond ((> gray 0.7)
                                  (format stream "██"))
                                 ((> gray 0.5)
                                  (format stream "▒▒"))
                                 ((> gray 0.2)
                                  (format stream "░░")))))
                       (format stream "  ")))
                (format stream "~%")))))
      (format t "⛳~%")
      (values cnt))))



(defun baseline (ipts times)
  (loop
    :for pts = ipts :then
                    (iterate-baseline-life pts)
    :for i :below times
    :finally (return pts)))

(defun iterate-baseline-life (pts)
  "The baseline implementation of the Game of Life.
Takes a list of (x, y) cells and returns a new set of cells in
the next generation."
  (declare (dynamic-extent pts))
  (let ((counter (make-hash-table :test 'equalp
                                  :size 100)))
    (declare (dynamic-extent counter))
    ;; Count neighbors
    ;; pmap is *much* slower here...
    ;; basically sequential since it has to lock the hash table,
    ;; with the added overhead of actually locking it each time
    ;; (lparallel:pmap nil (lambda (pt)
    ;;                   (loop
    ;;        :for a :in '(-1 0 1)
    ;;        :do
    ;;           (loop
    ;;             :for b :in '(-1 0 1)
    ;;             :do
    ;;                (incf (gethash (2d-pt (+ (pt-x pt) a)
    ;;                                   (+ (pt-y pt) b))
    ;;                               counter
    ;;                               0)))))
    ;;                 pts)
    (loop
      :for pt :in pts
      :do
         (loop
           :for a :in '(-1 0 1)
           :do
              (loop
                :for b :in '(-1 0 1)
                :do
                   (let ((pt (2d-pt (+ (pt-x pt) a)
                                         (+ (pt-y pt) b))))
                     (declare (dynamic-extent pt))
                     (incf (gethash pt
                                    counter
                                    0))))))
    (loop
      :for pt
        :being :the hash-keys :of counter
          :using (hash-value count)
      :when (or (= count 3)
                (and (= count 4)
                     (find pt pts :test #'pt-=)))
        :collecting pt)))


(defun baseline-advance (pts
                         times)
  "Advance using the baseline life algorithm a certain number of times."
  (loop
    :for game = pts :then (iterate-baseline-life game)
    :for i :below times
    :finally (return game)))

