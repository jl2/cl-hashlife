;; readers.lisp
;;
;; Copyright (c) 2023 Jeremiah LaRocco <jeremiah_larocco@fastmail.com>

(in-package :cl-user)
(defpackage :cl-hashlife.test.readers
  (:use :cl
        :fiveam
        :alexandria
        :cl-hashlife))

(in-package :cl-hashlife.test.readers)

(def-suite :cl-hashlife-readers)
(in-suite :cl-hashlife-readers)

(test read-life-1.06
  (is (every #'hl::pt-=
             (list (hl::2d-pt 0  -1)
                   (hl::2d-pt 1  0)
                   (hl::2d-pt -1  1)
                   (hl::2d-pt 0  1)
                   (hl::2d-pt 1  1))
             (hl:read-game-file "glider.life"))))

(test read-life-1.05
  (is (every #'hl::pt-=
             (list (hl::2d-pt 0  -1)
                   (hl::2d-pt 1  0)
                   (hl::2d-pt -1  1)
                   (hl::2d-pt 0  1)
                   (hl::2d-pt 1  1))
             (hl:read-game-file "glider.lif"))))

(test read-cells
  (is (every #'hl::pt-=
             (list (hl::2d-pt 1  0)
                   (hl::2d-pt 2 1)
                   (hl::2d-pt 0 2)
                   (hl::2d-pt 1 2)
                   (hl::2d-pt 2 2))
             (hl:read-game-file "glider.cells" ))))

(test read-rle
  (is (every #'hl::pt-=
             (list (hl::2d-pt 1 0)
                   (hl::2d-pt 2 1)
                   (hl::2d-pt 0 2)
                   (hl::2d-pt 1 2)
                   (hl::2d-pt 2 2))
             (hl:read-game-file "glider.rle"))))
