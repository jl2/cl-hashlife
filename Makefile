# Build hashlife

hashlife: *.lisp *.asd Makefile
	buildapp --output hashlife \
             --load ~/quicklisp/setup.lisp \
             --eval '(ql:quickload :cl-hashlife)' \
             --entry 'hl:main'

test: t/*.lisp *.lisp *.asd Makefile
	sbcl --eval "(ql:quickload :cl-hashlife.test)" \
		 --eval "(setf 5am::*on-error* :debug)" \
                 --eval "(setf 5am::*on-fail* :debug)" \
		 --eval "(5am:run-all-tests :summary :suite)" \
		 --eval "(quit)"

clean:
	rm -Rf *.fasl

.PHONY: clean test
