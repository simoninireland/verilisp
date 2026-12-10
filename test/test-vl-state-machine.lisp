;;;; Tests of state machine construction
;;;;
;;;; Copyright (C) 2024--2026 Simon Dobson
;;;;
;;;; This file is part of verilisp, a very Lisp approach to hardware synthesis
;;;;
;;;; verilisp is free software: you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; verilisp is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with verilisp. If not, see <http://www.gnu.org/licenses/gpl.html>.

(in-package :verilisp/test)
(in-suite verilisp/vl)


;;; ---------- State machine construction ----------

(test test-tagbody-simple
  "Test we can create a simple TAGBODY."
  (let ((sm (vl::build-state-machine (cdr '(tagbody
					    init
					    (setq a 10))))))
    (is (= (length (vl::state-machine-states sm)) 3))))


(test test-tagbody-spin
  "Test we can create a one-state, no-body machine."
  (let ((sm (vl::build-state-machine (cdr '(tagbody
					    init)))))

    ;; initial, looping, and body state that's not eliminated
    (is (= (length (vl::state-machine-states sm)) 3))))


(test test-tagbody-empty
  "Test we can create an emptystate machine."
  (let ((sm (vl::build-state-machine (cdr '(tagbody)))))

    ;; like above but no body state
    (is (= (length (vl::state-machine-states sm)) 2))))


(test test-tagbody-unreachable
  "Test we signal unreachable code."
  (signals (vl:unreachable-code)
    (vl::build-state-machine (cdr '(tagbody
				    init
				    (setq a 10)
				    pre
				    (setq b 20)
				    (go init)

				    ;; this code is unreachable
				    (setq a 0))))))


(test test-tagbody-inner-unreachable
  "Test we signal unreachable code when there's reachable code after it."
  (signals (vl::unreachable-code)
    (let ((sm (vl::build-state-machine (cdr '(tagbody
					      init
					      (setq a 10)
					      pre
					      (setq b 20)
					      (go post)

					      ;; this code is unreachable
					      (setq a 0)

					      ;; this code is reachable
					      post
					      (setq a 10)
					      (go init))))))

      ;; check POST state is present
      (is (assoc 'post (vl::state-machine-state-labels sm))))))


;;; ---------- Typechecking ----------

(test test-tagbody-type
  "Test we can typecheck a TAGBODY."
  (let ((p (vl:expand/vl
	    '(let (b c d)
	      (tagbody
		 (case b
		   (1
		    (setq c 1)
		    (setq d 12))

		   (2
		    (setq c 2))

		   (3
		    (setq c 4)
		    (go skip)))

		 (setq b 0)
	       skip
		 (setq d 999))))))

    (is (vl:typecheck p))))


;;; ---------- Individual improvements ----------

;; Removing empty states

(test test-tagbody-remove-empty-states
  "Test we remove empty states correctly."
  (let ((sm (vl::build-state-machine '(first
				       second
				       (setq a 10)))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		  (and (typep s 'vl::progn-state)
		       (vl::empty-state-p s)))
		(vl::state-machine-states sm)))

    ;; check we re-wrote the initial state correctly
    (is (eql (vl::initial-state-label sm) 'second))))


(test test-tagbody-remove-empty-states-last
  "Test we remove trailing empty states correctly."
  (let ((sm (vl::build-state-machine '(first
				       (setq a 10)
				       second
				       ))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		  (and (typep s 'vl::progn-state)
		       (vl::empty-state-p s)))
		(vl::state-machine-states sm)))

    ;; check we maintained the initial state
    (is (eql (vl::initial-state-label sm) 'first))))


(test test-tagbody-remove-empty-states-middle
  "Test we remove empty states in the middle of a TAGBODY correctly."
  (let ((sm (vl::build-state-machine '(first
				       (setq a 10)
				       second
				       third
				       (setq a 25)
				       ))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		  (and (typep s 'vl::progn-state)
		       (vl::empty-state-p s)))
		(vl::state-machine-states sm)))

    ;; check we maintained the initial state
    (is (eql (vl::initial-state-label sm) 'first))

    ;; check we elided the empty state correctly
    (is (eql (vl::successor-state-label (vl::state-machine-state-labelled sm 'first)) 'third))))


(test test-tagbody-remove-empty-states-sequence
  "Test we remove a sequence of empty states."
  (let ((sm (vl::build-state-machine '(first
				       (setq a 10)
				       second
				       third
				       fourth
				       fifth
				       (setq a 25)
				       (go third)
				       ))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		  (and (typep s 'vl::progn-state)
		       (vl::empty-state-p s)))
		(vl::state-machine-states sm)))

    ;; check we maintained the initial state
    (is (eql (vl::initial-state-label sm) 'first))

    ;; check we re-targeted the successor
    (is (vl::successor-state-label (vl::state-machine-state-labelled sm 'first)) 'fifth)

    ;; check we re-targeted the explicit GO
    (let ((g (vl::state-machine-state-labelled sm
					       (vl::successor-state-label (vl::state-machine-state-labelled sm 'fifth)))))
      (is (typep g 'vl::go-state))
      (is (eql (vl::jump-target-state-label g) 'fifth)))))


(test test-tagbody-remove-empty-state-jump-target
  "Test we remove empty states that are explicit jump targets correctly."
  (let ((sm (vl::build-state-machine '(first
					 (setq a 10)
				       second
				       third
					 (setq a 25)
					 (go second)))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		 (and (typep s 'vl::progn-state)
		      (vl::empty-state-p s)))
	       (vl::state-machine-states sm)))

    ;; check we re-targeted the explicit GO
    (let ((g (vl::state-machine-state-labelled sm
					       (vl::successor-state-label (vl::state-machine-state-labelled sm 'third)))))
      (is (typep g 'vl::go-state))
      (is (eql (vl::jump-target-state-label g) 'third)))))


(test test-tagbody-remove-empty-state-arm
  "Test we remove empty states in IF arms."
  (let ((sm (vl::build-state-machine '(first
				       (if (> a 10)
					   (tagbody
					    blank
					    second
					      (setf a (+ a 1))
					      (if (< a b)
						  (go second)))

					   (setq a 10))
				       third
					 (setq a 0)
					 (go first)))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		 (and (typep s 'vl::progn-state)
		      (vl::empty-state-p s)))
	       (vl::state-machine-states sm)))))


(test test-tagbody-remove-empty-state-clause
  "Test we remove empty states in CASE arms."
  (let ((sm (vl::build-state-machine '(first
				       (case a
					 (1 (setq a 10))
					 (2 (tagbody
					     second
					     third
					       (setq b 29)))
					 (3 (tagbody
					     fourth
					     fifth
					       (setq b 99))))
				       sixth
					 (setq a 0)
					 (go first)))))
    (vl::remove-empty-states sm)
    (is (notany (lambda (s)
		 (and (typep s 'vl::progn-state)
		      (vl::empty-state-p s)))
	       (vl::state-machine-states sm)))

    ;; check the successors
    (is (eql (vl::successor-state-label (vl::state-machine-state-labelled sm 'third)) 'sixth))
    (is (eql (vl::successor-state-label (vl::state-machine-state-labelled sm 'fifth)) 'sixth))))


;; Removing jump-through states

(test test-tagbody-remove-through-state
  "Test we can remove a jump-through state."
  (let ((sm (vl::build-state-machine '(first
				       (go second)
				       second
				       (go third)
				       third
				       (setf a 10)))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)

    ;; we should only have two states
    (is (= (length (vl::state-machine-states sm)) 2))

    ;; check we start in the right state
    (is (eql (vl::initial-state-label sm) 'third))))


(test test-tagbody-remove-through-state-jumped-to
  "Test we remove jump states that are the targets of several GO forms."
  (let ((sm (vl::build-state-machine '(first
				       (go second)
				       second
				       (go third)
				       third
				       (setf a 10)
				       (go second)))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)

    ;; check the jump in THIRD goes to the right place
    (let ((g (vl::state-machine-state-labelled sm
					       (vl::successor-state-label (vl::state-machine-state-labelled sm
													    'third)))))
      (is (typep g 'vl::progn-state))
      (is (eql (vl::successor-state-label g) 'third)))))


;; Coalescing states

(test test-tagbody-coalesce-progn-progn
  "Test we can't coalesce successive PROGN states with explicit labels."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (setq a 10)
						      second
						      (setq b 23))))))
    (vl::remove-empty-states sm)
    (vl::coalesce-progn-progn sm)

    (is (= (length (vl::state-machine-states sm)) 3))
    (is (typep (vl::initial-state sm) 'vl::progn-state))))


(test test-tagbody-coalesce-progn-go
  "Test we can fuse GO states into preceding PROGN states."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (setq a 10)
						      (go third)
						      second
						      (setq b 23)
						      (go first)
						      third
						      (setq c 78)
						      (go second))))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)

    (is (= (length (vl::state-machine-states sm)) 4))))


(test test-tagbody-coalesce-if
  "Test we can coalesce IF states."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (if (> a 10)
							  (setq b 1)
							  (setq b 2))
						      second
						      (setq a 0))))))
    (vl::remove-empty-states sm)
    (vl::coalesce-if sm)

    (is (equal (length (vl::state-machine-states sm)) 3))
    (is (typep (vl::initial-state sm) 'vl::progn-state))))


(test test-tagbody-coalesce-if-then-only
  "Test we can coalesce IF states with no else branch."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (if (> a 10)
							  (progn
							    (setq b 1)
							    (setq a 0)))
						      second
						      (setq a 1))))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)
    (vl::coalesce-if sm)

    (is (equal (length (vl::state-machine-states sm)) 3))
    (is (typep (vl::initial-state sm) 'vl::progn-state))))


(test test-tagbody-coalesce-if-nested
  "Test that we can expand nested IF forms."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (if (> a 10)
							  (if (< b 20)
							      (setq b 1)
							      (setq b 2))
							  (setq b 3))
						      second
						      (setq a 1))))))
    (vl::remove-empty-states sm)
    (vl::coalesce-if sm)

    (is (equal (length (vl::state-machine-states sm)) 3))
    (is (typep (vl::initial-state sm) 'vl::progn-state))))


(test test-tagbody-coalesce-if-nested-sm
  "Test that we can expand nested IF forms that contain a nested state machine."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (if (> a 10)
							  (if (< b 20)
							      (setq b 1)
							      (tagbody
							       countdown
								 (if (> a 0)
								     (progn
								       (decf a)
								       (go countdown)))))
							  (setq b 3))
						      (setq c 99)
						      second
						      (setq a 1))))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)
    (vl::coalesce-progn-progn sm)
    (vl::coalesce-if sm)

    (is (equal (length (vl::state-machine-states sm)) 5))
    (is (typep (vl::initial-state sm) 'vl::progn-state))
    (is (null (filter (vl::state-machine-states sm)
		      (rcurry #'typep 'vl::if-state))))))


(test test-tagbody-coalesce-if-shared-arm
  "Test we don't over-coalesce arms."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (if (> a 10)
							  (go third)
							  (progn
							    (setq a 10)
							    (setq b 20)))
						      (setq c 99)
						      (go third)
						      second
						      (incf a)
						      (go first)
						      third
						      (setq b 34)
						      (go first))))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)
    (vl::coalesce-progn-progn sm)
    (vl::coalesce-if sm)
    (vl::remove-unreachable-states sm)

    (is (equal (length (vl::state-machine-states sm)) 2))
    (is (typep (vl::initial-state sm) 'vl::progn-state))
    (is (null (filter (vl::state-machine-states sm)
		      (rcurry #'typep 'vl::if-state))))))


(test test-tagbody-coalesce-case
  "Test we can coalesce CASE forms."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (case a
							(0 12)
							(1 (while (> b 20)
								  (decf b))
							   b)
							(2 45)
							(t (setq a 0)))
						      (setq c 99)
						      second
						      (incf a)
						      (go second))))))

    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)
    (vl::coalesce-progn-progn sm)
    (vl::coalesce-case sm)

    (is (equal (length (vl::state-machine-states sm)) 6))
    (is (typep (vl::initial-state sm) 'vl::progn-state))
    (is (null (filter (vl::state-machine-states sm)
		      (rcurry #'typep 'vl::case-state))))
    (is (not (null (filter (vl::state-machine-states sm)
			   (rcurry #'typep 'vl::if-state)))))))


;; Unreachable states

(test test-tagbody-remove-unreachable-states
  "Test we can remove unreachable states."
  (let ((sm (vl::build-state-machine (vl::expand/vl '(first
						      (setq a 10)
						      (go fourth)

						      ;; this is the unreachable bit
						      second
						      (setq a 89)
						      (go third)
						      third
						      (setq b 0)
						      (go fourth)

						      fourth
						      (setq a 1)
						      (go first))))))
    (vl::remove-empty-states sm)
    (vl::remove-go-through-states sm)
    (vl::coalesce-progn-progn sm)
    (vl::coalesce-if sm)
    (vl::remove-unreachable-states sm)

    (is (= (length (vl::state-machine-states sm)) 2))))


;;; ---------- Transformation ----------

(test test-tagbody-simple-infinite
  "Test we can generate the simplest infinite loop."
  (let ((p (vl::expand/vl '(let (out
				 (counter 1))
			    (declare (type (unsigned-byte 8) out counter))
			    (tagbody
			     initial
			       (go initial))))))

    (vl::typecheck p)
    (is (vl::elaborate-state-machines p))))


(test test-tagbody-simple-looping
  "Test we can generate a loop manually."
  (let ((p (vl::expand/vl '(let (out
				 (counter 1))
			    (declare (type (unsigned-byte 8) out counter))
			    (tagbody
			     count
			       ;; wait while the counter increments around the counter
			       (setq counter (+ counter 1))
			       (if (> counter 0)
				   (go count))

			     blink
			       ;; update the LED
			       (setq out (+ out 1))
			       (go count))))))

    (vl::typecheck p)
    (let ((q (vl::elaborate-state-machines p)))
      (is (contains-form-p '(setq counter (+ counter 1)) q))
      (is (contains-form-p '(setq out (+ out 1)) q)))))


(test test-tagbody-while-looping
  "Test we can generate a loop using WHILE (a nested TAGBODY)."
  (let ((p (vl::expand/vl '(let (out
				 (counter 1))
			    (declare (type (unsigned-byte 8) out counter))
			    (tagbody
			     looping
			       (while (> counter 0)
				      (setq counter (+ counter 1)))

			       (setq out (+ out 1))
			       (go looping))))))

    (vl::typecheck p)
    (let ((q (vl::elaborate-state-machines p)))
      (is (contains-form-p '(setq counter (+ counter 1)) q))
      (is (contains-form-p '(setq out (+ out 1)) q)))))


(test test-tagbody-forever-looping
  "Test we can generate a loop using FOREVER (a nested TAGBODY)."
  (let ((p (vl::expand/vl '(let (out
				 (counter 1))
			    (declare (type (unsigned-byte 8) out counter))
			    (tagbody
			       (forever
				(while (> counter 0)
				       (setq counter (+ counter 1)))

				(setq out (+ out 1))))))))
    (vl::typecheck p)
    (let ((q (vl::transform/vl p)))
      (is (contains-form-p '(setq counter (+ counter 1)) q) )
      (is (contains-form-p '(setq out (+ out 1)) q)))))


(test test-tagbody-following-if
  "Test we pick up forms after an IF."

  (let ((p (vl::expand/vl '(let (a b c)
			    (tagbody
			     rx-idle
			       (setq a 0)
			       (setq b 0)
			       (if (0/= c)
				   (go rx-idle))

			       (setq a 1)
			       (setq b 1)

			     rx-active
			       (setq c 1)
			       (go rx-idle))))))

    (vl::typecheck p)
    (let ((q (vl::elaborate-state-machines p)))
      ;; first state
      (is (contains-form-p '(setq a 0) q))

      ;; continuation of first state
      (is (contains-form-p '(setq a 1) q))

      ;; second state
      (is (contains-form-p '(setq c 1) q)))))


(test test-tagbody-nested-if
  "Test we can handle nested IFs."
  (let ((p (vl::expand/vl '(let (a b c)
			    (declare (type (unsigned-byte 8) a b c))
			    (tagbody
			     rx-check-start
			       (if (0= a)
				   (if (0= b)
				       (progn
					 ;; starting pulse is still zero
					 (setq c 1)
					 (go rx-sample-bits))

				       ;; starting pulse has disappeared, error
				       (go rx-error))

				   (go rx-check-start))

			     rx-sample-bits
			       (setq c 2)
			       (go rx-check-start)

			     rx-error
			       (go rx-error))))))

    (vl::typecheck p)
    (is (contains-form-p '(setq c 1) p))
    (is (contains-form-p '(setq c 2) p))))



(test test-tagbody-nested-in-then-conditional
  "Test we can compile a state machine within the then arm of a conditional."
  (with-new-frame
    (let ((p (vl::expand/vl '(let (a b)
			      (declare (type (unsigned-byte 8) a b))
			      (tagbody
			       initial-state
				 (if a
				     (tagbody
				      s1
					(if (> a b)
					    (progn
					      (setf b (+ b 1))
					      (go s1))
					    (go s2))))
			       s2
				 (setq a (+ a 12))
				 (go initial-state)
			       return-state
				 (incf a)
				 (go jump-state)
			       jump-state
				 (setq a (+ b 1))
				 (if (> a b)
				     (go return-state)))))))

      (vl::typecheck p)
      (let ((q (vl::elaborate-state-machines p)))
	(is (contains-form-p '(setq a (+ a 12)) p))q))))


(test test-tagbody-nested-in-else-conditional
  "Test we can compile a state machine within the else arm of a conditional."
  (with-new-frame
    (let ((p (vl::expand/vl '(let (a b)
			      (declare (type (unsigned-byte 8) a b))
			      (tagbody
			       initial-state
				 (if a
				     (setq a 14)
				     (while (> a b)
					    (incf b)))
				 (setq a (+ a 12))
				 (go jump-state)
			       return-state
				 (incf a)
				 (go initial-state)
			       jump-state
				 (setq a (+ b 1))
				 (if (> a b)
				     (go return-state)))))))

      (vl::typecheck p)
      (let ((q (vl::elaborate-state-machines p)))
	(is (contains-form-p '(setq a (+ a 12)) p))
	(is (contains-form-p '(setq a (+ b 1)) p))))))


(test test-no-state-machine
  "Test elaborating state machines can handle the case of there not being one."
  (is (vl::build-state-machine '((progn
				   (setf a 123)
				   (setf b 0))
				 (setf c 56)))))


(test test-no-state-machine-if
  "Test we handle something that could appear inside a state machine."
  (let ((sm (vl::build-state-machine '((if d (setf a 123) (setf b 0))
				       (setf c 56)))))
    (is (vl::synthesise-state-machine sm))))


(test test-no-state-machine-loop
  "Test we handle a machine with an explicit loop that will be optimised out."
  (let ((sm (vl::build-state-machine '(start
				       (if d (setf a 123))
				       (go start)))))
    (is (vl::synthesise-state-machine sm))))


(test test-state-machine-explicit-case
  "Test we can compile a state macine that itself contains a CASE form."
  (let ((sm (vl::build-state-machine '((progn
					 (case d
					   (1 (setf a 123))
					   (2 (setf b 23))
					   (t (setf a 0)))
					 (setf c 56))))))
    (vl::improve-state-machine sm)
    (is (vl::synthesise-state-machine sm))))


(test test-state-machine-jumps
  "Test we can synthesise a state machine with some looping."
  (let ((sm (vl::build-state-machine '(start
				       (if d
					   (go one)
					   (go two))
				       one
				       (setq a 26)
				       two
				       (setq b 67)
				       (setf c 56)))))
    (vl::improve-state-machine sm)
    (is (vl::synthesise-state-machine sm))))


(test test-state-machine-loops-etc
  "Test we can synthesise a machine with loops and other things,"
  (let ((sm (vl::build-state-machine '(start
				       (setq m 0)
				       (case d
					 (1 (go one))
					 (2 (setq b 999) (go two) (setq b 45))
					 (t (setq a 10)
					  (setq b 76)))
				       one
				       (setq a 26)
				       two
				       (setq b 67)
				       (setf c 56)))))
    (vl::improve-state-machine sm)
    (is (vl::synthesise-state-machine sm))))


(test test-machine-nested-tagbody
  "Test we can handle machines within machine."
  (let* ((p (vl::expand/vl '(start
			     (setq m 0)
			     (case d
			       (1 (go one))
			       (2 (setq b 999) (go two) (setq b 45))
			       (3 (setq b 100))
			       (t (setq a 10)
				(setq b 76)))
			     (setq d 0)
			     one
			     (setq a 26)
			     two
			     (tagbody
			      three
				(setq b 67)
				(setf c 56)
				(go three)))))
	 (sm (vl::build-state-machine p)))
;(vl::remove-simple-jump-states sm)
;(vl::improve-state-machine sm)
    (vl::synthesise-state-machine sm))
  )


(test test-machine-forever
  "Test we can build machines that run forever."
  (let ((p (vl::expand/vl '(let ((a 0))
			    (declare (width 8 a))
			    (forever
			     (while (< a 10)
			      (incf a))
			     (while (< a 20)
			      (incf a 2))
			     (setf a 0)
			     )))))

    (vl::typecheck p)
    (let ((q (transform/vl p)))
      (is (vl::synthesise/vl q)))))


;;; ---------- Realistically-sized examplse ----------

(test test-tagbody-alu
  "Test whether an ALU gets synthesised properly.

This is a RISC-V ALU that should synthesise to a combinatorial
block (i.e., a single state) that keeps running."
  (let* ((p (vl::expand/vl '(let (instr
				  funct3 funct7
				  aluIn1 aluIn2 aluOut shamt)
			     (declare
			      (width 32 instr aluIn1 aluIn2 aluOut)
			      (width 3 funct3)
			      (width 7 funct7)
			      (width 5 shamt))
			     (tagbody
				(forever
				 (case funct3
				   (#2r000
				    (if (logand (bref funct7 5)
						(bref instr 5))
					(setq aluOut (- aluIn1 aluIn2))
					(setq aluOut (+ aluIn1 aluIn2))))

				   (#2r001
				    (setq aluOut (<< aluIn1 shamt)))

				   (#2r010
				    (setq aluOut (< (the 'signed-byte aluIn1)
						    (the 'signed-byte aluIn2)))) ;; signed

				   (#2r011
				    (setq aluOut (< aluIn1 aluIn2))) ;; unsigned

				   (#2r100
				    (setq aluOut (logxor aluIn1 aluIn2)))

				   (#2r101
				    (if (bref funct7 5)
					(setq aluOut (>> (the 'signed-byte aluIn1) shamt)) ;; sign-extended
					(setq aluOut (>> aluIn1 shamt)))) ;; unsigned

				   (#2r110
				    (setq aluOut (logior aluIn1 aluIn2)))

				   (#2r111
				    (setq aluOut (logand aluIn1 aluIn2))))))))))

    (let ((sm (vl::build-state-machine (cdr (cddr p)))))
      (vl::improve-state-machine sm)

      (is (= (length (vl::state-machine-states sm)) 1)))))


(test test-tagbody-instructions
  "Test TAGBODY synthesis of a realistic processor core instruction loop."
  (let ((p (vl::expand/vl '(tagbody
			    instruction-fetch
			    ;; check for reset
			    ;; (when (not (asserted-p reset))
			    ;;   (setq pc 0)
			    ;;   (go instruction-fetch))
			    (setq rd/wr 0)
			    (setq addr pc)

			    instruction-load
			    ;; load and decode the instruction
			    (setq instr read-data)

			    register-fetch
			    ;; fetch registers
			    (setq rs1 (aref register-file rs1Id))
			    (setq rs2 (aref register-file rs2Id))

			    execute
			    (if system-p
				;; system instructions stop the core
				(go stop)

				;; set up load/store memory accesses
				(cond (load-p
				       (setq rd/wr 0)
				       (setq addr load-store-addr))

				      (store-p
				       (setq rd/wr 1)
				       (setq addr load-store-addr)
				       (setq write-mask store-write-mask))

				      (t
				       (go writeback))))

			    load/store-wait
			    ;; perform any load/store operation

			    writeback
			    ;; write-back data to registers
			    (when (and (not (or branch-p store-p))
				       (0/= rdId))
			      (setf (aref register-file rdId) (cond ((or JAL-p JALR-p)
								     (+ pc 4))
								    (LUI-p
								     Uimm)
								    (AUIPC-p
								     (+ pc Uimm))
								    (load-p
								     load-data)
								    (t
								     aluOut))))

			    ;; increment the PC according to the instruction class
			    (let ((next-pc (cond ((and branch-p take-branch-p)
						  (+ pc Bimm))
						 (JAL-p
						  (+ pc Jimm))
						 (JALR-p
						  (make-bitfields (bref alu-plus 31 :end 1) 0))
						 (t
						  (+ pc 4)))))
			      (declare (type (unsigned-byte 32) next-pc))

			      (setq pc next-pc))

			    display
			    ;; write the contents of X11 to the status LEDs
			    (when (= rdId 11)
			      (setq status (bref (aref register-file 11) 4 :width 5)))

			    ;; next cycle
			    (go instruction-fetch)

			    stop
			    ;; system instructions come here and halt the core
			    (go stop)))))



    (let ((sm (vl::build-state-machine (cdr p))))
      (vl::improve-state-machine sm)

      (is (= (length (vl::state-machine-states sm)) 5)))))


(test test-tagbody-lots-of-nesting
  "Test we can avoid synthesising too many states when there are lots of nested IFs."
  (let ((p (vl::expand/vl '(tagbody
			    (forever
			     (if (asserted-p rd/wr)
				 ;; writing
				 (with-bitfields ((b3 8) (b2 8) (b1 8) (b0 8))
				   (aref mem word-addr)

				   (with-bitfields ((d3 8) (d2 8) (d1 8) (d0 8))
				     write-data

				     (when (asserted-p (bref write-mask 0))
				       (setf b0 d0))
				     (when (asserted-p (bref write-mask 1))
				       (setf b1 d1))
				     (when (asserted-p (bref write-mask 2))
				       (setf b2 d2))
				     (when (asserted-p (bref write-mask 3))
				       (setf b3 d3))))

				 ;; reading
				 (setf read-data (aref mem word-addr))))))))

    (let ((sm (vl::build-state-machine (cdr p))))
      (vl::improve-state-machine sm)

      (is (= (length (vl::state-machine-states sm)) 1)))))


(with-new-frame
  (let ((p (vl::expand/vl '(let ((mem (make-array '(256) :element-type '(unsigned-byte 32)))
				 rd/wr word-addr read-data write-data write-mask)
			    (tagbody
			       (if (asserted-p rd/wr)
				   ;; writing
				   (with-bitfields ((b3 8) (b2 8) (b1 8) (b0 8))
				     (aref mem word-addr)

				     (with-bitfields ((d3 8) (d2 8) (d1 8) (d0 8))
				       write-data

				       (if (asserted-p (bref write-mask 0))
					   (setf b0 d0)

					   (if (asserted-p (bref write-mask 1))
					       (setf b1 d1)

					       (if (asserted-p (bref write-mask 2))
						  (setf b2 d2)

						  (if (asserted-p (bref write-mask 3))
						    (setf b3 d3))))))))

				   ;; reading
			       (setf read-data (aref mem word-addr)))))))

    (vl::typecheck p)
    (let ((q (vl::transform/vl p)))
      (vl::synthesise/vl q)
      )))


(with-new-frame
  (let ((p (vl::expand/vl '(let ((mem (make-array '(256) :element-type '(unsigned-byte 32)))
				 rd/wr word-addr read-data write-data write-mask)
			    (tagbody
			       (if (asserted-p rd/wr)
				   ;; writing
				   (with-bitfields ((b3 8) (b2 8) (b1 8) (b0 8))
				     (aref mem word-addr)

				     (with-bitfields ((d3 8) (d2 8) (d1 8) (d0 8))
				       write-data

				       (when (asserted-p (bref write-mask 0))
					 (setf b0 d0))
				       (when (asserted-p (bref write-mask 1))
					 (setf b1 d1))
				       (when (asserted-p (bref write-mask 2))
					 (setf b2 d2))
				       (when (asserted-p (bref write-mask 3))
					 (setf b3 d3))))

				   ;; reading
				   (setf read-data (aref mem word-addr))))))))

    (vl::typecheck p)
    (let ((q (vl::transform/vl p)))
      (vl::synthesise/vl q)
      )
    ))
