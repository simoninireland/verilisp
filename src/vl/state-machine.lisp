;;;; State machine construction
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

(in-package :verilisp/core)
(declaim (optimize debug))


;;; ---------- State representation ----------

;; Abstract state

(defclass state ()
  ((label
    :documentation "The state label."
    :initarg :label
    :initform nil
    :reader label)
   (synthetic-p
    :documentation "Flag indicating that the state is synthetic.

A synthetic state is one that's been created by the compiler as part of
state machine elaboration."
    :initform nil
    :initarg :synthetic-p
    :reader synthetic-p))
  (:documentation "Abstract state in a state machine.

A state is essentially some code that runs in a single clock tick. The states
are threaded together to build the timed logic of the overall machine. The
elaboration of a machine can result in states being coalesced and/or deleted
from the machine."))


(defmethod initialize-instance :after ((s state) &key label in initial-state &allow-other-keys)
  (unless label
    ;; no label given, construct one and mark it as synthetic
    (setf (slot-value s 'label) (gensym))
    (setf (slot-value s 'synthetic-p) t))

  (when in
    ;; automatically add to a state machine, also marking
    ;; it as initial if INITIAL-STATE is non-NIL
    (add-state in s :initial-state initial-state)))


(defgeneric body (state)
  (:documentation "Generate the code for STATE.

All the special forms provide a BODY method to construct code for
the state. This means that machines can be constructed as built,
and the improvements do exactly that: render a machine more
efficient.

Return a list of forms.")
  (:method (state)
    (error 'compiler-error :hint "Unexpected state type")))


(defgeneric following-state-labels (state)
  (:documentation "A list of labels of the states that can follow this state."))


(defgeneric replace-jump-target (state old-label new-label)
  (:documentation "Replace any jumps to OLD-LABEL in STATE with a jump to NEW-LABEL.

This is the basic machinery for rewiring a state machine."))


;; Concrete states

(defclass progn-state (state)
  ((progn-body
    :documentation "The forms in the body of the state.

The body is an implicit PROGN, and is essentially a basic block that can be
run without interfering with other basic blocks."
    :initarg :body
    :initform nil
    :accessor progn-body)
   (successor-state-label
    :documentation "The label of the state this state will fall-through to."
    :initarg :successor-state-label
    :initform nil
    :accessor successor-state-label)
   (embedded-jump-target-state-labels
    :documentation "A list of jump targets from this state.

These capture and maintain the connectivity of the state machine when
states are coalesced. Otherwise there's a danger that states can be
coalesced when they're actually needed.

Because the jumps are embedded they can't be manipulated by (for example)
calls to REPLACE-JUMP-TARGET."
    :initform nil
    :accessor embedded-jump-target-state-labels))
  (:documentation "A basic block, executed like a PROGN."))


(defmethod body ((state progn-state))
  `(,@(if-let ((ssl (successor-state-label state)))
	(list `(go ,ssl)))

    ;; insert the body after the change of state variable,
    ;; in case we want to return it
    ,@(progn-body state)))


(defun empty-state-p (state)
  "Test whether STATE has an empty body."
  (null (progn-body state)))


(defun append-to-body (state form)
  "Append FORM to the body of STATE."
  (appendf (progn-body state) (list form)))


(defmethod following-state-labels ((state progn-state))
  ;; include both the explicit successor and the implicit jumps
  (if-let ((ss (successor-state-label state)))
    (append (embedded-jump-target-state-labels state) (list ss))
    (embedded-jump-target-state-labels state)))


(defmethod replace-jump-target ((state progn-state) old-label new-label)
  ;; don't affect embedded jumps
  (when (eql (successor-state-label state) old-label)
    (setf (successor-state-label state) new-label)))


(defclass if-state (state)
  ((condition
    :documentation "The condition expression."
    :initarg :condition
    :reader if-condition)
   (then-state-label
    :documentation "The label of the \"then\" state chain."
    :initarg :then-state-label
    :accessor then-state-label)
   (else-state-label
    :documentation "The label of the \"else\" state chain."
    :initarg :else-state-label
    :initform nil
    :accessor else-state-label))
  (:documentation "A two-armed conditional."))


(defmethod body ((state if-state))
  `((if ,(if-condition state)
	(go ,(then-state-label state))
	,@(if-let ((esl (else-state-label state)))
	    (list `(go ,esl))))))


(defmethod following-state-labels ((state if-state))
  (list (then-state-label state)
	(else-state-label state)))


(defmethod replace-jump-target ((state if-state) old-label new-label)
  (when (eql (then-state-label state) old-label)
    (setf (then-state-label state) new-label))
  (when (eql (else-state-label state) old-label)
    (setf (else-state-label state) new-label)))


(defclass case-state (state)
  ((condition
    :documentation "The condition expression."
    :initarg :condition
    :reader case-condition)
   (clauses
    :documentation "The list of  clauses.

Each clause is a list consisting of a value and a state label."
    :initarg :clauses
    :accessor clauses))
  (:documentation "A multi-armed guarded conditional."))


(defmethod body ((state case-state))
  (let ((arms (mapcar (lambda (clause)
			(destructuring-bind (val label)
			    clause
			  `(,val (go ,label))))
		      (clauses state))))
    `((case ,(case-condition state)
	 ,@arms))))


(defmethod following-state-labels ((state case-state))
  (mapcar #'cadr (clauses state)))


(defmethod replace-jump-target ((state case-state) old-label new-label)
  (dolist (clause (clauses state))
    (when (eql (cadr clause) old-label)
      (setf (cadr clause) new-label))))


(defclass go-state (state)
  ((jump-target-state-label
    :documentation "The label of the state being jumped to."
    :initarg :jump-target-state-label
    :accessor jump-target-state-label))
  (:documentation "An explicit jump."))


(defmethod body ((state go-state))
  `((go ,(jump-target-state-label state))))


(defmethod following-state-labels ((state go-state))
  (list (jump-target-state-label state)))


(defun jumps-to-label-p (state l)
  "Test whether STATE can jump to a state with the given LABEL."
  (member l (following-state-labels state)))


(defmethod replace-jump-target ((state go-state) old-label new-label)
  (when (eql (jump-target-state-label state) old-label)
    (setf (jump-target-state-label state) new-label)))


;; TODO: This shuld perhaps be more general

(defun passivating-state-p (state)
  "Test whether STATE is passivating.

A machine that enters a passivating state remains there."
  (and (typep state 'go-state)
       (eql (jump-target-state-label state) (label state))))


(defun reentrant-state-p (state)
  "Test whether STATE is reentrant.

A machine may remain in a reentrant state in the next cycle, but might not.

A passivating state is a reentrant state that always remains."
  (member (label state) (following-state-labels state)))


;;; ---------- State machine representation ----------

(defclass state-machine ()
  ((initial-state-label
    :documentation "The label of the initial state of the machine."
    :initform nil
    :accessor initial-state-label)
   (states-alist
    :documentation "A mapping of labels to states."
    :initform nil
    :accessor states-alist))
  (:documentation "A state machine."))


(defun add-state (sm state &key initial-state)
  "Add STATE to machine SM.

The state is not automatically marked as initial even it it's the
first: the initial state needs to be set explicitly using
MARK-AS-INITIAL-STATE."
  (appendf (slot-value sm 'states-alist) (list (list (label state) state)))

  (when initial-state
    (mark-as-initial-state sm state)))


(defun delete-state (sm state &optional force)
  "Delete STATE from machine SM.

This is only safe if there are no references to STATE elsewhere in SM,
excluding self-loops for passivating states. Unsafe actions will result
in a compiler error unless FORCE is non-nil, which is only used when
deleting unreachable states (where the jumps come from inside the
unreachable component)."
  (when (and (not force)
	     (not (null (jump-target-from-labels sm (label state))))
	     (not (and (singleton-jump-target-p sm (label state))
		       (passivating-state-p state))))
    (error 'compiler-error :hint (format nil "Tried to delete a state ~a that is still a jump target" (label state))))

  (setf (states-alist sm)
	(remove-if (lambda (a)
		     (eql (cadr a) state))
		   (states-alist sm))))


(defun update-state (sm new-state)
  "Replace the state in machine SM with the same label as NEW-STATE with NEW-STATE."
  (setf (cadr (assoc (label new-state) (states-alist sm)))
	new-state))


(defun successor-state (sm state)
  "Return the successor state to STATE in machine SM."
  (if-let ((successor-state-label (successor-state-label state)))
    (state-machine-state-labelled sm successor-state-label)))


(defun initial-state (sm)
  "Return the initial state of machine SM."
  (state-machine-state-labelled sm (initial-state-label sm)))


(defun mark-as-initial-state (sm state)
  "Mark state STATE as the initial state of state machine SM."
  (setf (initial-state-label sm) (label state)))


(defun state-machine-states (sm)
  "Return the states of machine SM."
  (mapcar (curry #'state-machine-state-labelled sm)
	  (state-machine-state-labels sm)))


(defun state-machine-state-labels (sm)
  "Return the state labels of machine SM."
  (alist-keys (states-alist sm)))


(defun state-machine-state-labelled (sm label)
  "Return the state of machine SM labelled LABEL.

An UNKNOWN-STATE error is signalled if a state isn't defined."
  (if-let ((a (assoc label (slot-value sm 'states-alist))))
    (cadr a)

    (error 'unknown-state :label label :hint "Make sure state is in scope")))


;; TODO: this badly nees optimising

(defun jump-target-from-labels (sm tl)
  "Return all the state labels of machine SM that can jump to state labelled TL."
  (filter (state-machine-states sm)
	  (lambda (state)
	    (jumps-to-label-p state tl))))


(defun singleton-jump-target-p (sm l)
  "Test whether state labelled L in SM is a singleton target.

Singleton targets are those that are only jumped to from one other state,
which means they can be coalesced. We count being an initial state as a jump
in this context."
  (let ((jls (jump-target-from-labels sm l)))
    (if (eql (label (initial-state sm)) l)
	;; initial state, must be no other jumps
	(null jls)

	;; not initial, must be exactly one jump
	(= (length jls) 1))))


;;; ---------- State machine construction ----------

;;; We elaborate TAGBODY-style state machines in CASE-style machines that
;;; can be directly synthesised. This involes a lot of processing, to identify
;;; states and the appropriate transitions.
;;;
;;; States may also be synthesised if required to ensure dataflow consistency.
;;;
;;; TODO: We'll need to transform any TAGBODY forms in argument
;;; positions before doing this, otrherwise we miss weird uses. That
;;; should be part of a wider transformation that makes all arguments
;;; simple expressions.

;;; TODO: Rewrite this function as a pass (will require more machinery in the DSL)

(defgeneric parse-tagbody-forms-sexp (fun args forms sm current-state exit-state)
  (:documentation "Parse FUN applied to ARGS into state machine SM.

Methods on this function should construct a state machine for
FUN applied to ARGS, integrate it into CURRENT-STATE, and then
proceed to parse FORMS (typically by calling PARSE-TAGBODY-FORMS).

EXIT-STATE is the 'fall-through' state that the form should transition
to when it exits.

Return the entry state created.")
  (:method (fun args forms sm current-state exit-state)
    ;; "normal" form, add to body of current state (which will be a PROGN-STATE)
    (append-to-body current-state (cons fun args))

    ;; continue in current state
    (parse-tagbody-forms forms
			 sm current-state exit-state)))


(defmethod parse-tagbody-forms-sexp ((fun (eql 'tagbody)) args forms sm current-state exit-state)
  (let* ((trailing-state (or (parse-tagbody-forms forms
						  sm nil exit-state)
			     exit-state))
	 (body-state (parse-tagbody-forms args
					  sm current-state trailing-state)))

    body-state))


(defmethod parse-tagbody-forms-sexp ((fun (eql 'progn)) args forms sm current-state exit-state)
  (let* ((trailing-state (or (parse-tagbody-forms forms
						  sm nil exit-state)
			     exit-state))
	 (body-state (parse-tagbody-forms args
					  sm current-state trailing-state)))

    body-state))


(defmethod parse-tagbody-forms-sexp ((fun (eql 'if)) args forms sm current-state exit-state)
  (declare (optimize debug))

  (destructuring-bind (condition then-branch &rest else-branch)
      args

    (let* ((trailing-state (or (parse-tagbody-forms forms
						     sm nil exit-state)
				exit-state))
	   (then-state (parse-tagbody-forms (list then-branch)
					    sm nil trailing-state))

	   (else-state (if else-branch
			   (parse-tagbody-forms else-branch
						sm nil trailing-state)))
	   (new-state (make-instance 'if-state :in sm
					       :condition condition
					       :then-state-label (label then-state)
					       :else-state-label (if else-state
								     (label else-state)
								     (label trailing-state)))))

      ;; link the current state (if there is one) to the new state
      (when current-state
	(setf (successor-state-label current-state) (label new-state)))

      new-state)))


(defmethod parse-tagbody-forms-sexp ((fun (eql 'case)) args forms sm current-state exit-state)
  (declare (optimize debug))

  (destructuring-bind (condition &rest cases)
      args

    (let* ((trailing-state (or (parse-tagbody-forms forms sm nil exit-state)
			       exit-state))
	   (arms (mapcar (lambda (form)
			   (declare (optimize debug))
			   (destructuring-bind (val &rest arm-body)
			       form

			     (let ((s (parse-tagbody-forms (list (with-implicit-progn
								   arm-body))
							   sm nil trailing-state)))
			       (list val (label s)))))
			 cases))
	   (new-state (make-instance 'case-state :in sm
						 :condition condition
						 :clauses arms)))

      ;; link the current state (if there is one) to the new state
      (when current-state
	(setf (successor-state-label current-state) (label new-state)))

      new-state)))


(defun chew-unreachable-code (current-state forms)
  "Chew-up any unreachable code in CURRENT-STATE from FORMS.

Forms are deleted until either FORMS is exhausted or we hit
a state marker. An UNREACHABLE-CODE warning is signalled if code
is skipped."
  (when (not (or (null forms)
		 (state-label-p (car forms))))
    ;; next form does not start a new state, and so is unreachable
    ;; report against the offending (unreachable) form, not the current form
    (with-current-form (car forms)
      (warn 'unreachable-code :label (label current-state)
			      :hint "Check the logic"))

    ;; skip to the next state marker
    (do ()
	((or (null forms)
	     (state-label-p (car forms)))
	 forms)
      (setq forms (cdr forms))))

  ;; return the remaining forms (if any)
  forms)


(defmethod parse-tagbody-forms-sexp ((fun (eql 'go)) args forms sm current-state exit-state)
  (let* ((label (car args))
	 (new-state (make-instance 'go-state :in sm
					     :jump-target-state-label label)))

    ;; link the current state (if there is one) to the new state
    (when current-state
      (setf (successor-state-label current-state) (label new-state)))

    ;; skip any unreachable code on this path, and continue parsing from there
    (if-let ((newforms (chew-unreachable-code current-state forms)))
      (parse-tagbody-forms newforms
			   sm nil exit-state))

    new-state))


(defun parse-tagbody-forms (forms sm current-state exit-state)
  "Parse FORMS as the body of a TAGBODY into state machine SM.

The FORMS are built into CURRENT-STATE until there is a state
change. If a state falls-through, it lands in EXIT-STATE.

Return the entry state created."
  (declare (optimize debug))

  (if (null forms)
      ;; no more forms to process
      (progn
	(if current-state
	    (progn
	      (when exit-state
		;; we have a current state
		(setf (successor-state-label current-state) (label exit-state))))

	    (when exit-state
	      ;; we don't have a current state, create one
	      (let ((jump-state (make-instance 'progn-state :in sm)))
		(setf (successor-state-label jump-state) (label exit-state))
		(setq current-state jump-state)))))

      ;; forms to do
      (destructuring-bind (form &rest rest)
	  forms

	(with-current-form form
	  (if (state-label-p form)
	      ;; new state marker
	      (let ((new-state (make-instance 'progn-state :label form :in sm)))
		(when current-state
		  ;; link current state to new state
		  (setf (successor-state-label current-state) (label new-state)))

		;; use this new state as the current state going forward
		(setq current-state new-state)
		(parse-tagbody-forms rest sm new-state exit-state))

	      ;; executable form
	      (progn
		(unless current-state
		  ;; no curent state, create one to hold the form
		  (setf current-state (make-instance 'progn-state :in sm)))

		(if (listp form)
		    ;; handle sexp
		    (destructuring-bind (fun &rest args)
			form
		      (parse-tagbody-forms-sexp fun args
						rest
						sm current-state exit-state))

		    (progn
		      ;; singleton form that isn't a state marker
		      (append-to-body current-state form)
		      (parse-tagbody-forms rest sm current-state exit-state))))))

	current-state)))


;; TODO: Don't use PASSIVATING-STATE as a label once debugged

(defun build-state-machine (forms)
  "Parse FORMS as the body of a TAGBODY, building a state machine.

The resulting machine is necessarily 'top-level', not contained in
another machine. It has a passivating state added to the end, which it
will remain in if it ever gets to that point. This allows machines to
be built that run once and then stop, and makes the semantics of
machines-within-machines cleaner. Use explicit GO forms, or looping
macros like FOREVER, to keep the machine running."
  (declare (optimize debug))

  (let* ((sm (make-instance 'state-machine))
	 (initial-state (make-instance 'progn-state :in sm :initial-state t))
	 (final-state (make-instance 'go-state :in sm :label (gensym "passivating-state"))))

    ;; parse with a final passivating state
    (parse-tagbody-forms forms sm initial-state final-state)

    ;; make the final state jump to itself
    (let ((final-label (label final-state)))
      (setf (jump-target-state-label final-state) final-label))

    ;; check for unlinked states
    (if-let ((ss (filter (state-machine-states sm)
			 (lambda (state)
			   (let ((fs (following-state-labels state)))
			     (or (null fs)
				 (member nil fs)))))))
      (error 'compiler-error :hint (format nil "States have missing jump labels: ~a"
					   (mapcar #'label ss))))

    ;; return the machine
    sm))


;;; ---------- State machine improvement ----------

(defun remove-empty-states (sm)
  "Remove any empty states.

Empty states can be created in several ways, some of which are legal,
especially in generated code. So we allow them to be created by
BUILD-STATE-MACHINE and then remove them."
  (declare (optimize debug))

  (let ((states (state-machine-states sm)))
    (dolist (state states)

      (when (and (typep state 'progn-state)
		 (empty-state-p state))

	(let ((sl (label state))
	      (ssl (successor-state-label state)))
	  ;; replace all states that target us with our successor
	  ;; (which we must have)
	  (dolist (s (jump-target-from-labels sm sl))
	    (log:debug "Replacing jump to empty state ~a from state ~a with jump to state ~a"
		       sl (label s) ssl)
	    (replace-jump-target s sl ssl))

	  ;; rewrite the initial state if that's the one that's been removed
	  (when (eql (initial-state-label sm) sl)
	    (log:debug "Initial state changed from state ~a to state ~a" sl ssl)
	    (setf (initial-state-label sm) ssl))

	  ;; delete the state from the machine
	  (log:debug "Removed empty state ~a" sl)
	  (delete-state sm state))))))


(defun remove-go-through-states (sm)
  "Remove GO states.

These can always be replaced by rewriting the jump to the state
with the state's target."
  (flet ((jump-through-go (state)
	   ;; rewrite all jumps to the GO state
	   (let ((go-state-label (label state))
		 (target-state-label (jump-target-state-label state)))
	     (dolist (s (jump-target-from-labels sm go-state-label))
	       (log:debug "Replacing jump to jump state ~a from state ~a with direct jump to state ~a"
			  go-state-label (label s) target-state-label)
	       (replace-jump-target s go-state-label target-state-label))

	     ;; rewrite the initial state if its been rewritten
	     (when (eql (initial-state-label sm) go-state-label)
	       (log:debug "Initial state is now state ~a" target-state-label)
	       (setf (initial-state-label sm) target-state-label))

	     ;; delete the redundant state
	     (log:debug "Removed jump-through state ~a" go-state-label)
	     (delete-state sm state))))

    ;; remove all GO states that aren't passivating
    (let ((go-states (filter (state-machine-states sm)
			     (lambda (s)
			       (and (typep s 'go-state)
				    (not (passivating-state-p s)))))))
      (dolist (state go-states)
	(jump-through-go state)))))


(defun coalesce-progn-progn (sm)
  "Coalesce adjacent PROGN states in SM where possible."
  (declare (optimize debug))

  (flet ((coalesce-progn (state)
	   (let* ((ss (successor-state sm state))
		  (sl (label state))
		  (ssl (label ss)))

	     ;; add the body of the successor to the state's body
	     (log:debug "Appended body of state ~a to state ~a" ssl sl)
	     (mapc (curry #'append-to-body state) (progn-body ss))

	     ;; change the successor to the successor's successor
	     (log:debug "Changed successor of state ~a to state ~a" sl (successor-state-label ss))
	     (setf (successor-state-label state)
		   (successor-state-label ss))

	     ;; change any jumps to the successor to jump to the state
	     (dolist (s (jump-target-from-labels sm ssl))
	       (log:debug "Replacing jump to coalesced state ~a from state ~a with jump to state ~a"
			  ssl (label s) sl)
	       (replace-jump-target s ssl sl))

	     ;; union any embedded jump targets
	     (unionf (embedded-jump-target-state-labels state)
		     (embedded-jump-target-state-labels ss))

	     ;; delete the coalesced state
	     (log:debug "Removed coalesced state ~a" ssl)
	     (delete-state sm ss))))

    ;; select adjacent PROGN states for which the second state is
    ;; not a target of any other jump
    ;; TODO: If we have dependencies, we can probably remove the restriction
    ;; on states being synthetic
    (let ((progn-progn-states (filter (state-machine-states sm)
				      (lambda (s)
					(and (typep s 'progn-state)
					     (if-let ((ss (successor-state sm s)))
					       (and (typep ss 'progn-state)
						    (synthetic-p ss)
						    (singleton-jump-target-p sm (label ss)))))))))

      ;; colasce the bodies of the PROGNs
      (dolist (state progn-progn-states)
	(coalesce-progn state)))))


(defun coalesce-if (sm)
  "Coalesce the arms of an IF state if possible.

The IF state becomes a PROGN state containing the appropriate IF form."
  (declare (optimize debug))

  (labels ((if-to-progn (state)
	     (declare (optimize debug))

	     (let* ((tl (then-state-label state))
		    (ts (state-machine-state-labelled sm tl))
		    (el (else-state-label state))
		    (es (state-machine-state-labelled sm el)))

	       ;; expand conditional arms
	       ;; (This relies on the label of the arm state not changing)
	       ;; TODO: Do the same for CASE forms?
	       (when (and (typep ts 'if-state)
			  (singleton-jump-target-p sm tl))
		 (setq ts (if-to-progn ts)))
	       (when (and (typep es 'if-state)
			  (singleton-jump-target-p sm el))
		 (setq es (if-to-progn es)))

	       ;; check for possible coalescence
	       (let* ((tt (and (singleton-jump-target-p sm tl)
			       (typep ts 'progn-state)
			       (not (reentrant-state-p ts))))
		      (et (and (singleton-jump-target-p sm el)
			       (typep es 'progn-state)
			       (not (reentrant-state-p es))))
		      (same-trailing-state (let ((sts (if tt
							  (successor-state-label ts)
							  tl)))
					     (if (eql (if et
							  (successor-state-label es)
							  el)
						      sts)
						 sts))))
		 (log:debug "Then arm state ~a of condition ~a (state ~a) ~a be coalesced"
			    tl (if-condition state) (label state) (if tt "can" "cannot"))
		 (log:debug "Else arm state ~a of condition ~a (state ~a) ~a be coalesced"
			    el (if-condition state) (label state) (if et "can" "cannot"))
		 (when same-trailing-state
		   (log:debug "Arms fall through to the same state (state ~a)" same-trailing-state))

		 ;; construct the body code
		 (let* ((tform (if same-trailing-state
				   (if tt
				       (progn-body ts))
				   (if tt
				       (body ts)
				       `((go ,tl)))))
			(eform (if same-trailing-state
				   (if et
				       (progn-body es))
				   (if et
				       (body es)
				       `((go ,el)))))
			(cform `((if ,(if-condition state)
				     ,(with-implicit-progn
					tform)
				     ,(with-implicit-progn
					eform))))

			;; do not create new state :in sm as it will
			;; be added by UPDATE-STATE below
			(new-state (make-instance 'progn-state
						  :label (label state)
						  :synthetic-p  (synthetic-p state)
						  :body cform
						  :successor-state-label same-trailing-state)))

		   ;; change the IF to a PROGN
		   ;; Since all links between states go via labels, this avoids
		   ;; the need to REPLACE-JUMP-TARGET and then DELETE-STATE
		   (update-state sm new-state)

		   ;; delete any now-unneeded arm states, and mark any embedded jump targets
		   (if tt
		       (progn
			 (unionf (embedded-jump-target-state-labels new-state)
				 (set-difference (following-state-labels ts) (safe-list same-trailing-state)))
			 (log:debug "Removed coalesced then arm state ~a" tl)
			 (delete-state sm ts))

		       ;; retain the then arm as an embedded jump target
		       (unionf (embedded-jump-target-state-labels new-state)
			       (set-difference (list tl) (safe-list same-trailing-state))))
		   (if et
		       (progn
			 (unionf (embedded-jump-target-state-labels new-state)
				 (set-difference (following-state-labels es) (safe-list same-trailing-state)))
			 (log:debug "Removed coalesced else arm state ~a" el)
			 (delete-state sm es))

		       ;; retain the else arm as an embedded jump target
		       (unionf (embedded-jump-target-state-labels new-state)
			       (set-difference (list el) (safe-list same-trailing-state))))

		   ;; return the new state
		   new-state)))))

    (let ((if-states (filter (state-machine-states sm)
			     (lambda (state)
			       (typep state 'if-state)))))

      ;; coalesce all the IF states, accounting for the fact that
      ;; some may be pre-coalesced if they're directly nested in other
      ;; IF states
      (dolist (state if-states)
	(if (typep state 'if-state)
	    (if-to-progn state))))))


(defun coalesce-case (sm)
  "Coalesce the clauses of a CASE state where possible.

The CASE state becomes a PROGN state containing the aporpriate CASE form."
  (labels ((case-to-progn (state)
	     (declare (optimize debug))

	     ;; expand conditional arms to triple (val ns expanded-p)
	     (let* ((expanded-arms-alist (mapcar (lambda (a)
						   (destructuring-bind (val l)
						       a
						     (let* ((s (state-machine-state-labelled sm l))
							    (ns (if (and (typep s 'case-state)
									 (singleton-jump-target-p sm l))
								    (case-to-progn s)
								    s))
							    (nt (and (singleton-jump-target-p sm (label ns))
								     (typep ns 'progn-state))))
						       (log:debug "Arm in state ~a for value ~a (state ~a) ~a be coalesced"
								  (label s) val (label state)
								  (if nt "can" "cannot"))

						       (list val ns nt))))
						(clauses state)))

		    ;; constructed code
		    (coalesced-arms (mapcar (lambda (a)
					      (destructuring-bind (val ns expanded-p)
						  a
						`(,val
						  ,@(if expanded-p
							(body ns)
							`((go ,(label ns)))))))
					    expanded-arms-alist))
		    (cform `((case ,(case-condition state)
			       ,@coalesced-arms)))

		    ;; do not create new state :in sm as it will
		    ;; be added by UPDATE-STATE below
		    (new-state (make-instance 'progn-state
					      :label (label state)
					      :synthetic-p  (synthetic-p state)
					      :body cform)))


	       ;; change the CASE to a PROGN
	       (update-state sm new-state)

	       ;; delete any now-unneeded arm states, and mark any embedded jump targets
	       (dolist (arm expanded-arms-alist)
		 (destructuring-bind (val ns expand-p)
		     arm
		   (declare (ignore val))

		   (if expand-p
		       (progn
			 (unionf (embedded-jump-target-state-labels new-state)
				 (following-state-labels ns))
			 (log:debug "Removed coalesced CASE arm state ~a" (label ns))
			 (delete-state sm ns))

		       ;; retain the arm as an embedded jump target
		       (appendf (embedded-jump-target-state-labels new-state) (list (label ns))))))

	       ;; return the new state
	       new-state)))

     (let ((case-states (filter (state-machine-states sm)
				(lambda (state)
				  (typep state 'case-state)))))

      ;; coalesce all the CASE states, accounting for the fact that
      ;; some may be pre-coalesced if they're directly nested in other
      ;; IF states
      (dolist (state case-states)
	(if (typep state 'case-state)
	    (case-to-progn state))))))


(defun remove-unreachable-states (sm)
  "Remove states of machine SM that are unreachable.

A state is unreachable if a traverse of the machine starting from its
initial state does not reach it."
  (declare (optimize debug))

  (let (visited
	to-visit)

    (labels ((visit (l)
	       (let ((state (state-machine-state-labelled sm l)))
		 ;; mark state as visited
		 (log:debug "State ~a marked as reachable" l)
		 (appendf visited (list l))

		 (let* ((fs (following-state-labels state))
			(vs (set-difference fs (union visited to-visit))))
		   (unless (null vs)
		     ;; mark the new nodes to be visited
		     (log:debug "Queueing ~a to be visited" vs)
		     (appendf to-visit vs))

		   (unless (null to-visit)
		     ;; visit the next node
		     (let ((v (pop to-visit)))
		       (visit v)))))))

      ;; traverse the tree starting from the initial state
      (visit (initial-state-label sm))

      ;; remove all states that have not been visited
      (let ((unreachable (set-difference (state-machine-state-labels sm) visited)))
	(dolist (l unreachable)
	  (let ((s (state-machine-state-labelled sm l)))

	    ;; warn about unreachable states, but not about passivating
	    ;; states (which are correctly unreachable in "forever"
	    ;; machines
	    (unless (and (typep s 'go-state)
			 (eql (jump-target-state-label s)
			      (label s)))
	      (warn 'unreachable-state :label l :hint "Check the state machine's logic"))

	    (log:debug "Removed unreachable state ~a" l)
	    (delete-state sm s t)))))))


;; TODO: Allow non-removal of explicitly-named states, even if they're redundant,
;; so that we don't affect timing where it's critical

;; TODO: Maybe also have a mode that doesn't introduce states and just uses
;; the explicit ones in the source code, for timing-sensitive bits?

(defun improve-state-machine (sm)
  "Improve the machine SM.

This attempts to minimise the number of states in the machine and
reduce the number of jumps. The resulting machine is neither provably
minimal nor provably optimal, hence the function name. It should
however behave exactly as the original apart from having improved
timing behaviour."
  ;; remove any empty states
  (remove-empty-states sm)

  ;; remove GO states that are to further GOs
  (remove-go-through-states sm)

  ;; coalesce states
  (coalesce-progn-progn sm)   ;; first time for explicit adjacent PROGNs
  (coalesce-if sm)
  (coalesce-case sm)
  (coalesce-progn-progn sm)   ;; again to coalesce any coalesced conditionals

  ;; remove any unreachable states
  (remove-unreachable-states sm)

  ;; return the (hopefully) improved machine
  sm)


;;; ---------- State machine synthesis ----------

(defun synthesise-state-machine (sm)
  "Generate the code for machine SM.

Return the name of the state variable and the body of the constructed machine."
  (declare (optimize debug))

  (let* ((states (state-machine-states sm))
	 (state-labels (state-machine-state-labels sm))
	 (initial-state-label (initial-state-label sm)))

    (if (= (length states) 1)
	;; this is a combinatorial block, so turn it into a PROGN with
	;; no state variable
	(list nil
	      `(progn
		 ,@(body (car states))))

	;; otherwise it's a full machine

	;; TODO: This may need to be more global, for example using symbols
	;; that get compiled to integers?

	(let* ((label-decls (mapcar (lambda (label index)
				      `(,label ,index))
				    state-labels
				    (iota (length state-labels))))
	       (declaration `(declare (as constant ,@state-labels)
				      (ignorable ,@state-labels)))
	       (clauses (mapcar (lambda (label state)
				  `(,label
				    ,@(body state)))
				state-labels
				states)))

	  (with-gensyms (state-variable)
	    (let ((q (add-frames `(let ,label-decls
				    ,declaration

				    ;; state variable
				    (let ((,state-variable ,initial-state-label))
				      (declare (type (unsigned-byte ,(bits-for-integer (length state-labels))) ,state-variable)
					       (as register ,state-variable)
					       (synthetic ,state-variable)
					       (assigned-at-declaration ,state-variable))

				      (case ,state-variable
					,@clauses))))))

	      ;; return the state variable and the machine over it
	      (list state-variable q)))))))


;;; ---------- TAGBODY ----------

(defun state-label-p (form)
  "Test whether FORM is a new state label.

This simply tests whether FORM is a symbol."
  (symbolp form))


(defun extract-states (forms)
  "Extract the states from FORMS.

Return a list of lists, each element being a state label and the
corresponding state body."
  (flet ((extract-state (states form)
	   (if (state-label-p form)
	       ;; new state
	       (cons (list form) states)

	       (progn
		 ;; check whether we have an unlabelled initial state
		 (when (null states)
		   ;; construct a new state
		   (setq states (list (list (gensym)))))

		 ;; add form to current state
		 (let* ((current-state (car states))
			(current-body (cdr current-state)))
		   (if (null current-body)
		       (setf (cdr current-state) (list form))
		       (setf (cdr (last current-body)) (list form)))
		   states)))))

    (reverse (foldr #'extract-state forms '()))))


(defpassmethod compute-type (tagbody &rest body)
  (declare (optimize debug))

  (let* ((states (extract-states body))
	 (state-labels (mapcar #'car states))
	 (state-bodies (mapcar #'cdr states)))

    (with-new-frame
      ;; add labels to frame
      (dolist (n state-labels)
	(declare-variable n '((as label)
			      (ignorable t))))

      ;; compute-type the bodies
      (dolist (b state-bodies)
	(compute-type (with-implicit-progn b)))

      ;; tagbody doesn't return a value (yet)
      t)))


(defpassmethod read-variables (tagbody &rest body)
  (foldr (lambda (deps form)
	   (if (state-label-p form)
	       deps
	       (union deps (read-variables form))))
	 body '()))


(defpassmethod compute-dependencies (tagbody &rest body)
  (let* ((states (extract-states body))
	 (state-bodies (mapcar #'cdr states)))

    ;; compute-type the bodies
    (dolist (b state-bodies)
      (compute-dependencies (with-implicit-progn b)))))


(defun elaborate-go-forms (sm state-variable form)
  "Elaborate the GO forms in FORMS

This adds a frame with variables holding the state machine SM and its STATE-VARIABLE
that are used to elaborate GO forms.

STATE-VARIABLE will be NIL if FORM is combinatorial, and therefore has no states
to record."
  (let ((p (add-frames `(let ((tagbody-state-machine ,sm)
			      (tagbody-state-variable ,state-variable))
			  ,form))))

    ;; elaborate the GO forms in the state machine
    ;; We remove the outer environment so that the state
    ;; variable and state machine variables aren't propagated
    (log:debug "Elaborating GO forms in state machine")
    (caddr (elaborate-state-machines p))))


(defpassmethod elaborate-state-machines (tagbody &rest body)
  (declare (optimize debug))

  (destructuring-bind (newbody newenv)
      (float-let-blocks (with-implicit-tagbody
			  body))

    (destructuring-bind (newfun &rest newargs)
	newbody

      (unless (eql newfun 'tagbody)
	(error 'compiler-error "Incorrectly floated LET blocks in TAGBODY"))

      ;; we hold on to the NEWENV frame because it contains all the
      ;; information we've already extracted about the variables --
      ;; and these were the only ones in scope when the code was
      ;; analysed, with others being created by
      ;; SYNTHESISE-STATE-MACHINE, which adds the necessary frames,
      ;; types, and representations directly

      ;; improve the state machine
      (let ((sm (build-state-machine newargs)))
	(let ((originally (length (state-machine-states sm))))
	  (improve-state-machine sm)

	  (let ((finally (length (state-machine-states sm))))
	    (if (/= originally finally)
		(log:debug "Improving the state machine removes ~a states (~a -> ~a)"
			   (- originally finally) originally finally))))

	(destructuring-bind (state-variable synth)
	    (synthesise-state-machine sm)

	  (let ((q (elaborate-go-forms sm state-variable synth)))
	    (if (and newenv
		     (not (null (get-frame-names newenv))))
		;; wrap the floated variables around the state machine
		`(let ,newenv
		   ,q)

		;; no locally-declared variables in body
		q)))))))


;;; ---------- GO ----------

(defpassmethod compute-type (go label)
  ;; ensure label is in scope
  (unless (variable-declared-p label)
    (error 'unknown-state :label label :hint "Ensure the state label is in scope"))

  ;; GO doesn't really have a type
  t)


(defpassmethod compute-dependencies (go label)
  (declare (ignore label))
  nil)


(defpassmethod read-variables (go label)
  (declare (ignore label))
  '())


(defpassmethod elaborate-state-machines (go label)
  (if-let ((state-variable (get-initial-value 'tagbody-state-variable :default nil))
	   (sm (get-initial-value 'tagbody-state-machine)))
    ;; we have a state machine
    `(setq ,state-variable ,label)

    ;; the state machine has been optimised away, remove the GO
    (log:debug "Elided GO to state ~a" label)))
