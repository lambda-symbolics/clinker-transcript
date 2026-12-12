(in-package #:clinker-transcript)

;;;; -- Call and Output Reconciliation --

(defclass missing-output-repair ()
  ((call
    :initarg       :call
    :reader        missing-output-repair-call
    :documentation "The shared function-call item whose output is missing.")
   (call-id
    :initarg       :call-id
    :reader        missing-output-repair-call-id
    :documentation "The nonempty call identifier to use for the repair output."))
  (:documentation "An intent to publish an output for an interrupted function call."))

(defclass reconciliation ()
  ((entries
    :initarg       :entries
    :reader        reconciliation--entries
    :documentation "Ordered item references interspersed with repair intents.")
   (repairs
    :initarg       :repairs
    :reader        reconciliation--repairs
    :documentation "The missing-output intents in call order."))
  (:documentation "A validated, read-only call/output projection plan.

Planning has no publication effects. The host chooses when and how to persist
repairs, then materializes a replacement projection."))

(define-condition reconciliation-error (projection-error)
  ((call-id
    :initarg       :call-id
    :initform      nil
    :reader        reconciliation-error-call-id
    :documentation "The affected call identifier, when one is available."))
  (:documentation "Invalid call/output history or an invalid supplied repair.")
  (:report (lambda (condition stream)
             (format stream "Invalid transcript reconciliation (~A)~@[ for call ~S~]."
                     (projection-error-reason condition)
                     (reconciliation-error-call-id condition)))))

(defun function-call-output-item-p (item)
  "Return true when ITEM is a Responses function-call output."
  (and (json-object-p item)
       (equal (json-get item "type") "function_call_output")))

(defun normalize-call-identifiers (items &key occupied-p conflicting-call-p)
  "Normalize call identifiers in the finite sequence ITEMS in place.

OCCUPIED-P tests identifiers already named by the host. CONFLICTING-CALL-P
recognizes incoming calls that conflict with host history; a host may allow an
existing request-local call to be promoted without renaming it. Both callbacks
are read-only. The caller supplies exclusion against concurrent history changes.
Reserve all original call and reference identifiers before assigning suffixes,
starting at -2. Reject repeated call objects and ambiguous references before
mutation. Return an equal hash table mapping each rewritten original identifier
to its last replacement. No item is changed until all planning succeeds."
  (projection--validate-items items)
  (let ((provider-identifiers (make-hash-table :test #'equal))
        (reserved-identifiers (make-hash-table :test #'equal))
        (call-counts          (make-hash-table :test #'equal))
        (call-objects         (make-hash-table :test #'eq))
        (mapping              (make-hash-table :test #'equal))
        (rewrites             nil))
    (labels ((identifier (item)
               (when (json-object-p item) (json-get item "call_id")))

             (available-p (candidate)
               (and (not (gethash candidate provider-identifiers))
                    (not (gethash candidate reserved-identifiers))
                    (not (and occupied-p (funcall occupied-p candidate)))))

             (unused-identifier (call-id)
               (if (available-p call-id)
                   call-id
                   (loop for suffix from 2
                         for candidate = (format nil "~A-~D" call-id suffix)
                         when (available-p candidate) return candidate))))
      (map nil
           (lambda (item)
             (let ((call-id (identifier item)))
               (when (non-empty-string-p call-id)
                 (setf (gethash call-id provider-identifiers) t)
                 (when (function-call-item-p item)
                   (when (gethash item call-objects)
                     (error 'reconciliation-error :reason ':repeated-call-object
                            :item item :call-id call-id))
                   (setf (gethash item call-objects) t)
                   (incf (gethash call-id call-counts 0))))))
           items)
      (map nil
           (lambda (item)
             (let ((call-id (identifier item)))
               (when (and (non-empty-string-p call-id)
                          (not (function-call-item-p item))
                          (> (gethash call-id call-counts 0) 1))
                 (error 'reconciliation-error :reason ':ambiguous-call-reference
                        :item item :call-id call-id))))
           items)
      (map nil
           (lambda (item)
             (let ((call-id (identifier item)))
               (when (and (non-empty-string-p call-id) (function-call-item-p item))
                 (let ((replacement
                         (when (or (gethash call-id reserved-identifiers)
                                   (and conflicting-call-p (funcall conflicting-call-p item)))
                           (unused-identifier call-id))))
                   (setf (gethash (or replacement call-id) reserved-identifiers) t)
                   (when replacement
                     (setf (gethash call-id mapping) replacement)
                     (push (cons item replacement) rewrites))))))
           items)
      (map nil
           (lambda (item)
             (let* ((call-id     (identifier item))
                    (replacement (and (non-empty-string-p call-id)
                                      (not (function-call-item-p item))
                                      (gethash call-id mapping))))
               (when replacement (push (cons item replacement) rewrites))))
           items)
      (dolist (rewrite (nreverse rewrites))
        (setf (gethash "call_id" (first rewrite)) (rest rewrite))))
    mapping))

(defun validate-function-call (item &key preceding-items)
  "Return ITEM after rejecting an absent or repeated function-call identifier.

PRECEDING-ITEMS is a finite sequence of earlier transcript items. Non-call items
are accepted unchanged. Validate a live call before publishing its durable record."
  (when (function-call-item-p item)
    (projection--validate-items preceding-items)
    (let ((call-id (reconciliation--call-id item)))
      (when (find-if (lambda (previous)
                       (and (function-call-item-p previous)
                            (equal call-id (json-get previous "call_id"))))
                     preceding-items)
        (error 'reconciliation-error :reason ':duplicate-call
               :item item :call-id call-id))))
  item)

(defun projection-validate-function-call (projection item)
  "Return ITEM after rejecting an absent call identifier or one PROJECTION already holds.

This is VALIDATE-FUNCTION-CALL with PROJECTION's items as the preceding items,
answered in constant time from an index the projection keeps as items are
appended or replaced. The caller provides the same exclusion as for appends."
  (when (function-call-item-p item)
    (let ((call-id (reconciliation--call-id item)))
      (when (nth-value 1 (gethash call-id (projection-state-calls (projection--state projection))))
        (error 'reconciliation-error :reason ':duplicate-call
                                     :item item :call-id call-id))))
  item)

(defun reconcile-items (items &key repaired-output-p preserve-order-p)
  "Return a reconciliation plan for finite item sequence ITEMS.

Preserve item identity and non-tool order. Place each contiguous call group
before its outputs in call order, retaining orphan outputs at their original
positions. Detect duplicate calls and outputs before constructing any repairs.

With PRESERVE-ORDER-P, an output that already follows its call keeps its
position, so a reloaded transcript reproduces the history a provider already
received. Outputs recorded before their call, missing outputs, and host repair
outputs, which REPAIRED-OUTPUT-P recognizes and which were first projected
directly after their call, are placed after the call group.

REPAIRED-OUTPUT-P, when supplied, recognizes a host's durable repair output.
Tolerate exactly one later output only when the first output follows its call
and this predicate accepts that first output. Keep the first output because
subsequent history may have been produced from it. Never mutate ITEMS."
  (projection--validate-items items)
  (let ((source (coerce items 'list)))
    (multiple-value-bind (calls outputs outputs-after-call)
        (reconciliation--index source repaired-output-p)
      (flet ((in-place-p (call-id)
               "Return true when CALL-ID's recorded output keeps its position."
               (let ((output (gethash call-id outputs)))
                 (and preserve-order-p
                      output
                      (gethash call-id outputs-after-call)
                      (not (and repaired-output-p
                                (funcall repaired-output-p output)))))))
        (let ((ordered   (structlisp:make-deque))
              (repairs   (structlisp:make-deque))
              (remaining source))
          (loop while remaining
                for item = (pop remaining)
                do (cond
                     ((function-call-output-item-p item)
                      (let ((call-id (reconciliation--call-id item)))
                        (when (or (not (gethash call-id calls))
                                  (and (eq item (gethash call-id outputs))
                                       (in-place-p call-id)))
                          (structlisp:deque-push-back ordered item))))
                     ((function-call-item-p item)
                      (let ((group (structlisp:make-deque)))
                        (structlisp:deque-push-back group item)
                        (loop while (and remaining
                                         (function-call-item-p (first remaining)))
                              do (structlisp:deque-push-back group (pop remaining)))
                        (let ((group-items (structlisp:deque->list group)))
                          (structlisp:deque-append ordered group-items)
                          (dolist (call group-items)
                            (let* ((call-id (reconciliation--call-id call))
                                   (output  (gethash call-id outputs)))
                              (cond
                                ((null output)
                                 (let ((repair (make-instance 'missing-output-repair
                                                              :call    call
                                                              :call-id call-id)))
                                   (structlisp:deque-push-back repairs repair)
                                   (structlisp:deque-push-back ordered repair)))
                                ((not (in-place-p call-id))
                                 (structlisp:deque-push-back ordered output))))))))
                     (t
                      (structlisp:deque-push-back ordered item))))
          (make-instance 'reconciliation
                         :entries (structlisp:deque->list ordered)
                         :repairs (structlisp:deque->list repairs)))))))

(defun reconciliation-repairs (reconciliation)
  "Return a fresh list of RECONCILIATION's repair intents in call order."
  (copy-list (reconciliation--repairs reconciliation)))

(defun reconciliation-items (reconciliation &key repair-output)
  "Return the planned items, resolving each intent with REPAIR-OUTPUT.

REPAIR-OUTPUT receives one missing-output-repair and must return a matching
function-call output after any required publication. Validate its result before
including it. With no callback, signal an unresolved repair and offer USE-OUTPUT.

A failed callback does not change the plan. If publication partly succeeded,
rebuild the plan from the host's durable state before retrying."
  (mapcar
   (lambda (entry)
     (if (typep entry 'missing-output-repair)
         (let ((output
                 (if repair-output
                     (funcall repair-output entry)
                     (restart-case
                         (error 'reconciliation-error
                                :reason  ':missing-output
                                :item    (missing-output-repair-call entry)
                                :call-id (missing-output-repair-call-id entry))
                       (use-output (output)
                         :report "Supply an output after arranging its publication."
                         output)))))
           (unless (and (function-call-output-item-p output)
                        (equal (json-get output "call_id")
                               (missing-output-repair-call-id entry)))
             (error 'reconciliation-error :reason ':invalid-repair-output
                    :item output :call-id (missing-output-repair-call-id entry)))
           output)
         entry))
   (reconciliation--entries reconciliation)))

(defun reconciliation--call-id (item)
  "Return ITEM's nonempty call identifier or signal invalid history."
  (let ((call-id (json-get item "call_id")))
    (unless (non-empty-string-p call-id)
      (error 'reconciliation-error :reason ':missing-call-id :item item))
    call-id))

(defun reconciliation--index (items repaired-output-p)
  "Validate ITEMS and return call, first-output, and output-follows-call tables as three values."
  (let ((calls              (make-hash-table :test #'equal))
        (outputs            (make-hash-table :test #'equal))
        (outputs-after-call (make-hash-table :test #'equal))
        (late-outputs       (make-hash-table :test #'equal)))
    (dolist (item items)
      (cond
        ((function-call-item-p item)
         (let ((call-id (reconciliation--call-id item)))
           (when (gethash call-id calls)
             (error 'reconciliation-error :reason ':duplicate-call
                    :item item :call-id call-id))
           (setf (gethash call-id calls) item)))
        ((function-call-output-item-p item)
         (let ((call-id (reconciliation--call-id item)))
           (multiple-value-bind (existing present-p) (gethash call-id outputs)
             (if (not present-p)
                 (setf (gethash call-id outputs) item
                       (gethash call-id outputs-after-call)
                       (not (null (gethash call-id calls))))
                 (if (and repaired-output-p
                          (gethash call-id outputs-after-call)
                          (not (gethash call-id late-outputs))
                          (funcall repaired-output-p existing))
                     (setf (gethash call-id late-outputs) t)
                     (error 'reconciliation-error :reason ':duplicate-output
                            :item item :call-id call-id))))))))
    (values calls outputs outputs-after-call)))
