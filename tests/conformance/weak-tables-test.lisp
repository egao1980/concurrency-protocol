(in-package #:concurrency-protocol/conformance)

;;; make-weak-hash-table

(defun cons-until (predicate &key (timeout 30))
  "Make garbage until PREDICATE is true: the portable way to get collections.
→ T, or NIL after TIMEOUT seconds"
  (let ((deadline (+ (now) timeout))
        (junk nil))
    (loop
      (when (funcall predicate) (return t))
      (when (> (now) deadline) (return nil))
      (dotimes (i 200)
        (setf junk (make-array 10000 :initial-element i)))
      (thread-yield)
      ;; read JUNK, so that no compiler drops the allocation
      (unless (vectorp junk) (return nil)))))

(defun fill-weak-table (table key-function value-function count)
  "COUNT entries nothing else references (in its own frame, so that no
leftover stack slot keeps them)."
  (dotimes (i count)
    (setf (gethash (funcall key-function i) table) (funcall value-function i))))

(deftest-parametrize weak-values-are-collected
    ((test key-function)
     ('eq #'identity)
     ('eql #'identity)
     ('equal #'princ-to-string)
     ('equalp #'princ-to-string))
  (let ((table (make-weak-hash-table :test test :weakness :value))
        (kept (loop for i from 100000 repeat 10 collect (cons (funcall key-function i) (list i)))))
    (loop for (key . value) in kept do (setf (gethash key table) value))
    (fill-weak-table table key-function #'list 1000)
    ;; a conservative collector may keep a few
    (ok (cons-until (lambda () (< (hash-table-count table) 100)))
        "entries go once nothing references their values")
    (ok (loop for (key . value) in kept always (eq value (gethash key table)))
        "referenced values stay, and stay EQ")))

(deftest weak-keys-are-collected
  (let ((table (make-weak-hash-table :test 'eq :weakness :key))
        (kept (loop for i below 10 collect (list i))))
    (loop for key in kept do (setf (gethash key table) (first key)))
    (fill-weak-table table #'list #'identity 1000)
    (ok (cons-until (lambda () (< (hash-table-count table) 100))))
    (ok (loop for key in kept always (eql (first key) (gethash key table))))))

(deftest weak-hash-table-is-a-hash-table
  (let ((table (make-weak-hash-table :test 'equal))
        (value (list 1)))
    (ok (hash-table-p table))
    (ok (eq 'equal (hash-table-test table)))
    (setf (gethash "a" table) value)
    (ok (eq value (gethash (copy-seq "a") table)) "weak on values by default")
    (ok (equal '(("a" 1)) (loop for k being the hash-keys of table using (hash-value v)
                                collect (cons k v))))
    ;; its result is not checked: ABCL 1.9.3 returns NIL here for a removed entry
    (remhash "a" table)
    (ok (equal '(nil nil) (multiple-value-list (gethash "a" table))))
    (setf (gethash "b" table) value)
    (clrhash table)
    (ok (zerop (hash-table-count table)))))

(deftest make-weak-hash-table-checks-its-arguments
  (ok (signals (make-weak-hash-table :weakness :other) 'type-error))
  (ok (signals (make-weak-hash-table :weakness nil) 'type-error))
  (ok (signals (make-weak-hash-table :test 'string=) 'type-error))
  (testing "weak keys are compared by identity"
    (ok (signals (make-weak-hash-table :test 'equal :weakness :key) 'type-error))))
