(in-package #:cl-containers-test)

(deftestsuite test-priority-queue (cl-containers-test)
  ())

(deftestsuite test-delete-priority-queue (test-priority-queue)
  ()
  (:equality-test 'string=))

(defun make-delete-test-queue ()
  (let ((q (make-instance 'priority-queue-on-container
                          :sorter #'string<
                          :test #'string=)))
    (dolist (item '("a" "b" "c") q)
      (insert-item q item))))

(addtest (test-delete-priority-queue)
  delete-first-1
  (let ((q (make-delete-test-queue)))
    (ensure-same (first-element q) "a")
    (delete-first q)
    (ensure-same (first-element q) "b")
    (delete-first q)
    (ensure-same (first-element q) "c")))

(addtest (test-delete-priority-queue)
  delete-first-2
  (let ((q (make-delete-test-queue)))
    (dequeue q)
    (ensure-same (first-element q) "b")
    (dequeue q)
    (ensure-same (first-element q) "c")
    (dequeue q)
    (ensure (empty-p q))))
