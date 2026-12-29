(in-package #:goofai)

(cffi:define-foreign-library libsqlite3
  (:darwin "libsqlite3.dylib")
  (:unix "libsqlite3.so.0"))
(cffi:use-foreign-library libsqlite3)

(defstruct db handle (statements (make-hash-table :test 'equal)))

(defmacro sqlite (name handle &rest args)
  `(cffi:foreign-funcall ,(concatenate 'string "sqlite3_" name) :pointer ,handle ,@args))

(defun check-sql (db code context)
  (unless (zerop code)
    (error "SQLite error ~D on ~S: ~A" code context
           (sqlite "errmsg" (db-handle db) (:string :encoding :utf-8)))))

(defun close-db (db)
  (when (db-handle db)
    (loop for stmt being the hash-values of (db-statements db)
          do (sqlite "finalize" stmt :int))
    (clrhash (db-statements db))
    (check-sql db (sqlite "close" (db-handle db) :int) 'close-db)
    (setf (db-handle db) nil)))

(defun open-db (path &key read-only)
  (let ((name (etypecase path (pathname (uiop:native-namestring path)) (string path))))
    (when (find #\Null name) (error "NUL in database path."))
    (cffi:with-foreign-object (out :pointer)
      (let* ((rc (cffi:foreign-funcall "sqlite3_open_v2" (:string :encoding :utf-8) name
                                       :pointer out :int (if read-only 1 6)
                                       :pointer (cffi:null-pointer) :int))
             (db (make-db :handle (cffi:mem-ref out :pointer)))
             (ready nil))
        (unwind-protect
             (progn
               (check-sql db rc name)
               (check-sql db (sqlite "busy_timeout" (db-handle db) :int 5000 :int) name)
               (setf ready db))
          (unless ready (close-db db)))))))

(defun prepare-sql (db text)
  (unless (db-handle db) (error "Database is closed."))
  (or (gethash text (db-statements db))
      (cffi:with-foreign-objects ((out :pointer) (tail :pointer))
        (when (find #\Null text) (error "NUL in SQL statement."))
        (cffi:with-foreign-string (s text :encoding :utf-8)
          (check-sql db (sqlite "prepare_v2" (db-handle db) :pointer s :int -1
                                :pointer out :pointer tail :int) text)
          (let ((stmt (cffi:mem-ref out :pointer)))
            (when (cffi:null-pointer-p stmt) (error "Empty SQL statement."))
            (unless (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline)))
                           (cffi:foreign-string-to-lisp (cffi:mem-ref tail :pointer) :encoding :utf-8))
              (sqlite "finalize" stmt :int)
              (error "Expected a single SQL statement."))
            (setf (gethash text (db-statements db)) stmt))))))

(defun bind-sql (stmt i value)
  (etypecase value
    (null (sqlite "bind_null" stmt :int i :int))
    ((signed-byte 64) (sqlite "bind_int64" stmt :int i :int64 value :int))
    (string
     ;; SQLITE_TRANSIENT tells SQLite to copy the bytes before we release them.
     (cffi:with-foreign-string ((ptr n) value :encoding :utf-8)
       (sqlite "bind_text" stmt :int i :pointer ptr :int (1- n)
               :intptr -1 :int)))))

(defun sql (db statement &rest params)
  "Run one parameterized statement. Return rows of UTF-8 strings and NILs for NULL."
  (let ((stmt (prepare-sql db statement)))
    (unless (= (length params) (sqlite "bind_parameter_count" stmt :int))
      (error "Wrong number of parameters for ~S" statement))
    (unwind-protect
         (progn
           (loop for v in params for i from 1 do (check-sql db (bind-sql stmt i v) statement))
           (loop for rc = (sqlite "step" stmt :int)
                 while (= rc 100) ; SQLITE_ROW
                 collect (loop for i below (sqlite "column_count" stmt :int)
                               for ptr = (sqlite "column_text" stmt :int i :pointer)
                               collect (cffi:foreign-string-to-lisp
                                        ptr :count (sqlite "column_bytes" stmt :int i :int)
                                        :encoding :utf-8)) into rows
                 finally (unless (= rc 101) (check-sql db rc statement)) ; SQLITE_DONE
                         (return rows)))
      (sqlite "reset" stmt :int)
      (sqlite "clear_bindings" stmt :int))))

(defun scalar (db statement &rest params)
  (caar (apply #'sql db statement params)))
