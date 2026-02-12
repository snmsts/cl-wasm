;;;; test/spec/wast-parser.lisp - .wast File Parser
;;;;
;;;; Parses WebAssembly Spec Test (.wast) files which use S-expression format.
;;;; Handles both WAT text modules and binary modules.

(in-package #:cl-wasm/test)

;;; ============================================================
;;; Tokenizer
;;; ============================================================

(defstruct wast-lexer
  "Lexer for .wast files."
  (input "" :type string)
  (pos 0 :type fixnum)
  (length 0 :type fixnum))

(defun make-wast-lexer-from-string (str)
  (make-wast-lexer :input str :pos 0 :length (length str)))

(defun wast-eof-p (lex)
  (>= (wast-lexer-pos lex) (wast-lexer-length lex)))

(defun wast-peek-char (lex)
  (unless (wast-eof-p lex)
    (char (wast-lexer-input lex) (wast-lexer-pos lex))))

(defun wast-read-char (lex)
  (unless (wast-eof-p lex)
    (prog1 (char (wast-lexer-input lex) (wast-lexer-pos lex))
      (incf (wast-lexer-pos lex)))))

(defun wast-skip-whitespace-and-comments (lex)
  "Skip whitespace and comments."
  (loop while (not (wast-eof-p lex))
        do (let ((ch (wast-peek-char lex)))
             (cond
               ;; Whitespace
               ((member ch '(#\Space #\Tab #\Newline #\Return #\Page))
                (wast-read-char lex))
               ;; Line comment
               ((and (eql ch #\;)
                     (< (1+ (wast-lexer-pos lex)) (wast-lexer-length lex))
                     (eql (char (wast-lexer-input lex) (1+ (wast-lexer-pos lex))) #\;))
                (loop while (and (not (wast-eof-p lex))
                                 (not (eql (wast-peek-char lex) #\Newline)))
                      do (wast-read-char lex)))
               ;; Block comment
               ((and (eql ch #\()
                     (< (1+ (wast-lexer-pos lex)) (wast-lexer-length lex))
                     (eql (char (wast-lexer-input lex) (1+ (wast-lexer-pos lex))) #\;))
                (wast-read-char lex) (wast-read-char lex) ; consume "(;"
                (let ((depth 1))
                  (loop while (and (> depth 0) (not (wast-eof-p lex)))
                        do (let ((c (wast-read-char lex)))
                             (cond
                               ((and (eql c #\;)
                                     (not (wast-eof-p lex))
                                     (eql (wast-peek-char lex) #\)))
                                (wast-read-char lex)
                                (decf depth))
                               ((and (eql c #\()
                                     (not (wast-eof-p lex))
                                     (eql (wast-peek-char lex) #\;))
                                (wast-read-char lex)
                                (incf depth)))))))
               (t (return))))))

(defun wast-read-string (lex)
  "Read a quoted string."
  (wast-read-char lex) ; consume opening quote
  (let ((chars nil))
    (loop while (and (not (wast-eof-p lex))
                     (not (eql (wast-peek-char lex) #\")))
          do (let ((ch (wast-read-char lex)))
               (if (eql ch #\\)
                   ;; Escape sequence
                   (let ((next (wast-read-char lex)))
                     (case next
                       (#\n (push #\Newline chars))
                       (#\t (push #\Tab chars))
                       (#\\ (push #\\ chars))
                       (#\" (push #\" chars))
                       (#\' (push #\' chars))
                       (otherwise
                        ;; Hex escape: \xx
                        (let* ((hi (digit-char-p next 16))
                               (lo-char (wast-read-char lex))
                               (lo (digit-char-p lo-char 16)))
                          (if (and hi lo)
                              (push (code-char (+ (* hi 16) lo)) chars)
                              (progn (push #\\ chars)
                                     (push next chars)))))))
                   (push ch chars))))
    (wast-read-char lex) ; consume closing quote
    (coerce (nreverse chars) 'string)))

(defun wast-read-token (lex)
  "Read a single token from the lexer."
  (wast-skip-whitespace-and-comments lex)
  (when (wast-eof-p lex)
    (return-from wast-read-token nil))
  (let ((ch (wast-peek-char lex)))
    (cond
      ((eql ch #\() (wast-read-char lex) :lparen)
      ((eql ch #\)) (wast-read-char lex) :rparen)
      ((eql ch #\")
       (wast-read-string lex))
      (t
       ;; Read an atom (keyword, number, identifier)
       (let ((start (wast-lexer-pos lex)))
         (loop while (and (not (wast-eof-p lex))
                          (let ((c (wast-peek-char lex)))
                            (not (member c '(#\( #\) #\Space #\Tab #\Newline
                                            #\Return #\Page #\;)))))
               do (wast-read-char lex))
         (subseq (wast-lexer-input lex) start (wast-lexer-pos lex)))))))

;;; ============================================================
;;; S-expression Parser
;;; ============================================================

(defun parse-wast-sexpr (lex)
  "Parse a single S-expression from the lexer."
  (let ((tok (wast-read-token lex)))
    (cond
      ((null tok) nil)
      ((eq tok :lparen)
       (let ((elements nil))
         (loop
           (wast-skip-whitespace-and-comments lex)
           (when (or (wast-eof-p lex)
                     (eql (wast-peek-char lex) #\)))
             (wast-read-token lex) ; consume rparen
             (return (nreverse elements)))
           (push (parse-wast-sexpr lex) elements))))
      ((eq tok :rparen)
       (error "Unexpected closing paren"))
      (t tok))))

(defun parse-wast-file (pathname)
  "Parse a .wast file into a list of S-expressions (commands)."
  (let* ((content (with-open-file (stream pathname :direction :input
                                                    :external-format :utf-8)
                    (let ((str (make-string (file-length stream))))
                      (read-sequence str stream)
                      str)))
         (lex (make-wast-lexer-from-string content))
         (commands nil))
    (loop
      (wast-skip-whitespace-and-comments lex)
      (when (wast-eof-p lex) (return))
      (push (parse-wast-sexpr lex) commands))
    (nreverse commands)))

;;; ============================================================
;;; Binary String to Bytes
;;; ============================================================

(defun wast-string-to-bytes (str)
  "Convert a wast binary string (with escape sequences) to a byte vector."
  (let ((bytes nil)
        (i 0)
        (len (length str)))
    (loop while (< i len)
          do (let ((ch (char str i)))
               (if (eql ch #\\)
                   (progn
                     (incf i)
                     (when (< i len)
                       (let ((next (char str i)))
                         (cond
                           ((digit-char-p next 16)
                            (let ((hi (digit-char-p next 16)))
                              (incf i)
                              (when (< i len)
                                (let ((lo (digit-char-p (char str i) 16)))
                                  (when lo
                                    (push (+ (* hi 16) lo) bytes)
                                    (incf i))))))
                           ((eql next #\n) (push 10 bytes) (incf i))
                           ((eql next #\t) (push 9 bytes) (incf i))
                           ((eql next #\\) (push 92 bytes) (incf i))
                           ((eql next #\") (push 34 bytes) (incf i))
                           ((eql next #\') (push 39 bytes) (incf i))
                           (t (push (char-code next) bytes) (incf i))))))
                   (progn
                     (push (char-code ch) bytes)
                     (incf i)))))
    (make-array (length bytes) :element-type '(unsigned-byte 8)
                               :initial-contents (nreverse bytes))))

;;; ============================================================
;;; Command Classification
;;; ============================================================

(defun wast-command-type (cmd)
  "Return the command type of a parsed wast command."
  (when (and (listp cmd) (stringp (car cmd)))
    (let ((name (car cmd)))
      (cond
        ((string= name "module") :module)
        ((string= name "assert_return") :assert-return)
        ((string= name "assert_trap") :assert-trap)
        ((string= name "assert_malformed") :assert-malformed)
        ((string= name "assert_invalid") :assert-invalid)
        ((string= name "assert_exhaustion") :assert-exhaustion)
        ((string= name "assert_unlinkable") :assert-unlinkable)
        ((string= name "invoke") :invoke)
        ((string= name "register") :register)
        (t nil)))))

(defun wast-module-is-binary-p (cmd)
  "Check if a module command contains a binary module."
  (and (listp cmd)
       (stringp (car cmd))
       (string= (car cmd) "module")
       (some (lambda (x) (and (stringp x) (string= x "binary")))
             (cdr cmd))))

(defun wast-extract-binary-module (cmd)
  "Extract binary bytes from a (module binary ...) command.
Returns a byte vector."
  (let ((binary-strings (loop for elem in (cdr cmd)
                              when (and (stringp elem)
                                        (not (string= elem "binary"))
                                        (not (and (> (length elem) 0)
                                                  (eql (char elem 0) #\$))))
                              collect elem)))
    (apply #'cl-wasm::concat-bytes
           (mapcar #'wast-string-to-bytes binary-strings))))
