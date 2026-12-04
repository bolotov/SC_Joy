;;; joy.scm -- a Joy interpreter for Chez Scheme.
;;;
;;; Usage: scheme --program joy.scm [FILE]
;;; With no FILE, the program starts a REPL. The name "-" means standard input.
;;;
;;; Terms used in this file:
;;;   word        A name that Joy can run, for example dup or +.
;;;   quotation   A list of words in square brackets, for example [dup *].
;;;               A quotation is data until a word such as i runs it.
;;;   stack       A word takes its arguments from the top of the stack and
;;;               pushes its results on the top.
;;;   machine     The complete state of a run: the stack, the words that
;;;               DEFINE added, the logic variable bindings and two settings.
;;;   result      A Scheme value that says if a step worked. It holds a value
;;;               or an error message.
;;;
;;; No step changes a machine. A step takes a machine and returns a result
;;; that holds a new machine. To undo a step, keep the old machine.
;;;
;;; A comment such as ";; X Y swap -> Y X" shows the stack effect of a word.
;;; The left side is the stack before the word runs and the right side is
;;; the stack after. The top item is on the right.

(import (rnrs)
  (only (chezscheme) command-line-arguments display-condition quotient remainder))

;;; ---- Deque ----
;;; A deque is a sequence that you can change at both ends. This deque never
;;; changes after you make it. Each operation returns a new deque and leaves
;;; the old one as it was, so a saved deque is a complete snapshot.
;;;
;;; The deque is a 2-3 finger tree (Hinze and Paterson) that stores its size
;;; in each node. Push and pop at an end take O(1) time on average and
;;; O(log n) time in the worst case. The size takes O(1) time.
;;;
;;; Layout:
;;;   '()         the empty deque
;;;   ft-single   a deque with one item
;;;   ft-deep     a prefix digit, a middle deque of nodes, and a suffix digit
;;;   ft-node     two or three items that the middle deque treats as one item
;;; A digit is a list of one to four items. A prefix lists its items from the
;;; front. A suffix lists its items from the back.

(define-record-type (ft-single make-ft-single ft-single?) (fields item))
(define-record-type (ft-deep make-ft-deep ft-deep?) (fields size prefix middle suffix))
(define-record-type (ft-node make-ft-node ft-node?) (fields size items))

(define deque-empty '())
(define (deque-empty? d) (null? d))

;; The number of items that X stands for. A node stands for all items in it.
(define (ft-weight x) (if (ft-node? x) (ft-node-size x) 1))

(define (ft-node3 a b c)
  (make-ft-node (+ (ft-weight a) (ft-weight b) (ft-weight c)) (list a b c)))

(define (ft-digit-full? digit)
  (and (pair? digit) (pair? (cdr digit)) (pair? (cddr digit)) (pair? (cdddr digit))))

(define (deque-size d)
  (cond ((null? d) 0)
    ((ft-single? d) (ft-weight (ft-single-item d)))
    (else (ft-deep-size d))))

;; The front item. The deque must not be empty.
(define (deque-front d)
  (if (ft-single? d) (ft-single-item d) (car (ft-deep-prefix d))))

(define (deque-push-front d a)
  (cond
    ((null? d) (make-ft-single a))
    ((ft-single? d)
      (let ((b (ft-single-item d)))
        (make-ft-deep (+ (ft-weight a) (ft-weight b)) (list a) '() (list b))))
    (else
      (let ((prefix (ft-deep-prefix d))
             (size (+ (ft-deep-size d) (ft-weight a))))
        (if (ft-digit-full? prefix)
          ;; Keep two items in the prefix and move the other three to the middle.
          (make-ft-deep size
            (list a (car prefix))
            (deque-push-front (ft-deep-middle d)
              (ft-node3 (cadr prefix) (caddr prefix) (cadddr prefix)))
            (ft-deep-suffix d))
          (make-ft-deep size (cons a prefix) (ft-deep-middle d) (ft-deep-suffix d)))))))

;; The mirror of deque-push-front.
(define (deque-push-back d a)
  (cond
    ((null? d) (make-ft-single a))
    ((ft-single? d)
      (let ((b (ft-single-item d)))
        (make-ft-deep (+ (ft-weight a) (ft-weight b)) (list b) '() (list a))))
    (else
      (let ((suffix (ft-deep-suffix d))
             (size (+ (ft-deep-size d) (ft-weight a))))
        (if (ft-digit-full? suffix)
          (make-ft-deep size
            (ft-deep-prefix d)
            (deque-push-back (ft-deep-middle d)
              (ft-node3 (cadddr suffix) (caddr suffix) (cadr suffix)))
            (list a (car suffix)))
          (make-ft-deep size (ft-deep-prefix d) (ft-deep-middle d) (cons a suffix)))))))

;; The deque that holds ITEMS, front item first.
(define (list->deque items)
  (fold-left deque-push-back deque-empty items))

;; A pair of the front item and the rest of the deque, or #f if D is empty.
(define (deque-pop-front d)
  (cond
    ((null? d) #f)
    ((ft-single? d) (cons (ft-single-item d) deque-empty))
    (else
      (let* ((prefix (ft-deep-prefix d))
              (a (car prefix))
              (size (- (ft-deep-size d) (ft-weight a))))
        (cons a
          (if (pair? (cdr prefix))
            (make-ft-deep size (cdr prefix) (ft-deep-middle d) (ft-deep-suffix d))
            ;; The prefix is empty now. Refill it from the middle or the suffix.
            (let ((middle (ft-deep-middle d)) (suffix (ft-deep-suffix d)))
              (if (null? middle)
                (list->deque (reverse suffix))
                (let ((refill (deque-pop-front middle)))
                  (make-ft-deep size (ft-node-items (car refill)) (cdr refill) suffix))))))))))

;; The mirror of deque-pop-front: a pair of the back item and the rest.
(define (deque-pop-back d)
  (cond
    ((null? d) #f)
    ((ft-single? d) (cons (ft-single-item d) deque-empty))
    (else
      (let* ((suffix (ft-deep-suffix d))
              (a (car suffix))
              (size (- (ft-deep-size d) (ft-weight a))))
        (cons a
          (if (pair? (cdr suffix))
            (make-ft-deep size (ft-deep-prefix d) (ft-deep-middle d) (cdr suffix))
            (let ((middle (ft-deep-middle d)) (prefix (ft-deep-prefix d)))
              (if (null? middle)
                (list->deque prefix)
                (let ((refill (deque-pop-back middle)))
                  (make-ft-deep size prefix (cdr refill)
                    (reverse (ft-node-items (car refill)))))))))))))

;; Fold F over the items that X stands for, from the back to the front.
(define (ft-fold-items f x seed)
  (if (ft-node? x)
    (fold-right (lambda (y acc) (ft-fold-items f y acc)) seed (ft-node-items x))
    (f x seed)))

;; All items of D in a list, front item first.
(define (deque->list d)
  (let walk ((d d) (seed '()))
    (cond
      ((null? d) seed)
      ((ft-single? d) (ft-fold-items cons (ft-single-item d) seed))
      (else
        (let* ((after-suffix
                 (fold-left (lambda (acc x) (ft-fold-items cons x acc))
                   seed (ft-deep-suffix d)))
                (after-middle (walk (ft-deep-middle d) after-suffix)))
          (fold-right (lambda (x acc) (ft-fold-items cons x acc))
            after-middle (ft-deep-prefix d)))))))

;;; ---- Integer map ----
;;; An integer map links non-negative integers to values. Like the deque, it
;;; never changes after you make it: imap-set returns a new map.
;;; The map is a binary trie. The node for key k has the node for key 2k+1 as
;;; its left child and the node for key 2k+2 as its right child. A lookup
;;; takes O(log k) steps.

(define-record-type (imap-node make-imap-node imap-node?) (fields value left right))

(define imap-empty '())
(define imap-absent (list 'absent))

;; The value for KEY, or DEFAULT if TABLE has no value for KEY.
(define (imap-ref table key default)
  (cond
    ((null? table) default)
    ((zero? key)
      (let ((value (imap-node-value table)))
        (if (eq? value imap-absent) default value)))
    ((odd? key) (imap-ref (imap-node-left table) (quotient (- key 1) 2) default))
    (else (imap-ref (imap-node-right table) (quotient (- key 2) 2) default))))

;; A new map that is TABLE with VALUE for KEY.
(define (imap-set table key value)
  (let ((old-value (if (null? table) imap-absent (imap-node-value table)))
         (left (if (null? table) '() (imap-node-left table)))
         (right (if (null? table) '() (imap-node-right table))))
    (cond
      ((zero? key) (make-imap-node value left right))
      ((odd? key)
        (make-imap-node old-value (imap-set left (quotient (- key 1) 2) value) right))
      (else
        (make-imap-node old-value left (imap-set right (quotient (- key 2) 2) value))))))

;; Fold F over the entries of TABLE. F takes a key, a value and the
;; accumulated result.
(define (imap-fold f seed table)
  (let walk ((node table) (key 0) (acc seed))
    (if (null? node)
      acc
      (let* ((value (imap-node-value node))
              (acc (if (eq? value imap-absent) acc (f key value acc))))
        (walk (imap-node-right node) (+ (* 2 key) 2)
          (walk (imap-node-left node) (+ (* 2 key) 1) acc))))))

;;; ---- Results ----
;;; A step that can fail returns a result and never raises an exception.
;;; An ok result holds the value of the step. An err result holds a message.
;;; An incomplete result means that the program text stops inside a form,
;;; so more text could finish it. A fail result means that a step did not
;;; succeed and is not an error. Nothing returns a fail result yet.

(define-record-type (joy-result make-joy-result joy-result?)
  (fields type value))

(define (joy-ok value) (make-joy-result 'ok value))
(define (joy-fail) (make-joy-result 'fail #f))
(define (joy-err message) (make-joy-result 'err message))
(define (joy-incomplete why) (make-joy-result 'incomplete why))

(define (joy-result-is? type res)
  (and (joy-result? res) (eq? (joy-result-type res) type)))
(define (joy-ok? res) (joy-result-is? 'ok res))
(define (joy-fail? res) (joy-result-is? 'fail res))
(define (joy-err? res) (joy-result-is? 'err res))
(define (joy-incomplete? res) (joy-result-is? 'incomplete res))

;; RES if it is a result. Otherwise an ok result that holds RES.
(define (joy-wrap res)
  (if (joy-result? res) res (joy-ok res)))

;;; ---- Machine ----
;;; The stack changes at almost every step, so it is a separate field. The
;;; other parts of a machine change seldom, so they share one context record.
;;; A step that does not change the context does not copy it.

(define-record-type (joy-context make-joy-context joy-context?)
  (fields words bindings var-count mode))

(define-record-type (joy-machine make-joy-machine joy-machine?)
  (fields stack context))

(define (joy-with-stack m stack)
  (make-joy-machine stack (joy-machine-context m)))

(define (joy-with-context m context)
  (make-joy-machine (joy-machine-stack m) context))

(define (joy-words m) (joy-context-words (joy-machine-context m)))
(define (joy-bindings m) (joy-context-bindings (joy-machine-context m)))
(define (joy-mode m) (joy-context-mode (joy-machine-context m)))

;; The context C with the field FIELD replaced by VALUE. FIELD is one of the
;; symbols words, bindings, var-count and mode.
(define (joy-context-with c field value)
  (make-joy-context
    (if (eq? field 'words) value (joy-context-words c))
    (if (eq? field 'bindings) value (joy-context-bindings c))
    (if (eq? field 'var-count) value (joy-context-var-count c))
    (if (eq? field 'mode) value (joy-context-mode c))))

(define (joy-with m field value)
  (joy-with-context m (joy-context-with (joy-machine-context m) field value)))

(define (joy-with-words m words) (joy-with m 'words words))
(define (joy-with-bindings m bindings) (joy-with m 'bindings bindings))
(define (joy-with-var-count m var-count) (joy-with m 'var-count var-count))
(define (joy-with-mode m mode) (joy-with m 'mode mode))

;;; ---- Stack ----
;;; The top of the stack is the front of the deque. The bottom is the back.

(define (joy-push m x)
  (joy-with-stack m (deque-push-front (joy-machine-stack m) x)))

;; Push the items of ITEMS in order, so that the last item is on top.
(define (joy-push-all m items)
  (fold-left joy-push m items))

;; Push the items of ITEMS so that the first item is on top.
(define (joy-push-list m items)
  (joy-push-all m (reverse items)))

;; A pair of the top item and the machine without it, or #f if the stack is empty.
(define (joy-pop m)
  (let ((popped (deque-pop-front (joy-machine-stack m))))
    (and popped (cons (car popped) (joy-with-stack m (cdr popped))))))

;; An ok result with the top item, or an err result if the stack is empty.
(define (joy-peek m)
  (if (deque-empty? (joy-machine-stack m))
    (joy-err "Stack underflow")
    (joy-ok (deque-front (joy-machine-stack m)))))

(define (joy-stack-list m) (deque->list (joy-machine-stack m)))
(define (joy-stack-size m) (deque-size (joy-machine-stack m)))

;; Add X below the bottom of the stack.
(define (joy-unshift m x)
  (joy-with-stack m (deque-push-back (joy-machine-stack m) x)))

;; A pair of the bottom item and the machine without it, or #f if the stack is empty.
(define (joy-shift m)
  (let ((popped (deque-pop-back (joy-machine-stack m))))
    (and popped (cons (car popped) (joy-with-stack m (cdr popped))))))

;;; ---- Word table ----
;;; The words that Scheme code defines go into a registry while the file
;;; loads. Nothing changes the registry after that. A machine holds only the
;;; words that DEFINE adds, in a word map. A lookup uses the word map first,
;;; so a program can replace a word of the registry.

(define joy-registry (make-eq-hashtable))

(define (joy-register! name definition)
  (hashtable-set! joy-registry name definition))

(define (joy-alias! new old)
  (let ((definition (hashtable-ref joy-registry old #f)))
    (if definition
      (joy-register! new definition)
      (assertion-violation 'joy-alias! "unknown word" old))))

(define joy-undefined (list 'undefined))

;; A word map is an integer map from a hash of the name to a list of
;; (name . definition) pairs. A definition is a procedure for a primitive
;; or a quotation for a word that Joy code defines. Words are in lower case.
(define words-buckets 1024)

(define (words-key name) (mod (symbol-hash name) words-buckets))

(define (words-ref words name)
  (let ((entry (assq name (imap-ref words (words-key name) '()))))
    (if entry (cdr entry) joy-undefined)))

(define (words-set words name definition)
  (let* ((key (words-key name))
          (others (filter (lambda (entry) (not (eq? (car entry) name)))
                    (imap-ref words key '()))))
    (imap-set words key (cons (cons name definition) others))))

(define (words-names words)
  (imap-fold (lambda (key bucket acc) (append (map car bucket) acc)) '() words))

;; The definition of NAME on machine M, or joy-undefined.
(define (joy-lookup m name)
  (let ((definition (words-ref (joy-words m) name)))
    (if (eq? definition joy-undefined)
      (hashtable-ref joy-registry name joy-undefined)
      definition)))

;; The names of all words that M knows, each name once.
(define (joy-word-names m)
  (let ((defined (words-names (joy-words m))))
    (append defined
      (filter (lambda (name) (not (memq name defined)))
        (vector->list (hashtable-keys joy-registry))))))

;;; ---- Macros ----

;; Run EXPR. If the result is ok, bind VAR to its value and run the body.
;; Otherwise return the result.
(define-syntax joy-bind
  (syntax-rules ()
    ((_ (var expr) body ...)
      (let ((res expr))
        (if (joy-ok? res)
          (let ((var (joy-result-value res)))
            body ...)
          res)))))

;; Run steps in order. Each step is a call (f arg ...) that receives the
;; machine as its last argument and returns a result. The machine in the ok
;; result of one step goes to the next step. The first result that is not ok
;; ends the sequence.
(define-syntax joy-thread
  (syntax-rules ()
    ((_ m) (joy-ok m))
    ((_ m (f arg ...)) (f arg ... m))
    ((_ m (f arg ...) step ...)
      (joy-bind (next (f arg ... m))
        (joy-thread next step ...)))))

;; Pop one item for each name, top item first. Inside the body, M is the
;; machine after the pops. If the stack has too few items, the result is an
;; err result.
(define-syntax joy-pop-args
  (syntax-rules ()
    ((_ m () body ...) (let () body ...))
    ((_ m (x . rest) body ...)
      (let ((popped (joy-pop m)))
        (if popped
          (let ((x (car popped)) (m (cdr popped)))
            (joy-pop-args m rest body ...))
          (joy-err "Stack underflow"))))))

;; (joy-word (name m arg ...) body ...) defines the word NAME. The word pops
;; its arguments, top item first. The body returns a result that holds the
;; new machine. Inside the body, M is the machine after the pops.
(define-syntax joy-word
  (syntax-rules ()
    ((_ (name m . args) body ...)
      (joy-register! 'name
        (lambda (m) (joy-pop-args m args body ...))))))

;; Define a word whose body returns one value. The word pushes that value.
(define-syntax joy-prim
  (syntax-rules ()
    ((_ (name . args) body ...)
      (joy-word (name m . args)
        (joy-bind (value (joy-wrap (begin body ...)))
          (joy-ok (joy-push m value)))))))

;; Define a word whose body returns a list. The word pushes all items of the
;; list, and the first item goes on top.
(define-syntax joy-prim-list
  (syntax-rules ()
    ((_ (name . args) body ...)
      (joy-word (name m . args)
        (joy-bind (items (joy-wrap (begin body ...)))
          (joy-ok (joy-push-list m items)))))))

;; (joy-define name word ...) defines NAME as the Joy program `word ...`.
(define-syntax joy-define
  (syntax-rules ()
    ((_ name body ...)
      (joy-register! 'name '(body ...)))))

;;; ---- Logic variables ----
;;; A logic variable is a place holder that unification can bind to a value.
;;; Each variable has a number. The machine keeps the bindings in an integer
;;; map, with the number of the variable as the key. A unification makes a new
;;; map, so to undo it you go back to the old machine.

(define-record-type (joy-var make-joy-var joy-var?) (fields id))

(define joy-unbound (list 'unbound))

;; The value of X in BINDINGS. Follow bound variables until a free variable
;; or a value that is not a variable.
(define (joy-walk-in bindings x)
  (if (joy-var? x)
    (let ((value (imap-ref bindings (joy-var-id x) joy-unbound)))
      (if (eq? value joy-unbound) x (joy-walk-in bindings value)))
    x))

;; Is VAR inside TERM? A variable must not be bound to a term that holds it,
;; because that term would have no end.
(define (joy-occurs? var term bindings)
  (let ((t (joy-walk-in bindings term)))
    (cond ((eq? t var) #t)
      ((pair? t)
        (or (joy-occurs? var (car t) bindings) (joy-occurs? var (cdr t) bindings)))
      (else #f))))

;; BINDINGS with the free variable VAR bound to VALUE, or #f if that
;; binding is not possible.
(define (joy-extend var value bindings)
  (and (not (joy-occurs? var value bindings))
    (imap-set bindings (joy-var-id var) value)))

;; The bindings that make U and V equal, or #f if there are none.
(define (joy-unify u v bindings)
  (let ((u (joy-walk-in bindings u)) (v (joy-walk-in bindings v)))
    (cond
      ((eq? u v) bindings)
      ((joy-var? u) (joy-extend u v bindings))
      ((joy-var? v) (joy-extend v u bindings))
      ((and (pair? u) (pair? v))
        (let ((head-bindings (joy-unify (car u) (car v) bindings)))
          (and head-bindings (joy-unify (cdr u) (cdr v) head-bindings))))
      ((equal? u v) bindings)
      (else #f))))

;; A pair of a new variable and the machine that counts it.
(define (joy-fresh-var m)
  (let ((id (joy-context-var-count (joy-machine-context m))))
    (cons (make-joy-var id) (joy-with-var-count m (+ id 1)))))

;; A pair. Its first part tells if the unification worked. Its second part
;; is the machine. After a failure, the machine has the old bindings.
(define (joy-try-unify m u v)
  (let ((bindings (joy-unify u v (joy-bindings m))))
    (if bindings
      (cons #t (joy-with-bindings m bindings))
      (cons #f m))))

;;; ---- Lexer ----
;;; The lexer turns program text into a list of token strings. The brackets,
;;; the period and the semicolon become symbols whose names no word can have,
;;; so they cannot clash with a word in a program.

(define tok-open-list (string->symbol "["))
(define tok-close-list (string->symbol "]"))
(define tok-open-set (string->symbol "{"))
(define tok-close-set (string->symbol "}"))
(define tok-end (string->symbol "."))
(define tok-sep (string->symbol ";"))

(define (lex-comment-start? chars)
  (and (char=? (car chars) #\()
    (pair? (cdr chars))
    (char=? (cadr chars) #\*)))

(define (lex-skip-line chars)
  (cond ((null? chars) '())
    ((char=? (car chars) #\newline) (cdr chars))
    (else (lex-skip-line (cdr chars)))))

;; The text after the end of the comment, or #f if the comment has no end.
(define (lex-skip-comment chars)
  (cond ((null? chars) #f)
    ((and (char=? (car chars) #\*)
       (pair? (cdr chars))
       (char=? (cadr chars) #\)))
      (cddr chars))
    (else (lex-skip-comment (cdr chars)))))

;; CHARS starts after the opening quote of a string. Return the string with
;; both quotes, so that nobody can mistake it for a word, and the text that
;; follows it. If the closing quote is missing, the string is #f.
(define (lex-read-string chars)
  (let loop ((chars chars) (acc '(#\")))
    (cond ((null? chars) (values #f '()))
      ((char=? (car chars) #\")
        (values (list->string (reverse (cons #\" acc))) (cdr chars)))
      (else (loop (cdr chars) (cons (car chars) acc))))))

;; CHARS starts after the quote of a character literal. Return the literal
;; with its quote and the text that follows it.
(define (lex-read-char chars)
  (cond ((null? chars) (values "'" '()))
    ((char=? (car chars) #\\)
      (let loop ((chars (cdr chars)) (acc '(#\\ #\')))
        (cond ((null? chars) (values (list->string (reverse acc)) '()))
          ((char-numeric? (car chars)) (loop (cdr chars) (cons (car chars) acc)))
          ((member (car chars) '(#\n #\t #\r #\b))
            (values (list->string (reverse (cons (car chars) acc))) (cdr chars)))
          (else (values (list->string (reverse acc)) chars)))))
    (else (values (string-append "'" (string (car chars))) (cdr chars)))))

;; A period between two digits belongs to the number.
(define (lex-decimal-point? chars word)
  (and (char=? (car chars) #\.)
    (char-numeric? (car word))
    (pair? (cdr chars))
    (char-numeric? (cadr chars))))

(define (lex-word-ends? chars)
  (or (char-whitespace? (car chars))
    (memv (car chars) '(#\[ #\] #\{ #\} #\. #\# #\" #\;))
    (lex-comment-start? chars)))

;; Always takes the first character, so that the lexer always makes progress.
(define (lex-read-word chars)
  (let loop ((chars (cdr chars)) (word (list (car chars))))
    (if (or (null? chars)
          (and (not (lex-decimal-point? chars word)) (lex-word-ends? chars)))
      (values (list->string (reverse word)) chars)
      (loop (cdr chars) (cons (car chars) word)))))

;; The tokens of the characters CHARS as a list of strings. If a string or a
;; comment has no end, the value is an incomplete result.
(define (joy-lex chars)
  (let loop ((chars chars) (tokens '()))
    (if (null? chars)
      (reverse tokens)
      (let ((c (car chars)) (more (cdr chars)))
        (cond
          ((char-whitespace? c) (loop more tokens))
          ((char=? c #\#) (loop (lex-skip-line more) tokens))
          ((lex-comment-start? chars)
            (let ((after (lex-skip-comment (cdr more))))
              (if after
                (loop after tokens)
                (joy-incomplete "Unterminated comment"))))
          ((memv c '(#\[ #\] #\{ #\} #\. #\;))
            (loop more (cons (string c) tokens)))
          ((char=? c #\")
            (call-with-values (lambda () (lex-read-string more))
              (lambda (text rest)
                (if text
                  (loop rest (cons text tokens))
                  (joy-incomplete "Unterminated string")))))
          ((char=? c #\')
            (call-with-values (lambda () (lex-read-char more))
              (lambda (text rest) (loop rest (cons text tokens)))))
          (else
            (call-with-values (lambda () (lex-read-word chars))
              (lambda (text rest) (loop rest (cons text tokens))))))))))

;;; ---- Parser ----

;; TOK is the text of a character literal, with its quote. The escapes are
;; \n \t \r \b and \ddd, where ddd is a decimal character code.
(define (joy-parse-char tok)
  (let* ((content (substring tok 1 (string-length tok)))
          (len (string-length content)))
    (cond
      ((string=? content "\\n") #\newline)
      ((string=? content "\\t") #\tab)
      ((string=? content "\\r") #\return)
      ((string=? content "\\b") #\backspace)
      ((and (> len 1)
         (char=? (string-ref content 0) #\\)
         (char-numeric? (string-ref content 1)))
        (let ((code (string->number (substring content 1 len) 10)))
          (if (and code (<= 0 code 255))
            (integer->char code)
            (string->symbol (string-downcase tok)))))
      ((= len 1) (string-ref content 0))
      (else (string->symbol (string-downcase tok))))))

;; The value of one token: a syntax symbol, a character, a string, a number,
;; a boolean or a word. A word is a symbol in lower case.
(define (joy-parse-token tok)
  (let ((len (string-length tok)))
    (cond
      ((string=? tok "[") tok-open-list)
      ((string=? tok "]") tok-close-list)
      ((string=? tok "{") tok-open-set)
      ((string=? tok "}") tok-close-set)
      ((string=? tok ".") tok-end)
      ((string=? tok ";") tok-sep)
      ((and (> len 1) (char=? (string-ref tok 0) #\')) (joy-parse-char tok))
      ((and (> len 1) (char=? (string-ref tok 0) #\"))
        (substring tok 1 (- len 1)))
      (else
        (let ((n (string->number tok)) (low (string-downcase tok)))
          (cond (n n)
            ((string=? low "true") #t)
            ((string=? low "false") #f)
            (else (string->symbol low))))))))

;; A set is an integer. Bit n is 1 when n is a member. A set has the members
;; 0 to joy-setsize - 1, as in the Joy book.
(define joy-setsize 64)

(define (joy-exact-integer? x) (and (integer? x) (exact? x)))

;; The integer for the set of MEMBERS. If a member is not an integer or a
;; character in the range of a set, the value is an err result.
(define (joy-members->set members)
  (let loop ((members members) (set 0))
    (if (null? members)
      set
      (let* ((m (car members))
              (n (if (char? m) (char->integer m) m)))
        (if (and (joy-exact-integer? n) (< -1 n joy-setsize))
          (loop (cdr members) (bitwise-ior set (bitwise-arithmetic-shift-left 1 n)))
          (joy-err "Set members must be integers or characters from 0 to 63"))))))

;; Turn the flat list of parsed tokens into nested lists. OPEN lists the
;; groups that are still open, innermost first. Each group is a pair of its
;; kind and its items so far, newest item first.
(define (joy-parse-tokens tokens)
  (let loop ((tokens tokens) (done '()) (open '()))
    ;; Add ITEM to the innermost open group, or to DONE if no group is open.
    (define (continue item open)
      (if (null? open)
        (loop (cdr tokens) (cons item done) open)
        (loop (cdr tokens)
          done
          (cons (cons (caar open) (cons item (cdar open))) (cdr open)))))
    (cond
      ((null? tokens)
        (if (null? open)
          (reverse done)
          (joy-incomplete "Unmatched opening bracket")))
      ((eq? (car tokens) tok-open-list)
        (loop (cdr tokens) done (cons (cons 'list '()) open)))
      ((eq? (car tokens) tok-open-set)
        (loop (cdr tokens) done (cons (cons 'set '()) open)))
      ((or (eq? (car tokens) tok-close-list) (eq? (car tokens) tok-close-set))
        (cond
          ((null? open) (joy-err "Unmatched closing bracket"))
          ((not (eq? (caar open) (if (eq? (car tokens) tok-close-list) 'list 'set)))
            (joy-err "Mismatched brackets"))
          (else
            (let ((value (if (eq? (caar open) 'list)
                           (reverse (cdar open))
                           (joy-members->set (cdar open)))))
              (if (joy-err? value)
                value
                (continue value (cdr open)))))))
      (else (continue (car tokens) open)))))

;; Does a DEFINE at the top level of ITEMS lack its closing period?
(define (joy-define-open? items)
  (let scan ((items items) (open? #f))
    (cond ((null? items) open?)
      ((eq? (car items) 'define) (scan (cdr items) #t))
      ((eq? (car items) tok-end) (scan (cdr items) #f))
      (else (scan (cdr items) open?)))))

;; The program for TEXT: a list of values, or an err result, or an incomplete
;; result.
(define (joy-tokenize text)
  (let ((tokens (joy-lex (string->list text))))
    (if (joy-result? tokens)
      tokens
      (let ((program (joy-parse-tokens (map joy-parse-token tokens))))
        (if (and (list? program) (joy-define-open? program))
          (joy-incomplete "Missing . in DEFINE")
          program)))))

;;; ---- Evaluator ----

;; TOKENS follow the word DEFINE: `name == body`, then maybe `; name == body`
;; and so on, and then a period. The result holds a pair of the tokens after
;; the period and the machine with the new definitions.
(define (joy-define-all tokens m)
  (if (or (null? tokens) (null? (cdr tokens)))
    (joy-err "Missing name in DEFINE")
    (let ((name (car tokens))
           (after-name (if (eq? (cadr tokens) '==) (cddr tokens) (cdr tokens))))
      (if (not (symbol? name))
        (joy-err "DEFINE expects a name")
        (let find-end ((in after-name) (body '()))
          (cond
            ((null? in) (joy-err "Missing . in DEFINE"))
            ((or (eq? (car in) tok-end) (eq? (car in) tok-sep))
              (let ((m (joy-with-words m (words-set (joy-words m) name (reverse body)))))
                (if (eq? (car in) tok-sep)
                  (joy-define-all (cdr in) m)
                  (joy-ok (cons (cdr in) m)))))
            (else (find-end (cdr in) (cons (car in) body)))))))))

;; Run PROGRAM, a list of words, on M. The result holds the new machine.
(define (joy-exec program m)
  (cond
    ((joy-result? program) program)
    ((not (list? program)) (joy-err "Expected a quotation"))
    (else
      (let loop ((words program) (m m))
        (cond
          ((null? words) (joy-ok m))
          ((eq? (car words) 'define)
            (joy-bind (parsed (joy-define-all (cdr words) m))
              (loop (car parsed) (cdr parsed))))
          (else
            (joy-bind (next (joy-exec-word (car words) m))
              (loop (cdr words) next))))))))

;; Run one item of a program. A word runs its definition. Any other item
;; goes on the stack.
(define (joy-exec-word token m)
  (if (symbol? token)
    (let ((definition (joy-lookup m token)))
      (cond
        ((eq? definition joy-undefined)
          (joy-err (string-append "Undefined symbol: " (symbol->string token))))
        ((procedure? definition) (definition m))
        (else (joy-exec definition m))))
    (joy-ok (joy-push m token))))

;; Run QUOT on M with ARGS pushed first (the last argument on top), and take
;; the top item that QUOT leaves. The result holds a pair of that item and a
;; machine. The machine has the stack of M and the context that QUOT leaves.
;; New definitions and bindings stay. The stack effects of QUOT do not.
(define (joy-run-isolated m quot args)
  (joy-bind (done (joy-exec quot (joy-push-all m args)))
    (let ((popped (joy-pop done)))
      (if popped
        (joy-ok (cons (car popped) (joy-with-stack done (joy-machine-stack m))))
        (joy-err "Stack underflow")))))

;; In Joy, false is #f or a number that is zero. Any other value is true.
(define (joy-truthy? x)
  (not (or (eq? x #f) (and (number? x) (zero? x)))))

;; Run the condition QUOT against the stack of M. The result holds a pair of
;; #t or #f and a machine, as joy-run-isolated gives it.
(define (joy-condition m quot)
  (joy-bind (ran (joy-run-isolated m quot '()))
    (joy-ok (cons (joy-truthy? (car ran)) (cdr ran)))))

;; Display the stack of M, bottom item first.
(define (joy-print-stack m)
  (let ((items (joy-stack-list m)))
    (unless (null? items)
      (display "Stack: ")
      (for-each (lambda (x) (joy-write x (joy-bindings m)) (display " ")) (reverse items))
      (newline))))

;; Display X in Joy syntax. BINDINGS gives the values of logic variables.
(define (joy-write x bindings)
  (cond
    ((eq? x #t) (display "true"))
    ((eq? x #f) (display "false"))
    ((char? x) (display "'") (display x))
    ((joy-var? x)
      (let ((value (joy-walk-in bindings x)))
        (if (joy-var? value)
          (display "_")
          (joy-write value bindings))))
    ((list? x)
      (display "[")
      (let loop ((items x))
        (unless (null? items)
          (joy-write (car items) bindings)
          (when (pair? (cdr items)) (display " "))
          (loop (cdr items))))
      (display "]"))
    (else (write x))))

;;; ---- Equality and order ----

;; Joy equality. A boolean, a character and a number are equal when their
;; numeric values are equal. Lists are equal when their items are equal.
(define (joy-equal? x y bindings)
  (let ((x (joy-walk-in bindings x)) (y (joy-walk-in bindings y)))
    (cond
      ((and (boolean? x) (number? y)) (= (if x 1 0) y))
      ((and (number? x) (boolean? y)) (= x (if y 1 0)))
      ((and (number? x) (char? y)) (= x (char->integer y)))
      ((and (char? x) (number? y)) (= (char->integer x) y))
      ((and (number? x) (number? y)) (= x y))
      ((and (list? x) (list? y))
        (and (= (length x) (length y))
          (let loop ((l1 x) (l2 y))
            (or (null? l1)
              (and (joy-equal? (car l1) (car l2) bindings) (loop (cdr l1) (cdr l2)))))))
      (else (equal? x y)))))

(define (joy-member? x items bindings)
  (exists (lambda (item) (joy-equal? item x bindings)) items))

;; The numeric value of a boolean or a character. Other values stay as they are.
(define (joy-ordinal x)
  (cond ((boolean? x) (if x 1 0))
    ((char? x) (char->integer x))
    (else x)))

;; -1, 0 or 1 when X is less than, equal to or more than Y. #f if the two
;; values have no order.
(define (joy-compare x y)
  (let ((a (joy-ordinal x)) (b (joy-ordinal y)))
    (cond
      ((and (real? a) (real? b)) (cond ((< a b) -1) ((> a b) 1) (else 0)))
      ((and (string? a) (string? b)) (cond ((string<? a b) -1) ((string>? a b) 1) (else 0)))
      ((and (symbol? a) (symbol? b))
        (joy-compare (symbol->string a) (symbol->string b)))
      (else #f))))

;; Apply TEST (one of < > <= >=) to the order of X and Y.
(define (joy-relation test x y)
  (let ((order (joy-compare x y)))
    (if order
      (test order 0)
      (joy-err "Values of these types cannot be ordered"))))

;; X if the order of X and Y satisfies KEEP-X?, and Y if not.
(define (joy-extreme keep-x? x y)
  (let ((order (joy-compare x y)))
    (cond ((not order) (joy-err "Values of these types cannot be ordered"))
      ((keep-x? order 0) x)
      (else y))))

;;; ---- Helpers for aggregates ----

;; The members of a list or a string as a list. #f for any other value.
(define (joy-members x)
  (cond ((list? x) x)
    ((string? x) (string->list x))
    (else #f)))

;; A pair of the first member and the rest of a list or a string that is not
;; empty. #f for any other value.
(define (joy-split-first x)
  (cond ((pair? x) (cons (car x) (cdr x)))
    ((and (string? x) (> (string-length x) 0))
      (cons (string-ref x 0) (substring x 1 (string-length x))))
    (else #f)))

;; For a list or a string that is not empty: a pair of the part before the
;; last member and the last member. Any other value gives #f.
(define (joy-split-last x)
  (cond ((pair? x)
          (let ((backward (reverse x)))
            (cons (reverse (cdr backward)) (car backward))))
    ((and (string? x) (> (string-length x) 0))
      (let ((n (string-length x)))
        (cons (substring x 0 (- n 1)) (string-ref x (- n 1)))))
    (else #f)))

(define (joy-list-take n items)
  (if (or (<= n 0) (null? items))
    '()
    (cons (car items) (joy-list-take (- n 1) (cdr items)))))

(define (joy-list-drop n items)
  (if (or (<= n 0) (null? items))
    items
    (joy-list-drop (- n 1) (cdr items))))

;; Is N a member of the set SET? SET is an integer and can be negative.
(define (joy-set-member? set n)
  (and (>= n 0)
    (if (< n (bitwise-length set))
      (bitwise-bit-set? set n)
      (< set 0))))

;; The character with code N, or an err result if N is not a character code.
(define (joy-char n)
  (if (and (joy-exact-integer? n) (or (<= 0 n #xD7FF) (<= #xE000 n #x10FFFF)))
    (integer->char n)
    (joy-err "Not a valid character code")))

;; Push each member of MEMBERS, and run QUOT after each push.
(define (joy-step-members quot members m)
  (let loop ((in members) (m m))
    (if (null? in)
      (joy-ok m)
      (joy-bind (next (joy-exec quot (joy-push m (car in))))
        (loop (cdr in) next)))))

;;; ---- Words: stack ----

;; X dup -> X X
(joy-prim-list (dup x) (list x x))
;; X pop ->
(joy-word (pop m x) (joy-ok m))
;; Do nothing.
(joy-word (id m) (joy-ok m))
;; X Y swap -> Y X
(joy-prim-list (swap top next) (list next top))
;; X Y Z rotate -> Z Y X
(joy-prim-list (rotate top next third) (list third next top))
;; X Y dup2 -> X Y X Y
(joy-prim-list (dup2 top next) (list top next top next))
;; X Y pop2 ->
(joy-word (pop2 m top next) (joy-ok m))
;; A B C D swap2 -> C D A B
(joy-prim-list (swap2 top n3 n2 n1) (list n2 n1 top n3))
;; X Y Z rollup -> Z X Y
(joy-word (rollup m top next third)
  (joy-ok (joy-push (joy-push (joy-push m top) third) next)))
;; X Y Z rolldown -> Y Z X
(joy-word (rolldown m top next third)
  (joy-ok (joy-push (joy-push (joy-push m next) top) third)))
;; X Y over -> X Y X
(joy-prim-list (over top next) (list next top next))
;; X Y tuck -> Y X Y
(joy-prim-list (tuck top next) (list top next top))
;; X Y nip -> Y
(joy-prim (nip top next) top)

;; X(n) ... X(0) n pick -> X(n) ... X(0) X(n)  (X(0) is the top item.)
(joy-word (pick m n)
  (let ((items (joy-stack-list m)))
    (if (and (joy-exact-integer? n) (< -1 n (length items)))
      (joy-ok (joy-push m (list-ref items n)))
      (joy-err "pick index out of bounds"))))

;; ... stack -> ... [list of the stack, top item first]
(joy-word (stack m) (joy-ok (joy-push m (joy-stack-list m))))

;; ... size -> ... n. This word counts the items on the stack. The Joy book
;; defines size as the number of members of an aggregate. Use length for that.
(joy-word (size m) (joy-ok (joy-push m (joy-stack-size m))))

;; ... clear ->
(joy-word (clear m) (joy-ok (joy-with-stack m deque-empty)))

;; X peek -> X X
(joy-word (peek m)
  (joy-bind (top (joy-peek m))
    (joy-ok (joy-push m top))))

;;; ---- Words: arithmetic ----

;; The words that follow use two-item stack effects such as X Y + -> Z.
;; Their arguments are named top and next, so X is next and Y is top.

(joy-prim (+ top next)
  (let ((x next) (y top))
    (cond ((and (number? x) (number? y)) (+ x y))
      ((and (char? x) (integer? y)) (joy-char (+ (char->integer x) y)))
      (else (joy-err "type error: + expects two numbers or a char and an integer")))))

(joy-prim (- top next)
  (let ((x next) (y top))
    (cond ((and (number? x) (number? y)) (- x y))
      ((and (char? x) (integer? y)) (joy-char (- (char->integer x) y)))
      ((and (char? x) (char? y)) (- (char->integer x) (char->integer y)))
      (else (joy-err "type error: - expects two numbers, a char and an integer, or two chars")))))

(joy-prim (* top next)
  (if (and (number? top) (number? next))
    (* next top)
    (joy-err "type error: * expects numbers")))

;; Two exact integers give an integer quotient. Other numbers give a float.
(joy-prim (/ top next)
  (let ((x next) (y top))
    (cond ((not (and (number? x) (number? y))) (joy-err "type error: / expects numbers"))
      ((zero? y) (joy-err "Division by zero"))
      ((and (exact? x) (integer? x) (exact? y) (integer? y)) (quotient x y))
      (else (/ (inexact x) (inexact y))))))

;; X Y div -> quotient remainder
(joy-prim-list (div top next)
  (cond ((not (and (integer? top) (integer? next))) (joy-err "type error: div expects integers"))
    ((zero? top) (joy-err "Division by zero"))
    (else (list (remainder next top) (quotient next top)))))

(joy-prim (rem top next)
  (cond ((not (and (integer? top) (integer? next))) (joy-err "type error: rem expects integers"))
    ((zero? top) (joy-err "Division by zero"))
    (else (remainder next top))))

(joy-prim (abs x) (if (number? x) (abs x) (joy-err "abs expects number")))
(joy-prim (neg x) (if (number? x) (- x) (joy-err "neg expects number")))
(joy-prim (sign x)
  (if (number? x)
    (cond ((> x 0) 1) ((< x 0) -1) (else 0))
    (joy-err "sign expects number")))
(joy-prim (max top next) (joy-extreme >= next top))
(joy-prim (min top next) (joy-extreme <= next top))
(joy-prim (sqrt x) (if (number? x) (sqrt x) (joy-err "sqrt expects number")))

;; X Y pow -> X to the power Y
(joy-prim (pow top next)
  (cond ((not (and (number? top) (number? next))) (joy-err "pow expects numbers"))
    ((and (zero? next) (negative? top)) (joy-err "Division by zero"))
    (else (expt next top))))

(joy-prim (succ x)
  (cond ((char? x) (joy-char (+ (char->integer x) 1)))
    ((number? x) (+ x 1))
    (else (joy-err "succ expects char or number"))))
(joy-prim (pred x)
  (cond ((char? x) (joy-char (- (char->integer x) 1)))
    ((number? x) (- x 1))
    (else (joy-err "pred expects char or number"))))

;;; ---- Words: comparison and logic ----

;; The equality words need the bindings, to follow logic variables.
(joy-word (= m top next)
  (joy-ok (joy-push m (joy-equal? next top (joy-bindings m)))))
(joy-word (not= m top next)
  (joy-ok (joy-push m (not (joy-equal? next top (joy-bindings m))))))

(joy-prim (< top next) (joy-relation < next top))
(joy-prim (> top next) (joy-relation > next top))
(joy-prim (<= top next) (joy-relation <= next top))
(joy-prim (>= top next) (joy-relation >= next top))
(joy-prim (compare top next)
  (or (joy-compare next top)
    (joy-err "Values of these types cannot be ordered")))

(joy-prim (zero? x) (if (number? x) (= x 0) #f))
(joy-prim (pos? x) (if (number? x) (> x 0) #f))
(joy-prim (neg? x) (if (number? x) (< x 0) #f))
(joy-prim (odd? x) (if (integer? x) (odd? x) #f))
(joy-prim (even? x) (if (integer? x) (even? x) #f))
(joy-prim (small x)
  (cond ((list? x) (< (length x) 2))
    ((string? x) (< (string-length x) 2))
    ((integer? x) (or (= x 0) (= x 1)))
    (else #f)))

;; and, or, xor and not work on two booleans or on two sets.
(joy-prim (and top next)
  (let ((x next) (y top))
    (cond ((and (boolean? x) (boolean? y)) (and x y))
      ((and (joy-exact-integer? x) (joy-exact-integer? y)) (bitwise-and x y))
      (else (joy-err "and expects booleans or integers")))))
(joy-prim (or top next)
  (let ((x next) (y top))
    (cond ((and (boolean? x) (boolean? y)) (or x y))
      ((and (joy-exact-integer? x) (joy-exact-integer? y)) (bitwise-ior x y))
      (else (joy-err "or expects booleans or integers")))))
(joy-prim (xor top next)
  (let ((x next) (y top))
    (cond ((and (boolean? x) (boolean? y)) (not (eq? x y)))
      ((and (joy-exact-integer? x) (joy-exact-integer? y)) (bitwise-xor x y))
      (else (joy-err "xor expects booleans or integers")))))
(joy-prim (not x)
  (cond ((boolean? x) (not x))
    ((joy-exact-integer? x) (bitwise-not x))
    (else (joy-err "not expects boolean or integer"))))

(joy-prim (integer x) (integer? x))
(joy-prim (boolean x) (boolean? x))
(joy-prim (list x) (list? x))
(joy-prim (symbol x) (symbol? x))
(joy-prim (char x) (char? x))
(joy-prim (string x) (string? x))

;; X null -> B. True for an empty aggregate, a zero and false.
(joy-prim (null x)
  (cond ((null? x) #t)
    ((and (string? x) (zero? (string-length x))) #t)
    ((and (number? x) (zero? x)) #t)
    ((and (boolean? x) (not x)) #t)
    (else #f)))

(joy-prim (ord x) (if (char? x) (char->integer x) (joy-err "ord expects char")))
(joy-prim (chr x) (if (joy-exact-integer? x) (joy-char x) (joy-err "chr expects int")))

;;; ---- Words: aggregates ----

;; X A cons -> A with X as its first member
(joy-prim (cons top next)
  (if (list? top) (cons next top) (joy-err "cons expects a list")))
;; A X swons -> A with X as its first member
(joy-prim (swons top next)
  (if (list? next) (cons top next) (joy-err "swons expects a list")))
;; A X snoc -> A with X as its last member (A is a list or a string)
(joy-prim (snoc top next)
  (cond ((list? next) (append next (list top)))
    ((and (string? next) (char? top)) (string-append next (string top)))
    (else (joy-err "snoc expects list or string+char"))))

(joy-prim (first x)
  (let ((parts (joy-split-first x)))
    (if parts (car parts) (joy-err "first expects a non-empty list or string"))))
(joy-prim (rest x)
  (let ((parts (joy-split-first x)))
    (if parts (cdr parts) (joy-err "rest expects a non-empty list or string"))))

;; A uncons -> first rest   (the rest is on top)
(joy-prim-list (uncons x)
  (let ((parts (joy-split-first x)))
    (if parts
      (list (cdr parts) (car parts))
      (joy-err "uncons expects a non-empty list or string"))))
;; A unswons -> rest first   (the first member is on top)
(joy-prim-list (unswons x)
  (let ((parts (joy-split-first x)))
    (if parts
      (list (car parts) (cdr parts))
      (joy-err "unswons expects a non-empty list or string"))))
;; A uncons-bot -> last init   (everything before the last member is on top)
(joy-prim-list (uncons-bot x)
  (let ((parts (joy-split-last x)))
    (if parts
      (list (car parts) (cdr parts))
      (joy-err "uncons-bot expects a non-empty list or string"))))

(joy-prim (length x)
  (cond ((list? x) (length x))
    ((string? x) (string-length x))
    (else (joy-err "length expects a list or string"))))

(joy-prim (reverse x)
  (cond ((list? x) (reverse x))
    ((string? x) (list->string (reverse (string->list x))))
    (else (joy-err "reverse expects a list or string"))))

;; S T append -> S followed by T (two lists or two strings)
(joy-prim (append top next)
  (let ((x next) (y top))
    (cond ((and (list? x) (list? y)) (append x y))
      ((and (string? x) (string? y)) (string-append x y))
      (else (joy-err "append expects two lists or two strings")))))

;; A n take -> the first n members of A
(joy-prim (take top next)
  (if (and (integer? top) (list? next))
    (joy-list-take top next)
    (joy-err "take expects int and list")))
;; A n drop -> A without its first n members
(joy-prim (drop top next)
  (if (and (integer? top) (list? next))
    (joy-list-drop top next)
    (joy-err "drop expects int and list")))
;; A n at -> the member of A at position n (the first position is 0)
(joy-prim (at top next)
  (if (and (joy-exact-integer? top) (list? next))
    (if (< -1 top (length next))
      (list-ref next top)
      (joy-err "at index out of bounds"))
    (joy-err "at expects int and list")))

;; X A in -> B. Is X a member of A?
(joy-word (in m top next)
  (let ((a top) (x next))
    (joy-ok (joy-push m
              (cond ((and (joy-exact-integer? a) (joy-exact-integer? x)) (joy-set-member? a x))
                ((list? a) (joy-member? x a (joy-bindings m)))
                (else #f))))))
;; A X has -> B. Is X a member of A?
(joy-word (has m top next)
  (let ((a next) (x top))
    (joy-ok (joy-push m
              (cond ((and (joy-exact-integer? a) (joy-exact-integer? x)) (joy-set-member? a x))
                ((list? a) (joy-member? x a (joy-bindings m)))
                (else #f))))))

;; The set words work on integers. A set holds the members 0 to 63.
(joy-prim (union top next)
  (if (and (joy-exact-integer? top) (joy-exact-integer? next))
    (bitwise-ior next top)
    (joy-err "union expects set integers")))
(joy-prim (intersection top next)
  (if (and (joy-exact-integer? top) (joy-exact-integer? next))
    (bitwise-and next top)
    (joy-err "intersection expects set integers")))
(joy-prim (difference top next)
  (if (and (joy-exact-integer? top) (joy-exact-integer? next))
    (bitwise-and next (bitwise-not top))
    (joy-err "difference expects set integers")))
(joy-prim (setsize) joy-setsize)

;;; ---- Words: output ----

;; X . -> and X print ->. Both write X. The period writes X and a newline
;; when the stack is not empty, so a program can end a line with a period.
(joy-word (dot m)
  (if (deque-empty? (joy-machine-stack m))
    (joy-ok m)
    (joy-pop-args m (x)
      (joy-write x (joy-bindings m))
      (newline)
      (joy-ok m))))
(joy-word (print m x) (joy-write x (joy-bindings m)) (newline) (joy-ok m))
(joy-word (put m x) (joy-write x (joy-bindings m)) (display " ") (joy-ok m))

;; List all words in alphabetical order.
(joy-word (words m)
  (for-each (lambda (name) (display name) (display " "))
    (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
      (joy-word-names m)))
  (newline)
  (joy-ok m))

;;; ---- Words: combinators ----

;; [P] i -> the effect of P
(joy-word (i m quot)
  (if (list? quot)
    (joy-exec quot m)
    (joy-err "i expects a quotation")))

;; X [P] dip -> the effect of P, then X
(joy-word (dip m quot)
  (if (list? quot)
    (joy-pop-args m (x)
      (joy-bind (done (joy-exec quot m))
        (joy-ok (joy-push done x))))
    (joy-err "dip expects a quotation")))

;; X Y [P] dip2 -> the effect of P, then X Y
(joy-word (dip2 m quot top next)
  (if (list? quot)
    (joy-bind (done (joy-exec quot m))
      (joy-ok (joy-push (joy-push done next) top)))
    (joy-err "dip2 expects a quotation")))

;; [B] [T] [E] ifte -> the effect of T if B is true, else the effect of E.
;; B runs against the stack, and its effect on the stack does not stay.
(joy-word (ifte m else-quot then-quot condition)
  (joy-bind (tested (joy-condition m condition))
    (joy-exec (if (car tested) then-quot else-quot) (cdr tested))))

;; B [T] [E] branch -> the effect of T if B is true, else the effect of E
(joy-word (branch m else-quot then-quot condition)
  (joy-exec (if (joy-truthy? condition) then-quot else-quot) m))

;; [[[B1] T1 ...] [[B2] T2 ...] ... [D]] cond -> run the program after the
;; first condition that is true. If no condition is true, run D.
(joy-word (cond m clauses)
  (let loop ((c clauses) (m m))
    (cond
      ((not (list? c)) (joy-err "cond expects a list of clauses"))
      ((null? c) (joy-ok m))
      ((not (list? (car c))) (joy-err "cond clauses must be lists"))
      ((null? (cdr c)) (joy-exec (car c) m))
      ((null? (car c)) (joy-err "cond clause is empty"))
      (else
        (joy-bind (tested (joy-condition m (caar c)))
          (if (car tested)
            (joy-exec (cdar c) (cdr tested))
            (loop (cdr c) (cdr tested))))))))

;; A [P] map -> a list of the result of P for each member of A.
;; P runs on each member alone. What else P leaves on the stack is dropped.
(joy-word (map m quot lst)
  (if (list? lst)
    (let loop ((in lst) (out '()) (m m))
      (if (null? in)
        (joy-ok (joy-push m (reverse out)))
        (joy-bind (ran (joy-run-isolated m quot (list (car in))))
          (loop (cdr in) (cons (car ran) out) (cdr ran)))))
    (joy-err "map expects a list")))

;; A [P] filter -> a list of the members of A where P is true
(joy-word (filter m quot lst)
  (if (list? lst)
    (let loop ((in lst) (out '()) (m m))
      (if (null? in)
        (joy-ok (joy-push m (reverse out)))
        (joy-bind (ran (joy-run-isolated m quot (list (car in))))
          (loop (cdr in)
            (if (joy-truthy? (car ran)) (cons (car in) out) out)
            (cdr ran)))))
    (joy-err "filter expects a list")))

;; A [P] step -> the effect of P after each member of A is pushed
(joy-word (step m quot obj)
  (let ((members (joy-members obj)))
    (if members
      (joy-step-members quot members m)
      (joy-err "step expects a list or string"))))

;; A V [P] fold -> V is the start value. P combines it with each member of A.
(joy-word (fold m quot init obj)
  (let ((members (joy-members obj)))
    (if members
      (joy-step-members quot members (joy-push m init))
      (joy-err "fold expects a list or string"))))

;; N [P] times -> the effect of P, N times
(joy-word (times m quot n)
  (if (integer? n)
    (let loop ((count n) (m m))
      (if (<= count 0)
        (joy-ok m)
        (joy-bind (next (joy-exec quot m))
          (loop (- count 1) next))))
    (joy-err "times expects an integer count")))

;; [B] [D] while -> run D as long as B is true
(joy-word (while m body test)
  (let loop ((m m))
    (joy-bind (tested (joy-condition m test))
      (if (car tested)
        (joy-bind (next (joy-exec body (cdr tested)))
          (loop next))
        (joy-ok (cdr tested))))))

;; The next four words run P on the stack as it is and keep one result. The
;; stack below the arguments that P consumes stays as it was.

;; [P] nullary -> R
(joy-word (nullary m quot)
  (joy-bind (ran (joy-run-isolated m quot '()))
    (joy-ok (joy-push (cdr ran) (car ran)))))

;; X [P] unary -> R
(joy-word (unary m quot x)
  (joy-bind (ran (joy-run-isolated m quot (list x)))
    (joy-ok (joy-push (cdr ran) (car ran)))))

;; X Y [P] binary -> R
(joy-word (binary m quot x y)
  (joy-bind (ran (joy-run-isolated m quot (list y x)))
    (joy-ok (joy-push (cdr ran) (car ran)))))

;; X [P1] [P2] cleave -> R1 R2, where P1 and P2 each run on X
(joy-word (cleave m q2 q1 x)
  (joy-bind (first-ran (joy-run-isolated m q1 (list x)))
    (joy-bind (second-ran (joy-run-isolated (cdr first-ran) q2 (list x)))
      (joy-ok (joy-push (joy-push (cdr second-ran) (car first-ran)) (car second-ran))))))

;; X Y [P1] [P2] spread -> R1 R2, where P1 runs on X and P2 runs on Y
(joy-word (spread m q2 q1 y x)
  (joy-bind (first-ran (joy-run-isolated m q1 (list x)))
    (joy-bind (second-ran (joy-run-isolated (cdr first-ran) q2 (list y)))
      (joy-ok (joy-push (joy-push (cdr second-ran) (car first-ran)) (car second-ran))))))

;; L [P] infra -> P runs on a stack that holds the members of L, with the
;; first member on top. The result is the list of the new stack.
(joy-word (infra m quot lst)
  (if (list? lst)
    (joy-bind (done (joy-exec quot (joy-with-stack m (list->deque lst))))
      (joy-ok (joy-push (joy-with-stack done (joy-machine-stack m))
                (joy-stack-list done))))
    (joy-err "infra expects a list")))

;;; ---- Words: recursion ----

;; [P] [T] [R1] [R2] linrec -> If P is true, run T. If not, run R1, then
;; run the whole linrec again, then run R2.
(joy-word (linrec m r2 r1 t p)
  (let rec ((m m))
    (joy-bind (tested (joy-condition m p))
      (if (car tested)
        (joy-exec t (cdr tested))
        (joy-thread (cdr tested) (joy-exec r1) (rec) (joy-exec r2))))))

;; [P] [T] [R1] [R2] binrec -> If P is true, run T. If not, run R1. R1 leaves
;; two values. Run the whole binrec on each value, then run R2.
(joy-word (binrec m r2 r1 t p)
  (let rec ((m m))
    (joy-bind (tested (joy-condition m p))
      (if (car tested)
        (joy-exec t (cdr tested))
        (joy-thread (cdr tested)
          (joy-exec r1) (rec) (joy-exec '(swap)) (rec) (joy-exec r2))))))

;; X [I] [C] primrec -> For an integer X, R starts as the result of I. For
;; each integer n from 1 to X, C combines n with R. For a list or a string X,
;; C combines each member with R, from the last member to the first.
(joy-word (primrec m step init x)
  (cond
    ((integer? x)
      (let loop ((n x) (m m))
        (if (<= n 0)
          (joy-exec init m)
          (joy-thread m (joy-push-step n) (loop (- n 1)) (joy-exec step)))))
    ((joy-members x)
      => (lambda (members)
           (let loop ((in members) (m m))
             (if (null? in)
               (joy-exec init m)
               (joy-thread m (joy-push-step (car in)) (loop (cdr in)) (joy-exec step))))))
    (else (joy-err "primrec expects integer, list or string"))))

;; Push X on the machine. The result form lets joy-thread use it in a sequence.
(define (joy-push-step x m) (joy-ok (joy-push m x)))

;; [P] [T] [R1] [R2] genrec -> If P is true, run T. If not, run R1. Then
;; push the quotation [[P] [T] [R1] [R2] genrec] and run R2. R2 decides
;; if and where the recursion happens.
(joy-word (genrec m r2 r1 t p)
  (joy-bind (tested (joy-condition m p))
    (if (car tested)
      (joy-exec t (cdr tested))
      (joy-bind (after-r1 (joy-exec r1 (cdr tested)))
        (joy-exec r2 (joy-push after-r1 (list p t r1 r2 'genrec)))))))

;; T [LEAF] [COMBINE] treerec -> If T is not a list, run LEAF. If T is a
;; list, push the program [LEAF] [COMBINE] treerec and run COMBINE. COMBINE,
;; for example map, applies that program to the children of T.
(joy-word (treerec m comb leaf)
  (joy-bind (tree (joy-peek m))
    (if (list? tree)
      (joy-exec comb (joy-push m (list leaf comb 'treerec)))
      (joy-exec leaf m))))

;;; ---- Words: logic ----

;; hole -> V. V is a new free logic variable.
(joy-word (hole m)
  (let ((fresh (joy-fresh-var m)))
    (joy-ok (joy-push (cdr fresh) (car fresh)))))

;; X Y unify -> B. B is true if X and Y can be equal. In that case the
;; machine keeps the bindings that make them equal.
(joy-word (unify m)
  (joy-pop-args m (u v)
    (let ((attempt (joy-try-unify m u v)))
      (joy-ok (joy-push (cdr attempt) (car attempt))))))

;; Y ... X unify-ends -> B. This unifies the top item X with the bottom
;; item Y and removes both.
(joy-word (unify-ends m)
  (joy-pop-args m (u)
    (let ((bottom (joy-shift m)))
      (if bottom
        (let ((attempt (joy-try-unify (cdr bottom) u (car bottom))))
          (joy-ok (joy-push (cdr attempt) (car attempt))))
        (joy-err "Deque underflow")))))

;; [B] [T] [E] lifte -> Like ifte. If B is false, the bindings that B made
;; are undone before E runs.
(joy-word (lifte m else-quot then-quot condition)
  (joy-bind (tested (joy-condition m condition))
    (if (car tested)
      (joy-exec then-quot (cdr tested))
      (joy-exec else-quot (joy-with-bindings (cdr tested) (joy-bindings m))))))

;;; ---- Words: deque ----

;; Y ... X pull -> ... X Y. This moves the bottom item to the top.
(joy-word (pull m)
  (let ((bottom (joy-shift m)))
    (if bottom
      (joy-ok (joy-push (cdr bottom) (car bottom)))
      (joy-err "Deque underflow"))))

;; X put-bot -> This puts X below the bottom of the stack.
(joy-word (put-bot m x) (joy-ok (joy-unshift m x)))

;; mode -> M. M is the value of the mode setting. A program can read and
;; write the setting. The interpreter does not use it.
(joy-word (mode m) (joy-ok (joy-push m (joy-mode m))))
(joy-word (set-mode m value) (joy-ok (joy-with-mode m value)))

;;; ---- Words: files ----

;; Places where include looks for a file. The last one is the library
;; directory of the Python version of Joy next to this one.
(define joy-library-dirs '("" "lib/" "../PY_JOY/"))

(define (joy-find-library name)
  (let loop ((dirs joy-library-dirs))
    (cond ((null? dirs) #f)
      ((file-exists? (string-append (car dirs) name))
        (string-append (car dirs) name))
      (else (loop (cdr dirs))))))

;; "name" include -> The effect of the program in the file.
(joy-word (include m filename)
  (cond ((not (string? filename)) (joy-err "include expects a string filename"))
    ((joy-find-library filename)
      => (lambda (path)
           (joy-eval-text (call-with-input-file path get-string-all) m)))
    (else (joy-err (string-append "include file not found: " filename)))))

;;; ---- Aliases and library words ----

(joy-alias! 'equal '=)
(joy-alias! 'eql '=)
(joy-alias! 'neql 'not=)
(joy-alias! '!= 'not=)
(joy-alias! 'mod 'rem)
(joy-alias! 'concat 'append)
(joy-alias! 'small? 'small)
(joy-alias! tok-end 'dot)

(joy-define dupd [dup] dip)
(joy-define swapd [swap] dip)
(joy-define rolldownd [rolldown] dip)
(joy-define rollupd [rollup] dip)
(joy-define popd [pop] dip)

;; A result value is [ok X] or [err E]. map-ok and bind-ok take the
;; quotation below the result and leave one result.
(joy-define ok [] cons [ok] swap concat)
(joy-define err [] cons [err] swap concat)
(joy-define is-ok? first [ok] first =)
(joy-define is-err? first [err] first =)
(joy-define unwrap rest first)
(joy-define map-ok [is-ok?] [unwrap swap i ok] [popd] ifte)
(joy-define bind-ok [is-ok?] [unwrap swap i] [popd] ifte)

;;; ---- Running programs ----

;; A machine with an empty stack, no definitions of its own and no bindings.
(define (joy-initial-machine)
  (make-joy-machine deque-empty
    (make-joy-context imap-empty imap-empty 0 'stack)))

(define (joy-describe-exception ex)
  (call-with-string-output-port
    (lambda (port)
      (if (condition? ex)
        (display-condition ex port)
        (write ex port)))))

;; Run PROGRAM on M. A Scheme exception in a word becomes an err result.
(define (joy-guarded-exec program m)
  (guard (ex (else (joy-err (joy-describe-exception ex))))
    (joy-exec program m)))

;; Run the whole text TEXT on M. Text that stops inside a form is an error.
(define (joy-eval-text text m)
  (let ((program (joy-tokenize text)))
    (if (joy-incomplete? program)
      (joy-err (string-append "Unexpected end of input: " (joy-result-value program)))
      (joy-guarded-exec program m))))

(define (joy-report-error message)
  (display "ERROR: ") (display message) (newline))

;; Read a line, run it and print the stack, until the end of the input. A
;; line that has an error leaves the machine as it was before the line.
;; A form that continues on the next line gets a longer prompt.
(define (joy-repl machine)
  (let loop ((m machine) (pending ""))
    (display (if (string=? pending "") "> " ">> "))
    (flush-output-port (current-output-port))
    (let ((line (get-line (current-input-port))))
      (if (eof-object? line)
        (display "\nGoodbye.\n")
        (let* ((text (string-append pending line "\n"))
                (program (joy-tokenize text)))
          (if (joy-incomplete? program)
            (loop m text)
            (let ((res (joy-guarded-exec program m)))
              (cond ((joy-err? res)
                      (joy-report-error (joy-result-value res))
                      (loop m ""))
                (else
                  (joy-print-stack (joy-result-value res))
                  (loop (joy-result-value res) ""))))))))))

;; Run the program in FILENAME ("-" means standard input), then print the
;; stack. On an error, print the message and exit with status 1.
(define (joy-run-file filename machine)
  (cond
    ((and (not (string=? filename "-")) (not (file-exists? filename)))
      (joy-report-error (string-append "file not found: " filename))
      (exit 1))
    (else
      (let ((res (joy-eval-text
                   (if (string=? filename "-")
                     (get-string-all (current-input-port))
                     (call-with-input-file filename get-string-all))
                   machine)))
        (cond ((joy-err? res)
                (joy-report-error (joy-result-value res))
                (exit 1))
          (else (joy-print-stack (joy-result-value res))))))))

;;; ---- Entry point ----

(let ((args (command-line-arguments)))
  (if (null? args)
    (begin
      (display "SC_Joy. Type 'words' to list commands.\n")
      (joy-repl (joy-initial-machine)))
    (joy-run-file (car args) (joy-initial-machine))))
