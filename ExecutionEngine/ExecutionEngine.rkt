#lang racket

;token constuctor for tokens with a value
(struct token (type val) #:transparent)

; Convenience constructor for tokens without a value
(define (make-token type) (token type #f))

; strip-comments : String -> String
; Removes /* ... */ block comments from source, replacing them with a space.
(define (strip-comments src)
  (let loop ([chars (string->list src)]
             [in-comment? #f]
             [result '()])
    (cond
      ; Base case: no more characters
      [(null? chars)  (list->string (reverse result))]

      ; Currently in a comment — look for closing */
      [in-comment?
       (if (and (char=? (car chars) #\*)
                (pair? (cdr chars))
                (char=? (cadr chars) #\/))
           (loop (cddr chars) #f result)           ; exit comment, skip the */
           (loop (cdr chars) #t result))] ; stay in comment, skip char

      ; Not in a comment — look for opening /*
      [else
       (if (and (char=? (car chars) #\/)
                (pair? (cdr chars))
                (char=? (cadr chars) #\*))
           (loop (cddr chars) #t (cons #\space result)) ; enter comment, add a space
           (loop (cdr chars) #f (cons (car chars) result)))]))) ; keep the character



(define (string->keyword-or-id str)
  (cond
    [(string=? str "IF")    (make-token 'IF-TOK)]
    [(string=? str "THEN")  (make-token 'THEN-TOK)]
    [(string=? str "ELSE")  (make-token 'ELSE-TOK)]
    [(string=? str "WHILE") (make-token 'WHILE-TOK)]
    [(string=? str "DO")    (make-token 'DO-TOK)]
    [(string=? str "END")   (make-token 'END-TOK)]
    [(string=? str "PRINT") (make-token 'PRINT-TOK)]
    [else (token 'ID-TOK str)]))  ; not a keyword, must be an identifier



; read-word : (Listof Char) -> (values String (Listof Char))
(define (read-word chars)
  (let loop ([chars chars]
             [result '()])
    (cond
      [(null? chars) (values (list->string (reverse result)) chars)]
      
      [(or (char-alphabetic? (car chars))
           (char-numeric? (car chars))
           (char=? (car chars) #\_)
           (char=? (car chars) #\-))
       (loop (cdr chars) (cons (car chars) result))]
      
      [else (values (list->string (reverse result)) chars)])))



; read-number : (Listof Char) Boolean -> (values Token (Listof Char))
(define (read-number chars signed?)
  (let* ([sign-char (if signed? (list (car chars)) '())]
         [chars     (if signed? (cdr chars) chars)])
    (let loop ([chars chars]
               [result sign-char]
               [seen-dot? #f])
      (define (finish)
        (if (or (null? result)
                (and signed? (null? (cdr result))))
            (error "Lexical error: expected digits after sign")
            (values (token (if seen-dot? 'FP-TOK 'INT-TOK)
                           (string->number (list->string (reverse result))))
                    chars)))
      (cond
        [(null? chars) (finish)]
        [(and (char=? (car chars) #\0)
              (pair? (cdr chars))
              (char-numeric? (cadr chars))
              (or (null? result)
                  (null? (cdr result))))
         (error "Lexical error: leading zero in integer")]
        [(char=? (car chars) #\.)
         (if seen-dot?
             (error "Lexical error: multiple decimal points in number")
             (loop (cdr chars) (cons (car chars) result) #t))]
        [(char-numeric? (car chars))
         (loop (cdr chars) (cons (car chars) result) seen-dot?)]
        [else (finish)]))))



; tokenize : String -> (Listof Token)
; Converts a source string into a flat list of tokens.
(define (tokenize src)
  (let loop ([chars (string->list (strip-comments src))]
             [result '()])
    (cond
      ; Base case: no more characters
      [(null? chars) (reverse result)]

      ; Skip whitespace
      [(char-whitespace? (car chars))
       (loop (cdr chars) result)]

      ; Keyword or identifier — starts with a letter or underscore
      [(or (char-alphabetic? (car chars))
           (char=? (car chars) #\_))
       (let-values ([(word rest) (read-word chars)])
         (loop rest (cons (string->keyword-or-id word) result)))]

      ; Number — starts with a digit
      [(char-numeric? (car chars))
       (let-values ([(tok rest) (read-number chars #f)])
         (loop rest (cons tok result)))]

      ; Signed number or operator — starts with + or -
      [(and (or (char=? (car chars) #\+)
                (char=? (car chars) #\-))
            (pair? (cdr chars))
            (char-numeric? (cadr chars)))
       (let-values ([(tok rest) (read-number chars #t)])
         (loop rest (cons tok result)))]

      ; Single and double character tokens
      [(char=? (car chars) #\;)  (loop (cdr chars) (cons (make-token 'SEMI-TOK) result))]
      [(char=? (car chars) #\()  (loop (cdr chars) (cons (make-token 'LPAREN-TOK) result))]
      [(char=? (car chars) #\))  (loop (cdr chars) (cons (make-token 'RPAREN-TOK) result))]
      [(char=? (car chars) #\*)  (loop (cdr chars) (cons (make-token 'MULT-TOK) result))]
      [(char=? (car chars) #\/)  (loop (cdr chars) (cons (make-token 'DIV-TOK) result))]
      [(char=? (car chars) #\=)  (loop (cdr chars) (cons (make-token 'EQ-TOK) result))]
      [(char=? (car chars) #\+)  (loop (cdr chars) (cons (make-token 'PLUS-TOK) result))]
      [(char=? (car chars) #\-)  (loop (cdr chars) (cons (make-token 'MINUS-TOK) result))]

      ; := or lexical error
      [(char=? (car chars) #\:)
       (if (and (pair? (cdr chars))
                (char=? (cadr chars) #\=))
           (loop (cddr chars) (cons (make-token 'ASSIGN-TOK) result))
           (error "Lexical error: expected '=' after ':'"))]

      ; != or lexical error
      [(char=? (car chars) #\!)
       (if (and (pair? (cdr chars))
                (char=? (cadr chars) #\=))
           (loop (cddr chars) (cons (make-token 'NEQ-TOK) result))
           (error "Lexical error: '!' must be followed by '='"))]

      ; > or >=
      [(char=? (car chars) #\>)
       (if (and (pair? (cdr chars))
                (char=? (cadr chars) #\=))
           (loop (cddr chars) (cons (make-token 'GTE-TOK) result))
           (loop (cdr chars) (cons (make-token 'GT-TOK) result)))]

      ; < or <=
      [(char=? (car chars) #\<)
       (if (and (pair? (cdr chars))
                (char=? (cadr chars) #\=))
           (loop (cddr chars) (cons (make-token 'LTE-TOK) result))
           (loop (cdr chars) (cons (make-token 'LT-TOK) result)))]

      ; Anything else is a lexical error
      [else (error (string-append "Lexical error: unexpected character: "
                                  (string (car chars))))])))



; current-token : (Listof Token) -> Token
; Peek at the next token without consuming it.
(define (current-token tokens)
  (if (null? tokens)
      (error "Parse error: unexpected end of input")
      (car tokens)))



; current-type : (Listof Token) -> Symbol
; Return just the type of the next token.
(define (current-type tokens)
  (token-type (current-token tokens)))



; expect : Symbol (Listof Token) -> (values Token (Listof Token))
; Consume the next token if it matches the expected type,
; otherwise raise a parse error.
(define (expect type tokens)
  (if (null? tokens)
      (error (string-append "Parse error: expected " (symbol->string type)
                            " but reached end of input"))
      (let ([tok (car tokens)])
        (if (eq? (token-type tok) type)
            (values tok (cdr tokens))
            (error (string-append "Parse error: expected "
                                  (symbol->string type)
                                  " but got "
                                  (symbol->string (token-type tok))))))))



; parse-factor : (Listof Token) -> (values Expr (Listof Token))
(define (parse-factor tokens)
  (case (current-type tokens)
    [(ID-TOK)
     (let-values ([(tok rest) (expect 'ID-TOK tokens)])
       (values (token-val tok) rest))]

    [(INT-TOK FP-TOK)
     (let-values ([(tok rest) (expect (current-type tokens) tokens)])
       (values (token-val tok) rest))]

    [(LPAREN-TOK)
     (let-values ([(_ rest1) (expect 'LPAREN-TOK tokens)])
       (let-values ([(expr rest2) (parse-expr rest1)])
         (let-values ([(_ rest3) (expect 'RPAREN-TOK rest2)])
           (values expr rest3))))]

    [else
     (error (string-append "Parse error: expected ID, number, or '(' but got "
                           (symbol->string (current-type tokens))))]))



; parse-term : (Listof Token) -> (values Term (Listof Token))
(define (parse-term tokens)
  (let-values ([(left rest) (parse-factor tokens)])
    (let loop ([left left] [rest rest])
      (case (current-type rest)
        [(MULT-TOK DIV-TOK)
         (let-values ([(op rest2) (expect (current-type rest) rest)])
           (let-values ([(right rest3) (parse-factor rest2)])
             (let ([node (if (eq? (token-type op) 'MULT-TOK)
                             (list '* left right)
                             (list '/ left right))])
               (loop node rest3))))]
        [else
         (values left rest)]))))



; parse-expr : (Listof Token) -> (values Expr (Listof Token)
(define (parse-expr tokens)
  (let-values ([(left rest) (parse-term tokens)])
    (let loop ([left left] [rest rest])
      (case (current-type rest)
        [(PLUS-TOK MINUS-TOK)
         (let-values ([(op rest2) (expect (current-type rest) rest)])
           (let-values ([(right rest3) (parse-term rest2)])
             (let ([node (if (eq? (token-type op) 'PLUS-TOK)
                             (list '+ left right)
                             (list '- left right))])
               (loop node rest3))))]
        [else
         (values left rest)]))))



; parse-comparison : (Listof Token) -> (values Comparison (Listof Token)
(define (parse-comparison tokens)
  (let-values ([(left rest1) (parse-expr tokens)])
    (let-values ([(op rest2) (expect (current-type rest1) rest1)])
      (let ([op-symbol (case (token-type op)
                         [(EQ-TOK)  '=]
                         [(NEQ-TOK) '!=]
                         [(GT-TOK)  '>]
                         [(GTE-TOK) '>=]
                         [(LT-TOK)  '<]
                         [(LTE-TOK) '<=]
                         [else (error "Parse error: expected relational operator")])])
        (let-values ([(right rest3) (parse-expr rest2)])
          (values (list op-symbol left right) rest3))))))



; parse-print-stmt : (Listof Token) -> (values Stmt (Listof Token)
(define (parse-print-stmt tokens)
  (let-values ([(_ rest1) (expect 'PRINT-TOK tokens)])
    (let-values ([(expr rest2) (parse-expr rest1)])
      (let-values ([(_ rest3) (expect 'SEMI-TOK rest2)])
        (values (list 'print expr) rest3)))))



; parse-assign-stmt : (Listof Token) -> (values Assignment (Listof Token)
(define (parse-assign-stmt tokens)
  (let-values ([(id rest1) (expect 'ID-TOK tokens)])
    (let-values ([(_ rest2) (expect 'ASSIGN-TOK rest1)])
      (let-values ([(expr rest3) (parse-expr rest2)])
        (let-values ([(_ rest4) (expect 'SEMI-TOK rest3)])
          (values (list 'assign (token-val id) expr) rest4))))))



; parse-while-stmt : (Listof Token) -> (values While (Listof Token)
(define (parse-while-stmt tokens)
  (let-values ([(_ rest1) (expect 'WHILE-TOK tokens)])
    (let-values ([(cond rest2) (parse-comparison rest1)])
      (let-values ([(_ rest3) (expect 'DO-TOK rest2)])
        (let-values ([(body rest4) (parse-stmt-list rest3)])
          (let-values ([(_ rest5) (expect 'END-TOK rest4)])
            (let-values ([(_ rest6)
                          (if (and (not (null? rest5))
                                   (eq? (current-type rest5) 'SEMI-TOK))
                              (expect 'SEMI-TOK rest5)
                              (values #f rest5))])
              (values (list 'while cond body) rest6))))))))



; parse-if-stmt : (Listof Token) -> (values If (Listof Token)
(define (parse-if-stmt tokens)
  (let-values ([(_ rest1) (expect 'IF-TOK tokens)])
    (let-values ([(cond rest2) (parse-comparison rest1)])
      (let-values ([(_ rest3) (expect 'THEN-TOK rest2)])
        (let-values ([(then-body rest4) (parse-stmt-list rest3)])
          (let-values ([(_ rest5) (expect 'ELSE-TOK rest4)])
            (let-values ([(else-body rest6) (parse-stmt-list rest5)])
              (let-values ([(_ rest7) (expect 'END-TOK rest6)])
                (let-values ([(_ rest8)
                              (if (and (not (null? rest7))
                                       (eq? (current-type rest7) 'SEMI-TOK))
                                  (expect 'SEMI-TOK rest7)
                                  (values #f rest7))])
                  (values (list 'if cond then-body else-body) rest8))))))))))



; parse-statement : (Listof Token) -> (values Stmt (Listof Token)
(define (parse-statement tokens)
  (case (current-type tokens)
    [(ID-TOK)  (parse-assign-stmt tokens)]
    [(IF-TOK)  (parse-if-stmt tokens)]
    [(WHILE-TOK)  (parse-while-stmt tokens)]
    [(PRINT-TOK)  (parse-print-stmt tokens)]
    [else (error "Parse error: unexpected token")]))



; parse-stmt-list : (Listof Token) -> (values Stmts (Listof Token)
(define (parse-stmt-list tokens)
  (let-values ([(stmt rest1) (parse-statement tokens)])
    (let loop ([stmts (list stmt)] [rest rest1])
      (if (or (null? rest)
              (eq? (current-type rest) 'ELSE-TOK)
              (eq? (current-type rest) 'END-TOK))
          (values stmts rest)
          (let-values ([(stmt rest2) (parse-statement rest)])
            (loop (append stmts (list stmt)) rest2))))))



; parse-program : (Listof Token) -> (Program)
(define (parse-program tokens)
  (let-values ([(program rest) (parse-stmt-list tokens)])
    (if (null? rest)
        (values (list 'program program))
        (error (string-append "Parse error: unexpected token " 
                      (symbol->string (current-type rest)))))))


; env-lookup : String Env -> Number
; Search the association list for a variable name.
; Raises an error if the variable hasn't been assigned yet.
(define (env-lookup name env)
  (cond
    [(null? env) (error (string-append "Unbound variable: " name))]
    [(string=? (caar env) name) (cdar env)]
    [else (env-lookup name (cdr env))]))


; eval-expr : Expr Env -> Number
; Recursively evaluates an expression node to a number.
(define (eval-expr expr env)
  (cond
    ; Raw number — return it directly
    [(number? expr) expr]

    ; String — it's a variable name, look it up
    [(string? expr) (env-lookup expr env)]

    ; List — operator node, recurse on both children then apply
    [(list? expr)
     (let ([op    (car expr)]
           [left  (eval-expr (cadr expr) env)]
           [right (eval-expr (caddr expr) env)])
       (cond
         [(eq? op '+) (+ left right)]
         [(eq? op '-) (- left right)]
         [(eq? op '*) (* left right)]
         [(eq? op '/)
          (if (= right 0)
              (error "Division by zero")
              (/ left right))]
         [else (error (string-append "Unknown operator: " (symbol->string op)))]))]

    [else (error "eval-expr: unrecognized expression")]))



; eval-comp : Expr Env -> Boolean
(define (eval-comp expr env)
  (cond
    [(list? expr)
     (let ([op    (car expr)]
           [left  (eval-expr (cadr expr) env)]
           [right (eval-expr (caddr expr) env)])
       (unless (and (number? left) (number? right))
         (error "Comparison requires numeric operands"))
       (cond
         [(eq? op '<)  (< left right)]
         [(eq? op '>)  (> left right)]
         [(eq? op '=)  (= left right)]
         [(eq? op '!=) (not (= left right))]
         [(eq? op '<=) (<= left right)]
         [(eq? op '>=) (>= left right)]
         [else (error (string-append "Unknown comparator: " (symbol->string op)))]))]

    [else (error "eval-comp: unrecognized expression")]))


; exec-stmt-list : (Listof Stmt) Env -> Env
(define (exec-stmt-list stmts env)
  (if (null? stmts)
      env
      (let ([new-env (exec-stmt (car stmts) env)])
        (exec-stmt-list (cdr stmts) new-env))))


; exec-stmt : Stmt Env -> Env
(define (exec-stmt stmt env)
  (let ([cmd (car stmt)])
    (cond
      [(eq? cmd 'assign)
       (let ([val (eval-expr (caddr stmt) env)])
         (env-update (cadr stmt) val env))]

      [(eq? cmd 'print)
       (displayln (eval-expr (cadr stmt) env))
       env]

      [(eq? cmd 'if)
       (if (eval-comp (cadr stmt) env)
           (exec-stmt-list (caddr stmt) env)
           (exec-stmt-list (cadddr stmt) env))]

      [(eq? cmd 'while)
       (if (eval-comp (cadr stmt) env)
           (let ([new-env (exec-stmt-list (caddr stmt) env)])
             (exec-stmt stmt new-env))
           env)]

      [else (error (string-append "Unknown command: " (symbol->string cmd)))])))


; env-update : Name Value Env -> Env
(define (env-update name value env)
  (cond
    [(null? env) (cons (cons name value) '())]
    [(string=? (caar env) name) (cons (cons name value) (cdr env))]
    [else (cons (car env) (env-update name value (cdr env)))]))


(define (interpret source)
  (let-values ([(ast) (parse-program (tokenize source))])
    (let ([final-env (exec-stmt-list (cadr ast) '())])
      (displayln (string-append "Final Environment: " (~a final-env))))))

(define source (file->string "ExecutionTest.txt"))
(interpret source)