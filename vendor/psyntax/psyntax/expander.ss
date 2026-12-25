;;; Copyright (c) 2006, 2007 Abdulaziz Ghuloum and Kent Dybvig
;;; 
;;; Permission is hereby granted, free of charge, to any person obtaining a
;;; copy of this software and associated documentation files (the "Software"),
;;; to deal in the Software without restriction, including without limitation
;;; the rights to use, copy, modify, merge, publish, distribute, sublicense,
;;; and/or sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following conditions:
;;; 
;;; The above copyright notice and this permission notice shall be included in
;;; all copies or substantial portions of the Software.
;;; 
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL
;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE. 

(library (psyntax expander)
  (export identifier? syntax-dispatch environment environment?
          eval expand generate-temporaries free-identifier=?
          bound-identifier=? datum->syntax syntax-error
          syntax->datum make-variable-transformer
          eval-r6rs-top-level boot-library-expand eval-top-level
          null-environment
          ;; QUASISCHEME
          scheme-report-environment
          interaction-library-name interaction-source-name
          identifier-binding environment-symbols environment-lookup eval-hook
          interaction-symbols top-level-binding expand-top-level
          expansion-lock-hook expand-r6rs-top-level mixed-bodies syntax->annotation
          properties-of-library install-properties!)
  (import
    ;; QUASISCHEME: only names (rnrs) exports (environment, eval
    ;; and null-environment are (rnrs eval)'s and (rnrs r5rs)'s), as
    ;; R6RS requires and Chez enforces (boot/: building from source).
    (except (rnrs) 
      identifier? generate-temporaries free-identifier=?
      bound-identifier=? datum->syntax
      syntax->datum make-variable-transformer)
    (rnrs base)
    (rnrs lists)
    (rnrs control)
    (rnrs io simple)
    (psyntax library-manager)
    (psyntax builders)
    (psyntax compat)
    (psyntax config)
    (psyntax internal)
    (only (rnrs syntax-case) syntax-case syntax with-syntax)
    (prefix (rnrs syntax-case) sys.))
  
  (define (set-cons x ls)
    (cond
      ((memq x ls) ls)
      (else (cons x ls))))
 
  (define (set-union ls1 ls2)
    (cond
      ((null? ls1) ls2)
      ((memq (car ls1) ls2) (set-union (cdr ls1) ls2))
      (else (cons (car ls1) (set-union (cdr ls1) ls2)))))
  
  (define-syntax no-source
    (lambda (x) #f))

  ;;; the body of a library, when it's first processed, gets this
  ;;; set of marks. 
  (define top-mark* '(top))

  ;;; consequently, every syntax object that has a top in its marks 
  ;;; set was present in the program source.
  (define top-marked?
    (lambda (m*) (memq 'top m*)))
  
  ;;; This procedure generates a fresh lexical name for renaming.
  ;;; It's also use it to generate temporaries.
  (define gen-lexical
    (lambda (sym)
      (cond
        ((symbol? sym) (gensym sym))
        ((stx? sym) (gen-lexical (id->sym sym)))
        (else (error 'gen-lexical "BUG: invalid arg" sym)))))
  
  ;;; gen-global is used to generate global names (e.g. locations
  ;;; for library exports).  We use gen-lexical since it works just 
  ;;; fine.
  (define (gen-global x) (gen-lexical x))

  ;;; QUASISCHEME: the location of SYM, defined at LIB's top level: named
  ;;; for LIB, SYM and how many times it was bound anew there, so that a
  ;;; file loaded again, in another process, refers to the same names,
  ;;; and its compiled code can be kept (src/code-cache.lisp).
  (define (gen-top-global sym lib)
    (gensym sym (library-name lib)))

  ;;; every identifier in the program would have a label associated
  ;;; with it in its substitution.  gen-label generates such labels.
  ;;; the labels have to have read/write eq? invariance to support 
  ;;; separate compilation.
  ;;; QUASISCHEME: the identifier's name is kept with the gensym, for
  ;;; messages about an unbound variable.
  (define gen-label
    (lambda (x)
      (cond
        ((symbol? x) (gensym x))
        ((stx? x) (gensym (id->sym x)))
        (else (gensym)))))

  ;;; A rib is a record constructed at every lexical contour in the
  ;;; program to hold information about the variables introduced in that
  ;;; contour.  Adding an identifier->label mapping to an extensible rib
  ;;; is achieved by consing the identifier's name to the list of
  ;;; symbols, consing the identifier's list of marks to the rib's
  ;;; mark**, and consing the label to the rib's labels.

  (define-record rib (sym* mark** label* sealed/freq))
 
  (define make-empty-rib
    (lambda ()
      (make-rib '() '() '() #f)))
  
  ;;; For example, when processing a lambda's internal define, a new rib
  ;;; is created and is added to the body of the lambda expression.
  ;;; When an internal definition is encountered, a new entry for the
  ;;; identifier is added (via side effect) to the rib.  A rib may be
  ;;; extensible, or sealed.  An extensible rib looks like:
  ;;;  #<rib list-of-symbols list-of-list-of-marks list-of-labels #f>
  
  (define (extend-rib! rib id label)
    ;;; QUASISCHEME: FIND returns the label of the existing entry.
    (define (find sym mark* sym* mark** label*)
      (and (pair? sym*)
           (if (and (eq? sym (car sym*))
                    (same-marks? mark* (car mark**)))
               (car label*)
               (find sym mark* (cdr sym*) (cdr mark**) (cdr label*)))))
    (when (rib-sealed/freq rib)
      (error 'extend-rib! "rib is sealed" rib))
    (let ((sym (id->sym id)) (mark* (stx-mark* id)))
      (let ((sym* (rib-sym* rib)))
        (let ((old (and (memq sym (rib-sym* rib))
                        (find sym mark* sym* (rib-mark** rib) (rib-label* rib)))))
          ;;; signal an error if the identifier was already
          ;;; in the rib -- QUASISCHEME: unless it was imported.  A
          ;;; definition then shadows the import, as R7RS systems
          ;;; (chibi, Gauche, ...) allow and libraries rely on.
          (when (and old (not (imported-label->binding old)))
            (stx-error id "cannot redefine"))
          ;;; QUASISCHEME: the definition replaces the import's entry.
          ;;; (A second entry could be found first once the rib is
          ;;; sealed, which orders entries by how often they're used.)
          (if old
              (rib-replace-label! rib sym mark* label)
              (begin
                (set-rib-sym*! rib (cons sym sym*))
                (set-rib-mark**! rib (cons mark* (rib-mark** rib)))
                (set-rib-label*! rib (cons label (rib-label* rib)))))))))

  ;;; QUASISCHEME: give the entry for SYM and MARK* in the (unsealed)
  ;;; RIB the label LABEL instead.
  (define (rib-replace-label! rib sym mark* label)
    (set-rib-label*! rib
      (let f ((sym* (rib-sym* rib)) (mark** (rib-mark** rib)) (label* (rib-label* rib)))
        (cond
          ((null? sym*) '())
          ((and (eq? (car sym*) sym) (same-marks? (car mark**) mark*))
           (cons label (cdr label*)))
          (else (cons (car label*) (f (cdr sym*) (cdr mark**) (cdr label*))))))))

  ;;; QUASISCHEME: bind ID to LABEL in RIB, replacing any entry for it
  ;;; there (define-property, SRFI 213).
  (define (rib-rebind! rib id label)
    (let ((sym (id->sym id)) (mark* (stx-mark* id)))
      (if (let f ((sym* (rib-sym* rib)) (mark** (rib-mark** rib)))
            (and (pair? sym*)
                 (or (and (eq? (car sym*) sym) (same-marks? (car mark**) mark*))
                     (f (cdr sym*) (cdr mark**)))))
          (rib-replace-label! rib sym mark* label)
          (extend-rib! rib id label))))

  ;;; A rib can be sealed once all bindings are inserted.  To seal
  ;;; a rib, we convert the lists sym*, mark**, and label* to vectors 
  ;;; and insert a frequency vector in the sealed/freq field.
  ;;; The frequency vector is an optimization that allows the rib to
  ;;; reorganize itself by bubbling frequently used mappings to the 
  ;;; top of the rib.  The vector is maintained in non-descending
  ;;; order and an identifier's entry in the rib is incremented at
  ;;; every access.  If an identifier's frequency exceeds the
  ;;; preceeding one, the identifier's position is promoted to the
  ;;; top of its class (or the bottom of the previous class).

  (define (seal-rib! rib)
    (let ((sym* (rib-sym* rib)))
      (unless (null? sym*)
        ;;; only seal if rib is not empty.
        (let ((sym* (list->vector sym*)))
          (set-rib-sym*! rib sym*)
          (set-rib-mark**! rib
            (list->vector (rib-mark** rib)))
          (set-rib-label*! rib
            (list->vector (rib-label* rib)))
          (set-rib-sealed/freq! rib
            (make-vector (vector-length sym*) 0))))))

  (define (unseal-rib! rib)
    (when (rib-sealed/freq rib)
      (set-rib-sealed/freq! rib #f)
      (set-rib-sym*! rib (vector->list (rib-sym* rib)))
      (set-rib-mark**! rib (vector->list (rib-mark** rib)))
      (set-rib-label*! rib (vector->list (rib-label* rib)))))

  (define (increment-rib-frequency! rib idx)
    (let ((freq* (rib-sealed/freq rib)))
      (let ((freq (vector-ref freq* idx)))
        (let ((i
               (let f ((i idx))
                 (cond
                   ((zero? i) 0)
                   (else
                    (let ((j (- i 1)))
                      (cond
                        ((= freq (vector-ref freq* j)) (f j))
                        (else i))))))))
          (vector-set! freq* i (+ freq 1))
          (unless (= i idx)
            (let ((sym* (rib-sym* rib))
                  (mark** (rib-mark** rib))
                  (label* (rib-label* rib)))
              (let ((sym (vector-ref sym* idx)))
                (vector-set! sym* idx (vector-ref sym* i))
                (vector-set! sym* i sym))
              (let ((mark* (vector-ref mark** idx)))
                (vector-set! mark** idx (vector-ref mark** i))
                (vector-set! mark** i mark*))
              (let ((label (vector-ref label* idx)))
                (vector-set! label* idx (vector-ref label* i))
                (vector-set! label* i label))))))))

  (define make-full-rib ;;; it may be a good idea to seal this rib
    (lambda (id* label*)
      (make-rib (map id->sym id*) (map stx-mark* id*) label* #f)))

  ;;; Now to syntax objects which are records defined like:
  (define-record stx (expr mark* subst*)
    (lambda (x p)
      (display "#<syntax " p)
      (write (stx->datum x) p)
      (display ">" p)))

  ;;; First, let's look at identifiers, since they're the real 
  ;;; reason why syntax objects are here to begin with.
  ;;; An identifier is an stx whose expr is a symbol.
  ;;; In addition to the symbol naming the identifier, the identifer
  ;;; has a list of marks and a list of substitutions.
  ;;; The idea is that to get the label of an identifier, we look up
  ;;; the identifier's substitutions for a mapping with the same
  ;;; name and same marks (see same-marks? below).

  ;;; Since all the identifier->label bindings are encapsulated
  ;;; within the identifier, converting a datum to a syntax object
  ;;; (non-hygienically) is done simply by creating an stx that has
  ;;; the same marks and substitutions as the identifier.
  (define datum->stx
    (lambda (id datum)
      (make-stx datum (stx-mark* id) (stx-subst* id))))

  ;;; A syntax object may be wrapped or unwrapped, so what does that
  ;;; mean exactly?  
  ;;;
  ;;; A wrapped syntax object is just a way of saying it's an stx 
  ;;; record.  All identifiers are stx records (with a symbol in
  ;;; their expr field).  Other objects such as pairs and vectors 
  ;;; may be wrapped or unwrapped.  A wrapped pair is an stx whos
  ;;; expr is a pair.  An unwrapped pair is a pair whos car and cdr
  ;;; fields are themselves syntax objects (wrapped or unwrapped).
  ;;;
  ;;; We always maintain the invariant that we don't double wrap 
  ;;; syntax objects.  The only way to get a doubly-wrapped syntax
  ;;; object is by doing datum->stx (above) where the datum is
  ;;; itself a wrapped syntax object (r6rs may not even consider 
  ;;; wrapped syntax objects as datum, but let's not worry now).

  ;;; Syntax objects have, in addition to the expr, a 
  ;;; substitution field (stx-subst*).  The subst* is a list
  ;;; where each element is either a rib or the symbol "shift".
  ;;; Normally, a new rib is added to an stx at evert lexical
  ;;; contour of the program in order to capture the bindings
  ;;; inctroduced in that contour.  

  ;;; The mark* field of an stx is, well, a list of marks.
  ;;; Each of these marks can be either a generated mark 
  ;;; or an antimark.
  ;;; (two marks must be eq?-comparable, so we use a string
  ;;; of one char (this assumes that strings are mutable)).
  ;;; QUASISCHEME: a gensym instead, which, like a label, keeps its
  ;;; identity when it is written to a file and read back, so that
  ;;; syntax objects in compiled libraries still compare correctly.

  ;;; gen-mark generates a new unique mark
  (define (gen-mark)
    (gensym 'm))
  
  ;(define gen-mark ;;; useful for debugging
  ;  (let ((i 0))
  ;    (lambda () 
  ;      (set! i (+ i 1))
  ;      (string-append "m." (number->string i)))))
  
  ;;; We use #f as the anti-mark.
  (define anti-mark #f)
  (define anti-mark? not)
  
  ;;; So, what's an anti-mark and why is it there.
  ;;; The theory goes like this: when a macro call is encountered, 
  ;;; the input stx to the macro transformer gets an extra anti-mark,
  ;;; and the output of the transformer gets a fresh mark.
  ;;; When a mark collides with an anti-mark, they cancel one
  ;;; another.  Therefore, any part of the input transformer that
  ;;; gets copied to the output would have a mark followed
  ;;; immediately by an anti-mark, resulting in the same syntax
  ;;; object (no extra marks).  Parts of the output that were not
  ;;; present in the input (e.g. inserted by the macro transformer) 
  ;;; would have no anti-mark and, therefore, the mark would stick 
  ;;; to them.
  ;;; 
  ;;; Every time a mark is pushed to an stx-mark* list, a
  ;;; corresponding 'shift is pushed to the stx-subst* list.
  ;;; Every time a mark is cancelled by an anti-mark, the
  ;;; corresponding shifts are also cancelled.  

  ;;; The procedure join-wraps, here, is used to compute the new
  ;;; mark* and subst* that would result when the m1* and s1* are 
  ;;; added to an stx's mark* and subst*.
  ;;; The only tricky part here is that e may have an anti-mark 
  ;;; that should cancel with the last mark in m1*.
  ;;; So, if m1* is (mx* ... mx)
  ;;;    and m2* is (#f my* ...) 
  ;;; then the resulting marks should be (mx* ... my* ...)
  ;;; since mx would cancel with the anti-mark.
  ;;; The substs would have to also cancel since 
  ;;;     s1* is (sx* ... sx)
  ;;; and s2* is (sy sy* ...) 
  ;;; then the resulting substs should be (sx* ... sy* ...)
  ;;; Notice that both sx and sy would be shift marks.
  (define join-wraps
    (lambda (m1* s1* e)
      (define cancel
        (lambda (ls1 ls2)
          (let f ((x (car ls1)) (ls1 (cdr ls1)))
            (if (null? ls1)
                (cdr ls2)
                (cons x (f (car ls1) (cdr ls1)))))))
      (let ((m2* (stx-mark* e)) (s2* (stx-subst* e)))
        (if (and (not (null? m1*))
                 (not (null? m2*))
                 (anti-mark? (car m2*)))
            ; cancel mark, anti-mark, and corresponding shifts
            (values (cancel m1* m2*) (cancel s1* s2*))
            (values (append m1* m2*) (append s1* s2*))))))

  ;;; The procedure mkstx is then the proper constructor for
  ;;; wrapped syntax objects.  It takes a syntax object, a list
  ;;; of marks, and a list of substs.  It joins the two wraps 
  ;;; making sure that marks and anti-marks and corresponding 
  ;;; shifts cancel properly.
  (define mkstx
    (lambda (e m* s*)
      (if (stx? e)
          (let-values (((m* s*) (join-wraps m* s* e)))
            (make-stx (stx-expr e) m* s*))
          (make-stx e m* s*))))
  
  ;;; to add a mark, we always add a corresponding shift.
  (define add-mark
    (lambda (m e)
      (mkstx e (list m) '(shift))))

  (define add-subst
    (lambda (subst e)
      (mkstx e '() (list subst))))

  ;;; now are some deconstructors and predicates for syntax objects.
  ;;; QUASISCHEME: Chez's source annotations: an annotation in a datum
  ;;; stands for its expression (and syntax->datum gives its stripped
  ;;; form); syntax->annotation gives it back.
  (define syntax-kind?
    (lambda (x p?)
      (cond
        ((stx? x) (syntax-kind? (stx-expr x) p?))
        ((annotation? x) (syntax-kind? (annotation-expression x) p?))
        (else (p? x)))))
  (define syntax->annotation
    (lambda (x)
      (cond
        ((stx? x) (syntax->annotation (stx-expr x)))
        ((annotation? x) x)
        (else #f))))
  (define syntax-vector->list
    (lambda (x)
      (cond
        ((stx? x)
         (let ((ls (syntax-vector->list (stx-expr x)))
               (m* (stx-mark* x)) (s* (stx-subst* x)))
           (map (lambda (x) (mkstx x m* s*)) ls)))
        ((vector? x) (vector->list x))
        ((annotation? x) (syntax-vector->list (annotation-expression x)))
        (else (error 'syntax-vector->list "not a syntax vector" x)))))
  (define syntax-pair?
    (lambda (x) (syntax-kind? x pair?)))
  (define syntax-vector?
    (lambda (x) (syntax-kind? x vector?)))
  (define syntax-null?
    (lambda (x) (syntax-kind? x null?)))
  (define syntax-list? ;;; FIXME: should terminate on cyclic input.
    (lambda (x)
      (or (syntax-null? x)
          (and (syntax-pair? x) (syntax-list? (syntax-cdr x))))))
  (define syntax-car
    (lambda (x)
      (if (stx? x)
          (mkstx (syntax-car (stx-expr x)) (stx-mark* x) (stx-subst* x))
          (cond
            ((pair? x) (car x))
            ((annotation? x) (syntax-car (annotation-expression x)))
            (else (error 'syntax-car "not a pair" x))))))
  (define syntax->list
    (lambda (x)
      (if (syntax-pair? x)
          (cons (syntax-car x) (syntax->list (syntax-cdr x)))
          (if (syntax-null? x)
              '()
              (error 'syntax->list "invalid argument" x)))))
  (define syntax-cdr
    (lambda (x)
      (if (stx? x)
          (mkstx (syntax-cdr (stx-expr x)) (stx-mark* x) (stx-subst* x))
          (cond
            ((pair? x) (cdr x))
            ((annotation? x) (syntax-cdr (annotation-expression x)))
            (else (error 'syntax-cdr "not a pair" x))))))
  (define id?
    ;;; QUASISCHEME: a Lisp keyword is a constant, not an identifier.
    (lambda (x) (syntax-kind? x (lambda (s) (and (symbol? s) (not (lisp-keyword? s)))))))
  
  (define id->sym
    (lambda (x)
      (cond
        ((stx? x) (id->sym (stx-expr x)))
        ((symbol? x) x)
        ((annotation? x) (id->sym (annotation-expression x)))
        (else (error 'id->sym "not an id" x)))))

  ;;; Two lists of marks are considered the same if they have the 
  ;;; same length and the corresponding marks on each are eq?.
  (define same-marks?
    (lambda (x y)
      (or (and (null? x) (null? y)) ;(eq? x y)
          (and (pair? x) (pair? y)
               (eq? (car x) (car y))
               (same-marks? (cdr x) (cdr y))))))
  
  ;;; Two identifiers are bound-id=? if they have the same name and
  ;;; the same set of marks.
  (define bound-id=?
    (lambda (x y)
      (and (eq? (id->sym x) (id->sym y))
           (same-marks? (stx-mark* x) (stx-mark* y)))))

  ;;; Two identifiers are free-id=? if either both are bound to the
  ;;; same label or if both are unbound and they have the same name.
  (define free-id=?
    (lambda (i j)
      ;; QUASISCHEME: the labels of bindings, not of identifier
      ;; properties (SRFI 213), which name the same bindings
      (let ((t0 (base-label (id->label i))) (t1 (base-label (id->label j))))
        (if (or t0 t1)
            (eq? t0 t1)
            (eq? (id->sym i) (id->sym j))))))

  ;;; QUASISCHEME: identifier properties (SRFI 213).  define-property
  ;;; gives the identifier a new label, bound as its old one is, whose
  ;;; entry here is (old-label . ((key-label . value) ...)): its
  ;;; properties, keyed by the key's base label, and its old label's.
  (define property-table (make-eq-hashtable))
  ;; QUASISCHEME: a property's key: its identifier's label, or, unbound,
  ;; its name (free-identifier=? compares unbound identifiers by name)
  (define (property-key id) (or (base-label (id->label id)) (id->sym id)))

  ;; QUASISCHEME: the properties the library being expanded defines, as
  ;; (new-label old-label key-label loc), latest first; LOC is a global
  ;; its visit code gives the value.  A library from the compiled-library
  ;; cache is installed with them (install-properties!), its visit code
  ;; not run yet: a value is then (property-tag lib . loc), and looking it
  ;; up visits LIB.
  (define library-properties (make-parameter #f))
  (define properties-by-library (make-eq-hashtable))	; id -> its properties
  (define property-tag (list 'property))
  (define (property-value x)
    (if (and (pair? x) (eq? (car x) property-tag))
        (begin (visit-library (cadr x)) (symbol-value (cddr x)))
        x))
  (define (install-properties! lib property*)
    (for-each
      (lambda (p)
        (hashtable-set! property-table (car p)
          (list (cadr p) (cons (caddr p) (cons* property-tag lib (cadddr p))))))
      property*))
  (define (properties-of-library id) (hashtable-ref properties-by-library id '()))

  (define (base-label label)
    (let ((entry (and label (hashtable-ref property-table label #f))))
      (if entry (base-label (car entry)) label)))

  (define property-lookup
    (case-lambda
      ;; QUASISCHEME: (r id), as in Chez: ID's compile-time value, or #f
      ((id r)
       (unless (id? id) (assertion-violation 'lookup "not an identifier" id))
       (let ((label (id->label id)))
         (let ((b (and label (label->binding (base-label label) r))))
           (cond
             ((and (pair? b) (eq? (car b) '$ctv)) (cadr b))
             ;; a library's: its value is the ($ctv . value) pair
             ((and (pair? b) (eq? (car b) 'global-macro))
              (let ((lib (cadr b)) (loc (cddr b)))
                (visit-library lib)
                (let ((v (symbol-value loc)))
                  (and (pair? v) (eq? (car v) '$ctv) (cdr v)))))
             (else #f)))))
      ((id key r)
       (unless (and (id? id) (id? key))
         (assertion-violation 'lookup "not an identifier" (if (id? id) key id)))
       (let ((label (id->label id)) (key-label (property-key key)))
         (unless label (syntax-violation 'lookup "unbound identifier" id))
         (let loop ((label label))
           (let ((entry (hashtable-ref property-table label #f)))
             (cond
               ((not entry) #f)
               ((assq key-label (cdr entry)) => (lambda (p) (property-value (cdr p))))
               (else (loop (car entry))))))))))

  ;;; QUASISCHEME: syntax parameters (SRFI 139).  syntax-parameterize
  ;;; binds a keyword's label in the environment R, which label->binding
  ;;; then consults first for the labels in this table.
  (define parameterized-labels (make-eq-hashtable))

  ;;; valid-bound-ids? takes checks if a list is made of identifers
  ;;; none of which is bound-id=? to another.
  (define valid-bound-ids?
    (lambda (id*)
      (and (for-all id? id*)
           (distinct-bound-ids? id*))))

  (define distinct-bound-ids?
    (lambda (id*)
      (or (null? id*)
          (and (not (bound-id-member? (car id*) (cdr id*)))
               (distinct-bound-ids? (cdr id*))))))

  (define bound-id-member?
    (lambda (id id*)
      (and (pair? id*)
           (or (bound-id=? id (car id*))
               (bound-id-member? id (cdr id*))))))

  ;;; QUASISCHEME: bytevectors are literals in R6RS (11.4.1), and
  ;;; vectors are in R7RS (4.1.2) and accepted by most R6RS systems.
  (define self-evaluating?
    (lambda (x) ;;; am I missing something here?
      (or (number? x) (string? x) (char? x) (boolean? x)
          (bytevector? x) (vector? x)
          ;; QUASISCHEME: Lisp keywords (#:test), for Lisp keyword
          ;; arguments; see docs/interop.md.  And whatever else the
          ;; host's reader makes that evaluates to itself, such as
          ;; SRFI 4's #s16(1 2 3).
          (lisp-keyword? x) (host-literal? x))))

  ;;; strip is used to remove the wrap of a syntax object.
  ;;; It takes an stx's expr and marks.  If the marks contain
  ;;; a top-mark, then the expr is returned.  
  (define strip
    (lambda (x m*)
      (if (top-marked? m*)
          (strip-annotations x)
          (let f ((x x))
            (cond
              ((stx? x) (strip (stx-expr x) (stx-mark* x)))
              ((annotation? x) (annotation-stripped x))
              ((pair? x)
               (let ((a (f (car x))) (d (f (cdr x))))
                 (if (and (eq? a (car x)) (eq? d (cdr x)))
                     x
                     (cons a d))))
              ((vector? x)
               (let ((old (vector->list x)))
                 (let ((new (map f old)))
                   (if (for-all eq? old new)
                       x
                       (list->vector new)))))
              (else x))))))

  (define stx->datum
    (lambda (x)
      (strip x '())))

  ;;; id->label takes an id (that's a sym x marks x substs) and
  ;;; searches the substs for a label associated with the same sym
  ;;; and marks.
  ;;; QUASISCHEME: what identifier ID refers to, for the Lisp bridge
  ;;; (src/interop.lisp): unbound, variable (a lexical, or a library or
  ;;; REPL variable), or else the binding itself (a primitive, a macro,
  ;;; or core syntax).  Local macros (let-syntax) look like
  ;;; lexicals here, since their bindings live in the expansion-time
  ;;; environment, which isn't available.  A library macro's library is
  ;;; visited first, so that the bridge finds its transformer even when
  ;;; nothing has expanded a use of it yet.
  (define (identifier-binding id)
    (let ((label (id->label id)))
      (if (not label)
          'unbound
          (let ((b (imported-label->binding label)))
            (cond
              ((not b) 'variable)
              ((eq? (car b) 'global) 'variable)
              ((memq (car b) '(global-macro global-macro!))
               (visit-library (cadr b))
               b)
              (else b))))))

  (define id->label
    (lambda (id)
      (let ((sym (id->sym id)))
        (let search ((subst* (stx-subst* id)) (mark* (stx-mark* id)))
          (cond
            ((null? subst*)
             ;;; try to hook up the symbol from the interaction
             ;;; environment if there is one.
             (interaction-sym->label sym))
            ((eq? (car subst*) 'shift) 
             ;;; a shift is inserted when a mark is added.
             ;;; so, we search the rest of the substitution
             ;;; without the mark.
             (search (cdr subst*) (cdr mark*)))
            (else
             (let ((rib (car subst*)))
               (cond
                 ((rib-sealed/freq rib)
                  (let ((sym* (rib-sym* rib)))
                    (let f ((i 0) (j (vector-length sym*)))
                      (cond
                        ((= i j) (search (cdr subst*) mark*))
                        ((and (eq? (vector-ref sym* i) sym)
                              (same-marks? mark*
                                (vector-ref (rib-mark** rib) i)))
                          (let ((label (vector-ref (rib-label* rib) i)))
                            (increment-rib-frequency! rib i)
                            label))
                        (else (f (+ i 1) j))))))
                 (else
                  (let f ((sym* (rib-sym* rib))
                          (mark** (rib-mark** rib))
                          (label* (rib-label* rib)))
                    (cond
                      ((null? sym*) (search (cdr subst*) mark*))
                      ((and (eq? (car sym*) sym)
                            (same-marks? (car mark**) mark*))
                       (car label*))
                      (else (f (cdr sym*) (cdr mark**) (cdr label*))))))))))))))
  
  ;;; label->binding looks up the label in the environment r as 
  ;;; well as in the global environment.  Since all labels are
  ;;; unique, it doesn't matter which environment we consult first.
  ;;; we lookup the global environment first because it's faster
  ;;; (uses a hash table) while the lexical environment is an alist.
  ;;; If we don't find the binding of a label, we return the binding
  ;;; (displaced-lexical . #f) to indicate such.
  (define label->binding
    (lambda (x r)
      (cond
        ((and (hashtable-ref parameterized-labels x #f) (assq x r)) => cdr)
        ((imported-label->binding x) =>
         (lambda (b) 
           (if (and (pair? b) (eq? (car b) '$core-rtd)) 
               (cons '$rtd (map bless (cdr b)))
               b)))
        ((assq x r) => cdr)
        (else '(displaced-lexical . #f)))))

  (define make-binding cons)
  (define binding-type car)
  (define binding-value cdr)
  
  ;;; the type of an expression is determined by two things:
  ;;; - the shape of the expression (identifier, pair, or datum)
  ;;; - the binding of the identifier (for id-stx) or the type of
  ;;;   car of the pair.
  (define syntax-type
    (lambda (e r)
      (cond
        ((id? e)
         (let ((id e))
           (let* ((label (id->label id))
                  (b (label->binding label r))
                  (type (binding-type b)))
             (unless label ;;; fail early.
               (stx-error e "unbound identifier"))
             (case type
               ((lexical core-prim macro macro! global local-macro
                 local-macro! global-macro global-macro!
                 displaced-lexical syntax import $module $core-rtd)
                (values type (binding-value b) id))
               (else (values 'other #f #f))))))
        ((syntax-pair? e)
         (let ((id (syntax-car e)))
           (if (id? id)
               (let* ((label (id->label id))
                      (b (label->binding label r))
                      (type (binding-type b)))
                 (unless label ;;; fail early.
                   (stx-error e "unbound identifier"))
                 (case type
                   ((define define-syntax core-macro begin macro
                      macro! local-macro local-macro! global-macro
                      global-macro! module set! let-syntax 
                      letrec-syntax import $core-rtd
                      alias define-property           ; QUASISCHEME
                      library meta)                   ; QUASISCHEME: Chez's

                    (values type (binding-value b) id))
                   (else
                    (values 'call #f #f))))
               (values 'call #f #f))))
        (else (let ((d (stx->datum e)))
                (if (self-evaluating? d)
                    (values 'constant d #f)
                    (values 'other #f #f)))))))

  (define-syntax stx-error
    (lambda (x)
      (syntax-case x ()
        ;; QUASISCHEME: a syntax violation (R6RS 12.1), as in Chez
        ((_ stx)
         (syntax (syntax-violation 'expander "invalid syntax" stx)))
        ((_ stx msg) (syntax (syntax-violation 'expander msg stx))))))
  
  ;;; when the rhs of a syntax definition is evaluated, it should be
  ;;; either a procedure, an identifier-syntax transformer or an
  ;;; ($rtd . #<rtd>) form (ikarus/chez).  sanitize-binding converts
  ;;; the output to one of:
  ;;;   (lacal-macro . procedure)
  ;;;   (local-macro! . procedure)
  ;;;   ($rtd . $rtd)
  ;;; and signals an error otherwise.
  (define sanitize-binding
    (lambda (x src)
      (cond
        ((procedure? x)
         (cons* 'local-macro x src))
        ((and (pair? x) (eq? (car x) 'macro!) (procedure? (cdr x)))
         (cons* 'local-macro! (cdr x) src))
        ((and (pair? x) (eq? (car x) '$rtd)) x)
        ;; QUASISCHEME: Chez's compile-time value, ($ctv . value)
        ;; (make-compile-time-value), which (r id) gives a transformer:
        ;; bound as ($ctv value . expr), EXPR making it again (in a
        ;; library's visit code)
        ((and (pair? x) (eq? (car x) '$ctv)) (cons* '$ctv (cdr x) src))
        (else (error 'expand "invalid transformer" x)))))
  
  ;;; r6rs's make-variable-transformer:
  (define make-variable-transformer
    (lambda (x)
      (if (procedure? x)
          (cons 'macro! x)
          (error 'make-variable-transformer
                 "not a procedure" x))))

  ;;; make-eval-transformer takes an expanded expression, 
  ;;; evaluates it and returns a proper syntactic binding
  ;;; for the resulting object.
  (define make-eval-transformer
    (lambda (x)
      (sanitize-binding (eval-core (expanded->core x)) x)))

  ;;; The syntax-match macro is almost like syntax-case macro.
  ;;; Except that:
  ;;;   The syntax objects matched are OUR stx objects, not
  ;;;     the host systems syntax objects (whatever they may be
  ;;;     we don't care).
  ;;;   The literals are matched against those in the system 
  ;;;     library (psyntax system $all).   -- see scheme-stx
  ;;;   The variables in the patters are bound to ordinary variables
  ;;;     not to special pattern variables.
  (define-syntax syntax-match
    (lambda (ctx)
      (define dots?
        (lambda (x)
          (and (sys.identifier? x)
               (sys.free-identifier=? x (syntax (... ...))))))
      (define free-identifier-member?
        (lambda (x ls)
          (and (exists (lambda (y) (sys.free-identifier=? x y)) ls) #t)))
      (define (parse-clause lits cls)
        (define (parse-pat pat)
          (syntax-case pat ()
            (id (sys.identifier? (syntax id))
             (cond
               ((free-identifier-member? (syntax id) lits)
                (values '()
                  (syntax
                    (lambda (x)
                       (and (id? x)
                         (free-id=? x (scheme-stx 'id))
                         '())))))
               ((sys.free-identifier=? (syntax id) (syntax _))
                (values '() (syntax (lambda (x) '()))))
               (else
                (values (list (syntax id)) (syntax (lambda (x) (list x)))))))
            ((pat dots) (dots? (syntax dots))
             (let-values (((pvars decon) (parse-pat (syntax pat))))
               (with-syntax (((v* ...) pvars) (decon decon))
                 (values pvars
                   (syntax (letrec ((f (lambda (x)
                                   (cond
                                     ((syntax-pair? x)
                                      (let ((cars/f (decon (syntax-car x))))
                                        (and cars/f
                                          (let ((cdrs/f (f (syntax-cdr x))))
                                            (and cdrs/f
                                              (map cons cars/f cdrs/f))))))
                                     ((syntax-null? x)
                                      (list (begin 'v* '()) ...))
                                     (else #f)))))
                       f))))))
            ((pat dots . last) (dots? (syntax dots))
             (let-values (((p1 d1) (parse-pat (syntax pat)))
                          ((p2 d2) (parse-pat (syntax last))))
               (with-syntax (((v* ...) (append p1 p2))
                             ((v1* ...) p1)
                             ((v2* ...) p2)
                             (d1 d1) (d2 d2))
                 (values (append p1 p2)
                   (syntax (letrec ((f (lambda (x)
                                   (cond
                                     ((syntax-pair? x)
                                      (let ((cars/f (d1 (syntax-car x))))
                                        (and cars/f
                                          (let ((d/f (f (syntax-cdr x))))
                                            (and d/f
                                              (cons (map cons cars/f (car d/f))
                                                    (cdr d/f)))))))
                                     (else
                                      (let ((d (d2 x)))
                                        (and d
                                          (cons (list (begin 'v1* '()) ...)
                                                d))))))))
                       (lambda (x)
                         (let ((x (f x)))
                           (and x (append (car x) (cdr x)))))))))))
            ((pat1 . pat2)
             (let-values (((p1 d1) (parse-pat (syntax pat1)))
                          ((p2 d2) (parse-pat (syntax pat2))))
               (with-syntax ((d1 d1) (d2 d2))
                 (values (append p1 p2)
                    (syntax (lambda (x)
                        (and (syntax-pair? x)
                          (let ((q (d1 (syntax-car x))))
                            (and q
                              (let ((r (d2 (syntax-cdr x))))
                                (and r (append q r))))))))))))
            (#(pats ...) 
             (let-values (((pvars d) (parse-pat (syntax (pats ...)))))
                (with-syntax ((d d))
                  (values pvars
                    (syntax (lambda (x)
                        (and (syntax-vector? x)
                             (d (syntax-vector->list x)))))))))
            (datum
             (values '()
               (syntax (lambda (x)
                   (and (equal? (stx->datum x) 'datum) '())))))))
        (syntax-case cls ()
          ((pat body)
           (let-values (((pvars decon) (parse-pat (syntax pat))))
             (with-syntax (((v* ...) pvars))
               (values decon
                      (syntax (lambda (v* ...) #t)) 
                       (syntax (lambda (v* ...) body))))))
          ((pat guard body)
           (let-values (((pvars decon) (parse-pat (syntax pat))))
             (with-syntax (((v* ...) pvars))
               (values decon
                      (syntax (lambda (v* ...) guard)) 
                       (syntax (lambda (v* ...) body))))))))
      (syntax-case ctx ()
        ((_ expr (lits ...)) (for-all sys.identifier? (syntax (lits ...)))
         (syntax (stx-error expr "invalid syntax")))
        ((_ expr (lits ...) cls cls* ...) (for-all sys.identifier?
                                                   (syntax (lits ...)))
         (let-values (((decon guard body)
                       (parse-clause (syntax (lits ...)) (syntax cls))))
           (with-syntax ((decon decon) (guard guard) (body body))
             (syntax (let ((t expr))
                 (let ((ls/false (decon t)))
                   (if (and ls/false (apply guard ls/false))
                       (apply body ls/false)
                       (syntax-match t (lits ...) cls* ...)))))))))))

  (define parse-define
    (lambda (x)
      ;;; QUASISCHEME: (define id), which R6RS allows, gives id an
      ;;; unspecified value.
      (syntax-match x ()
        ((_ (id . fmls) b b* ...) (id? id)
         (values id (cons 'defun (cons fmls (cons b b*)))))
        ((_ id val) (id? id)
         (values id (cons 'expr val)))
        ((_ id) (id? id)
         (values id (cons 'expr (bless '(if #f #f))))))))

  (define parse-define-syntax
    (lambda (x)
      ;;; QUASISCHEME: (define-syntax (id x) b b* ...), as Chez Scheme
      ;;; allows, is (define-syntax id (lambda (x) b b* ...)).
      (syntax-match x ()
        ((_ (id v) b b* ...) (and (id? id) (id? v))
         (values id (cons* (bless 'lambda) (list v) b b*)))
        ((_ id val) (id? id) (values id val)))))

  ;;; scheme-stx takes a symbol and if it's in the 
  ;;; (psyntax system $all) library, it creates a fresh identifier
  ;;; that maps only the symbol to its label in that library.
  ;;; Symbols not in that library become fresh.
  (define scheme-stx
    (lambda (sym)
      (let ((subst
             (library-subst
               (find-library-by-name '(psyntax system $all)))))
        (cond
          ((assq sym subst) =>
           (lambda (x)
             (let ((name (car x)) (label (cdr x)))
               (add-subst
                 (make-rib (list name) (list top-mark*) (list label) #f)
                 (mkstx sym top-mark* '())))))
          (else (mkstx sym top-mark* '()))))))

  ;;; macros
  (define add-lexical
    (lambda (lab lex r)
      (cons (cons* lab 'lexical lex) r)))
  ;;;
  (define add-lexicals
    (lambda (lab* lex* r)
      (cond
        ((null? lab*) r)
        (else
         (add-lexicals (cdr lab*) (cdr lex*)
           (add-lexical (car lab*) (car lex*) r))))))
  ;;;
  ;;; QUASISCHEME: rewritten to accept any formals, as R6RS 11.4.6
  ;;; allows -- (let-values (((a b . c) e)) ...), ((a . b) e), (a e) --
  ;;; not just proper lists.  The lambda formals of each CALL-WITH-VALUES
  ;;; consumer have the same shape, built from the generated lexicals.
  (define let-values-transformer
    (lambda (e r mr)
      (define (formals-ids fml)
        (syntax-match fml ()
          ((x* ...) x*)
          ((x* ... . x) (append x* (list x)))))
      (define (shape fml lex*)
        (syntax-match fml ()
          ((x* ...) lex*)
          ((x* ... . x)
           (let f ((l lex*))
             (if (null? (cdr l)) (car l) (cons (car l) (f (cdr l))))))))
      (syntax-match e ()
        ((_ ((fml* rhs*) ...) b b* ...)
         (let* ((rhs* (chi-expr* rhs* r mr))
                (id** (map formals-ids fml*))
                (lex** (map (lambda (ls) (map gen-lexical ls)) id**))
                (lab** (map (lambda (ls) (map gen-label ls)) id**))
                (id* (apply append id**))
                (lab* (apply append lab**))
                (lex* (apply append lex**)))
           (unless (valid-bound-ids? id*)
             (stx-error e "invalid formals"))
           (let f ((fml* fml*) (lex** lex**) (rhs* rhs*))
             (cond
               ((null? lex**)
                (chi-internal
                  (add-subst (make-full-rib id* lab*) (cons b b*))
                  (add-lexicals lab* lex* r)
                  mr))
               (else
                (build-application no-source
                  (build-primref no-source 'call-with-values)
                  (list
                    (build-lambda no-source '() (car rhs*))
                    (build-lambda no-source (shape (car fml*) (car lex**))
                      (f (cdr fml*) (cdr lex**) (cdr rhs*)))))))))))))

  (define letrec-helper
    (lambda (e r mr build)
      (syntax-match e ()
        ((_ ((lhs* rhs*) ...) b b* ...)
         (if (not (valid-bound-ids? lhs*))
             (stx-error e "invalid identifiers")
             (let ((lex* (map gen-lexical lhs*))
                   (lab* (map gen-label lhs*)))
               (let ((rib (make-full-rib lhs* lab*))
                     (r (add-lexicals lab* lex* r)))
                 (let ((body (chi-internal (add-subst rib (cons b b*)) r mr))
                       (rhs* (chi-expr* (map (lambda (x) (add-subst rib x)) rhs*) r mr)))
                   (build no-source lex* rhs* body)))))))))

  (define letrec-transformer
    (lambda (e r mr) (letrec-helper e r mr build-letrec)))
  
  (define letrec*-transformer
    (lambda (e r mr) (letrec-helper e r mr build-letrec*)))

  ;;; QUASISCHEME: as Chez's type-descriptor too: of a
  ;;; define-record-type name, its record type descriptor; of anything
  ;;; else (a Chez define-record type's name is a variable), its value.
  (define type-descriptor-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ id) (id? id)
         (let* ((lab (id->label id))
                (b (and lab (label->binding lab r)))
                (type (and b (binding-type b))))
           (cond
             ((and (eq? type '$rtd) (not (list? (binding-value b))))
              (build-data no-source (binding-value b)))
             ((and (eq? type '$rtd) (list? (binding-value b)))
              (chi-expr (car (binding-value b)) r mr))
             (else (chi-expr id r mr))))))))


  (define record-type-descriptor-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ id) (id? id)
         (let* ((lab (id->label id))
                (b (label->binding lab r))
                (type (binding-type b)))
           (unless lab (stx-error e "unbound identifier"))
           (unless (and (eq? type '$rtd) (list? (binding-value b)))
             (stx-error e "invalid type"))
           (chi-expr (car (binding-value b)) r mr))))))

  (define record-constructor-descriptor-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ id) (id? id)
         (let* ((lab (id->label id))
                (b (label->binding lab r))
                (type (binding-type b)))
           (unless lab (stx-error e "unbound identifier"))
           (unless (and (eq? type '$rtd) (list? (binding-value b)))
             (stx-error e "invalid type"))
           (chi-expr (cadr (binding-value b)) r mr))))))

  (define when-transformer ;;; go away
    (lambda (e r mr)
      (syntax-match e ()
        ((_ test e e* ...)
         (build-conditional no-source
           (chi-expr test r mr)
           (build-sequence no-source
             (chi-expr* (cons e e*) r mr))
           (build-void))))))

  (define unless-transformer ;;; go away
    (lambda (e r mr)
      (syntax-match e ()
        ((_ test e e* ...)
         (build-conditional no-source
           (chi-expr test r mr)
           (build-void)
           (build-sequence no-source
             (chi-expr* (cons e e*) r mr)))))))
  
  (define if-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ e0 e1 e2)
         (build-conditional no-source
           (chi-expr e0 r mr)
           (chi-expr e1 r mr)
           (chi-expr e2 r mr)))
        ((_ e0 e1)
         (build-conditional no-source
           (chi-expr e0 r mr)
           (chi-expr e1 r mr)
           (build-void))))))
 
  (define case-transformer ;;; go away
    (lambda (e r mr)
      ;; QUASISCHEME: as in Chez, a clause's keys may be one datum
      ;; rather than a list of them, ([register ...])
      (define else-id?
        (lambda (x) (and (id? x) (free-id=? x (scheme-stx 'else)))))
      (define build-one
        (lambda (t cls rest)
          (syntax-match cls ()
            ((k e e* ...)
             (let ((keys (stx->datum k)))
               (when (or (else-id? k) (not (or (list? keys) (symbol? keys) (number? keys)
                                               (char? keys) (boolean? keys) (string? keys))))
                 (stx-error e))
               (build-conditional no-source
                 (build-application no-source
                   (build-primref no-source 'memv)
                   (list t (build-data no-source (if (list? keys) keys (list keys)))))
                 (build-sequence no-source
                   (chi-expr* (cons e e*) r mr))
                 rest)))
            (else (stx-error e)))))
      (define build-last
        (lambda (t cls)
          (syntax-match cls ()
            ((else-kwd x x* ...)
             (else-id? else-kwd)
             (build-sequence no-source
               (chi-expr* (cons x x*) r mr)))
            ((k e e* ...)
             (build-one t cls (build-void)))
            (else (stx-error e)))))
      (syntax-match e ()
        ((_ expr)
         (build-sequence no-source
           (list (chi-expr expr r mr) (build-void))))
        ((_ expr cls cls* ...)
         (let ((t (gen-lexical 't)))
           (build-let no-source
              (list t) (list (chi-expr expr r mr))
              (let f ((cls cls) (cls* cls*))
                (cond
                  ((null? cls*) (build-last t cls))
                  (else
                   (build-one t cls
                     (f (car cls*) (cdr cls*))))))))))))
  
  (define quote-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ datum) (build-data no-source (stx->datum datum))))))
  
  (define case-lambda-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ (fmls* b* b** ...) ...)
         (let-values (((fmls* body*)
                       (chi-lambda-clause* fmls*
                         (map cons b* b**) r mr)))
           (build-case-lambda no-source fmls* body*))))))
  
  (define lambda-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ fmls b b* ...)
         (let-values (((fmls body)
                       (chi-lambda-clause fmls
                          (cons b b*) r mr)))
           (build-lambda no-source fmls body))))))
  
  (define bless
    (lambda (x)
      (mkstx
        (let f ((x x))
          (cond
            ((stx? x) x)
            ((pair? x) (cons (f (car x)) (f (cdr x))))
            ((symbol? x) (scheme-stx x))
            ((vector? x)
             (list->vector (map f (vector->list x))))
            (else x)))
        '() '())))
  
  ;;; QUASISCHEME: the body is a body, (let () b b* ...), as R6RS
  ;;; specifies (11.19), so it may begin with definitions.
  (define with-syntax-macro
    (lambda (e)
      (syntax-match e ()
        ((_ ((fml* expr*) ...) b b* ...)
         (bless
           `(syntax-case (list . ,expr*) ()
              (,fml* (let () ,b . ,b*))))))))
  
  (define let-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ ((lhs* rhs*) ...) b b* ...)
         (if (valid-bound-ids? lhs*)
             (bless `((lambda ,lhs* ,b . ,b*) . ,rhs*))
             (stx-error stx "invalid bindings")))
        ((_ f ((lhs* rhs*) ...) b b* ...) (id? f)
         (if (valid-bound-ids? lhs*)
             (bless `(letrec ((,f (lambda ,lhs* ,b . ,b*)))
                        (,f . ,rhs*)))
             (stx-error stx "invalid syntax"))))))
  
  (define trace-lambda-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ who (fmls ...) b b* ...)
         (if (valid-bound-ids? fmls)
             (bless `(make-traced-procedure ',who
                       (lambda ,fmls ,b . ,b*)))
             (stx-error stx "invalid formals")))
        ((_  who (fmls ... . last) b b* ...)
         (if (valid-bound-ids? (cons last fmls))
             (bless `(make-traced-procedure ',who
                       (lambda (,@fmls . ,last) ,b . ,b*)))
             (stx-error stx "invalid formals"))))))
  
  (define trace-define-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ (who fmls ...) b b* ...)
         (if (valid-bound-ids? fmls)
             (bless `(define ,who
                       (make-traced-procedure ',who
                         (lambda ,fmls ,b . ,b*))))
             (stx-error stx "invalid formals")))
        ((_ (who fmls ... . last) b b* ...)
         (if (valid-bound-ids? (cons last fmls))
             (bless `(define ,who
                       (make-traced-procedure ',who
                         (lambda (,@fmls . ,last) ,b . ,b*))))
             (stx-error stx "invalid formals")))
        ((_ who expr)
         (if (id? who)
             (bless `(define ,who
                       (let ((v ,expr))
                         (if (procedure? v)
                             (make-traced-procedure ',who v)
                             (error 'trace-define
                                "not a procedure" v)))))
             (stx-error stx "invalid formals"))))))
  
  ;;; QUASISCHEME: R6RS's expansion, whose handler, when no clause
  ;;; matches, re-enters its own continuation to re-raise in the dynamic
  ;;; environment of the RAISE -- through %guard-reraise, which falls
  ;;; back to re-raising from the guard's own context where that
  ;;; continuation can't be re-entered (escape-only continuations).  A
  ;;; normal return from the body returns its values' thunk directly.
  ;;; The outer continuation is only called by the handler, which runs
  ;;; only inside the body: %escape-call/cc's catch, which a continuation
  ;;; captured in the body re-establishes when it's re-entered, instead
  ;;; of a capture of the whole stack at every guard (src/continuations.lisp).
  (define guard-macro
    (lambda (x)
      (define (gen-clauses con outerk handlerk clause*) 
        (define (f x k) 
          (syntax-match x (=>) 
            ((e => p) 
             (let ((t (gensym)))
               `(let ((,t ,e)) 
                  (if ,t (,p ,t) ,k))))
            ((e) 
             (let ((t (gensym)))
               `(let ((,t ,e))
                  (if ,t ,t ,k))))
            ((e v v* ...) 
             `(if ,e (begin ,v ,@v*) ,k))
            (_ (stx-error x "invalid guard clause"))))
        (define (f* x*)
          (syntax-match x* (else)
            (() `(%guard-reraise ,handlerk (lambda () (raise-continuable ,con))))
            (((else e e* ...))
             `(begin ,e ,@e*))
            ((cls . cls*) 
             (f cls (f* cls*)))
            (others (stx-error others "invalid guard clause"))))
        `(,outerk (lambda () ,(f* clause*))))
      (syntax-match x ()
        ((_ (con clause* ...) b b* ...)
         (id? con)
         (let ((outerk (gensym)) (handlerk (gensym)))
           (bless
             `((%escape-call/cc
                 (lambda (,outerk)
                   (with-exception-handler
                     (lambda (,con)
                       ((call/cc
                          (lambda (,handlerk)
                            ,(gen-clauses con outerk handlerk clause*)))))
                     (lambda ()
                       (call-with-values
                         (lambda () #f ,b ,@b*)
                         (lambda args (lambda () (apply values args)))))))))))))))

  (define define-enumeration-macro
    (lambda (stx) 
      (define (set? x)
        (or (null? x) 
            (and (not (memq (car x) (cdr x)))
                 (set? (cdr x)))))
      (syntax-match stx ()
        ((_ name (id* ...) maker) 
         (and (id? name) (id? maker) (for-all id? id*))
         (let ((name* (syntax->datum id*)) (mk (gensym))) 
           (unless (set? name*) 
             (stx-error stx "duplicate names in enumeration set"))
           (bless 
             `(begin
                (define ,mk 
                  (enum-set-constructor 
                    (make-enumeration ',name*)))
                (define-syntax ,name 
                  (lambda (x) 
                    (syntax-case x () 
                      ((_ n)
                       (identifier? (syntax n))
                       (if (memq (syntax->datum (syntax n)) ',name*) 
                           (syntax 'n)
                           (syntax-error x
                              "not a member of set"
                              ',name*))))))
                (define-syntax ,maker
                  (lambda (x)
                    (syntax-case x ()
                      ((_ n* ...)
                       (begin
                         (for-each
                           (lambda (n) 
                              (unless (identifier? n) 
                                (syntax-error x "non-identifier argument"))
                              (unless (memq (syntax->datum n) ',name*)
                                (syntax-error n "not a member of set")))
                           (syntax (n* ...)))
                         (syntax (,mk '(n* ...)))))))))))))))

  (define time-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ expr)
         (bless `(time-it ',expr (lambda () ,expr)))))))
  
  (define delay-macro
    (lambda (stx)
      (syntax-match stx ()
        ;; QUASISCHEME: the host's promises are R7RS's (one type for
        ;; delay, delay-force, make-promise and force); $delay builds one
        ;; from a thunk.
        ((_ expr)
         (bless `($delay (lambda () ,expr)))))))
  
  (define assert-macro
    (lambda (stx)
      (syntax-match stx ()
        ;; QUASISCHEME: R6RS 11.14 -- the value of expr if true, else an
        ;; &assertion condition (this raised &error and returned void).
        ((_ expr)
         (let ((t (gensym)))
           (bless `(let ((,t ,expr))
                     (if ,t ,t
                         (assertion-violation 'assert "assertion failed" ',expr)))))))))
  
  (define endianness-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ e)
         (case (syntax->datum e)
           ((little) (bless `'little))
           ((big)    (bless `'big))
           (else (stx-error stx "endianness must be big or little")))))))
  
  (define identifier-syntax-macro
    (lambda (stx)
      (syntax-match stx (set!)
        ((_ expr)
         (bless `(lambda (x)
                   (syntax-case x ()
                     (id (identifier? (syntax id)) (syntax ,expr))
                     ((id e* ...) (identifier? (syntax id))
                      (cons (syntax ,expr) (syntax (e* ...))))))))
        ((_ (id1 expr1) ((set! id2 expr2) expr3))
         (and (id? id1) (id? id2) (id? expr2))
         (bless `(cons 'macro!
                   (lambda (x)
                     (syntax-case x (set!)
                       (id (identifier? (syntax id)) (syntax ,expr1))
                       ((set! id ,expr2) (syntax ,expr3))
                       ((id e* ...) (identifier? (syntax id)) (syntax (,expr1 e* ...)))))))))))
  
  (define do-macro
    (lambda (stx)
      (define bind
        (lambda (x)
          (syntax-match x ()
            ((x init)      `(,x ,init ,x))
            ((x init step) `(,x ,init ,step))
            (_  (stx-error stx "invalid binding")))))
      (syntax-match stx ()
        ((_ (binding* ...)
            (test expr* ...)
            command* ...)
         (syntax-match (map bind binding*) ()
           (((x* init* step*) ...)
            (if (valid-bound-ids? x*)
                (bless
                  `(letrec ((loop
                             (lambda ,x*
                               (if ,test
                                 (begin (if #f #f) ,@expr*)
                                 (begin
                                   ,@command*
                                   (loop ,@step*))))))
                     (loop ,@init*)))
                (stx-error stx "invalid bindings"))))))))
  
  ;;; QUASISCHEME: let*-values (R6RS 11.4.6) was missing; the table
  ;;; listed it as a procedure.
  (define let*-values-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ () b b* ...)
         (bless `(let () ,b ,@b*)))
        ((_ (binding binding* ...) b b* ...)
         (bless `(let-values (,binding) (let*-values ,binding* ,b ,@b*)))))))

  (define let*-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ ((lhs* rhs*) ...) b b* ...) (for-all id? lhs*)
         (bless
           (let f ((x* (map list lhs* rhs*)))
             (cond
               ((null? x*) `(let () ,b . ,b*))
               (else `(let (,(car x*)) ,(f (cdr x*)))))))))))
  
  (define or-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_) #f)
        ((_ e e* ...)
         (bless
           (let f ((e e) (e* e*))
             (cond
               ((null? e*) `(begin #f ,e))
               (else
                `(let ((t ,e))
                   (if t t ,(f (car e*) (cdr e*))))))))))))
  
  (define and-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_) #t)
        ((_ e e* ...)
         (bless
           (let f ((e e) (e* e*))
             (cond
               ((null? e*) `(begin #f ,e))
               (else `(if ,e ,(f (car e*) (cdr e*)) #f)))))))))
  
  (define cond-macro
    (lambda (stx)
      (syntax-match stx ()
        ((_ cls cls* ...)
         (bless
           (let f ((cls cls) (cls* cls*))
             (cond
               ((null? cls*)
                (syntax-match cls (else =>)
                  ((else e e* ...) `(begin ,e . ,e*))
                  ((e => p) `(let ((t ,e)) (if t (,p t))))
                  ((e) `(or ,e (if #f #f)))
                  ((e e* ...) `(if ,e (begin . ,e*)))
                  (_ (stx-error stx "invalid last clause"))))
               (else
                (syntax-match cls (else =>)
                  ((else e e* ...) (stx-error stx "incorrect position of keyword else"))
                  ((e => p) `(let ((t ,e)) (if t (,p t) ,(f (car cls*) (cdr cls*)))))
                  ((e) `(or ,e ,(f (car cls*) (cdr cls*))))
                  ((e e* ...) `(if ,e (begin . ,e*) ,(f (car cls*) (cdr cls*))))
                  (_ (stx-error stx "invalid last clause")))))))))))
  
  (define include-macro
    (lambda (e)
      (syntax-match e ()
        ((id filename)
         (let ((filename (stx->datum filename)))
           (unless (string? filename) (stx-error e))
           (with-input-from-file filename
             (lambda ()
               (let f ((ls '()))
                 (let ((x (read)))
                   (cond
                     ((eof-object? x)
                      (cons (bless 'begin)
                        (datum->stx id (reverse ls))))
                     (else (f (cons x ls)))))))))))))
  
  ;;; QUASISCHEME: R7RS 4.3.2's custom ellipsis, (syntax-rules <ellipsis>
  ;;; (literal ...) rule ...).  Rewrite the rules into ordinary ones: the
  ;;; custom ellipsis ELL (if not #f) becomes ..., and ... (an ordinary
  ;;; identifier in such rules) becomes (DOTS-FOR ...): a fresh
  ;;; identifier in patterns, (... ...) in templates.
  (define (replace-ellipsis x ell dots-for)
    (let f ((x x))
      (cond
        ((id? x)
         (cond
           ((and ell (bound-id=? x ell)) (scheme-stx '...))
           ((free-id=? x (scheme-stx '...)) (dots-for x))
           (else x)))
        (else
         (syntax-match x ()
           ((a . d) (cons (f a) (f d)))
           ;; vector patterns/templates: keep the elements' wraps
           (_ (if (syntax-vector? x)
                  (list->vector (map f (syntax-vector->list x)))
                  x)))))))

  ;;; QUASISCHEME: R7RS 4.3.2 lets _ and the ellipsis be literals, which
  ;;; then match only themselves.  An ellipsis literal can't be an
  ;;; ellipsis in the templates either: each ... there becomes (... ...).
  (define (escape-ellipsis x)
    (let f ((x x))
      (cond
        ((id? x)
         (if (free-id=? x (scheme-stx '...))
             (list (scheme-stx '...) x)
             x))
        (else
         (syntax-match x ()
           ((a . d) (cons (f a) (f d)))
           (_ (if (syntax-vector? x)
                  (list->vector (map f (syntax-vector->list x)))
                  x)))))))

  (define syntax-rules-macro
    (lambda (e)
      (syntax-match e ()
        ((_ ell (lits ...) (pat* tmp*) ...)
         (id? ell)
         (let ((dots (datum->syntax ell (gensym))))
           (define (rewrite ell)
             (define (pat x) (replace-ellipsis x ell (lambda (_) dots)))
             (define (tmp x)
               (replace-ellipsis x ell (lambda (x) (list (scheme-stx '...) x))))
             ;; An ordinary ... in a rule's pattern is a pattern
             ;; variable, so the template's ... must be renamed with it;
             ;; otherwise it's a symbol, escaped as (... ...).
             (define (binds-dots? p)
               (let f ((x p))
                 (cond
                   ((id? x)
                    (and (free-id=? x (scheme-stx '...))
                         (not (and ell (bound-id=? x ell)))))
                   (else
                    (syntax-match x ()
                      ((a . d) (or (f a) (f d)))
                      (_ (and (syntax-vector? x)
                              (exists f (syntax-vector->list x)))))))))
             (cons* 'syntax-rules (map pat lits)
                    (map (lambda (p t)
                           (list (pat p) (if (binds-dots? p) (pat t) (tmp t))))
                         pat* tmp*)))
           (syntax-rules-macro
             (cond
               ;; QUASISCHEME: the custom ellipsis is a literal, so the
               ;; rules have no ellipsis at all.  If it is ... itself,
               ;; the next case handles that; otherwise ... is ordinary.
               ((bound-id-member? ell lits)
                (if (free-id=? ell (scheme-stx '...))
                    (cons* 'syntax-rules lits (map list pat* tmp*))
                    (rewrite #f)))
               (else (rewrite ell))))))
        ((_ (lits ...)
            (pat* tmp*) ...)
         (begin
           (unless (for-all id? lits)
             (stx-error e "invalid literals"))
           (let ((pat* (map (lambda (pat)
                              ;; QUASISCHEME: the keyword's position is
                              ;; ignored (R6RS 11.19, R7RS 4.3.2), even
                              ;; when it is _ and _ is a literal.
                              (syntax-match pat ()
                                ((_ . rest)
                                 (cons (datum->syntax (scheme-stx 'syntax-rules) (gensym))
                                       rest))
                                (_ pat)))
                            pat*))
                 (tmp* (if (exists (lambda (x) (free-id=? x (scheme-stx '...))) lits)
                           (map escape-ellipsis tmp*)
                           tmp*)))
             (bless `(lambda (x)
                       (syntax-case x ,lits
                         ;; QUASISCHEME: (syntax tmp #t) is a
                         ;; syntax-rules template, which SRFI 149 extends
                         ;; (see syntax-transformer).
                         ,@(map (lambda (pat tmp)
                                  `(,pat (syntax ,tmp #t)))
                                pat* tmp*))))))))))
  
  (define quasiquote-macro
    (let ()
      (define-syntax app
        (syntax-rules (quote)
          ((_ 'x arg* ...)
           (list (scheme-stx 'x) arg* ...))))
      (define-syntax app*
        (syntax-rules (quote)
          ((_ 'x arg* ... last)
           (cons* (scheme-stx 'x) arg* ... last))))
      (define quasicons*
        (lambda (x y)
          (let f ((x x))
            (if (null? x) y (quasicons (car x) (f (cdr x)))))))
      (define quasicons
        (lambda (x y)
          (syntax-match y (quote list)
            ((quote dy)
             (syntax-match x (quote)
               ((quote dx) (app 'quote (cons dx dy)))
               (_
                (syntax-match dy ()
                  (() (app 'list x))
                  (_  (app 'cons x y))))))
            ((list stuff ...)
             (app* 'list x stuff))
            (_ (app 'cons x y)))))
      (define quasiappend
        (lambda (x y)
          (let ((ls (let f ((x x))
                      (if (null? x)
                          (syntax-match y (quote)
                            ((quote ()) '())
                            (_ (list y)))
                          (syntax-match (car x) (quote)
                            ((quote ()) (f (cdr x)))
                            (_ (cons (car x) (f (cdr x)))))))))
            (cond
              ((null? ls) (app 'quote '()))
              ((null? (cdr ls)) (car ls))
              (else (app* 'append ls))))))
      (define quasivector
        (lambda (x)
          (let ((pat-x x))
            (syntax-match pat-x (quote)
              ((quote (x* ...)) (app 'quote (list->vector x*)))
              (_ (let f ((x x) (k (lambda (ls) (app* 'vector ls))))
                   (syntax-match x (quote list cons)
                     ((quote (x* ...))
                      (k (map (lambda (x) (app 'quote x)) x*)))
                     ((list x* ...)
                      (k x*))
                     ((cons x y)
                      (f y (lambda (ls) (k (cons x ls)))))
                     (_ (app 'list->vector pat-x)))))))))
      (define vquasi
        (lambda (p lev)
          (syntax-match p ()
            ((p . q)
             (syntax-match p (unquote unquote-splicing)
               ((unquote p ...)
                (if (= lev 0)
                    (quasicons* p (vquasi q lev))
                    (quasicons
                      (quasicons (app 'quote 'unquote)
                                 (quasi p (- lev 1)))
                      (vquasi q lev))))
               ((unquote-splicing p ...)
                (if (= lev 0)
                    (quasiappend p (vquasi q lev))
                    (quasicons
                      (quasicons
                        (app 'quote 'unquote-splicing)
                        (quasi p (- lev 1)))
                      (vquasi q lev))))
               (p (quasicons (quasi p lev) (vquasi q lev)))))
            (() (app 'quote '())))))
      (define quasi
        (lambda (p lev)
          (syntax-match p (unquote unquote-splicing quasiquote)
            ((unquote p)
             (if (= lev 0)
                 p
                 (quasicons (app 'quote 'unquote) (quasi (list p) (- lev 1)))))
            (((unquote p ...) . q)
             (if (= lev 0)
                 (quasicons* p (quasi q lev))
                 (quasicons
                   (quasicons (app 'quote 'unquote) (quasi p (- lev 1)))
                   (quasi q lev))))
            (((unquote-splicing p ...) . q)
             (if (= lev 0)
                 (quasiappend p (quasi q lev))
                 (quasicons
                   (quasicons
                     (app 'quote 'unquote-splicing)
                     (quasi p (- lev 1)))
                   (quasi q lev))))
            ((quasiquote p)
             (quasicons (app 'quote 'quasiquote) (quasi (list p) (+ lev 1))))
            ((p . q) (quasicons (quasi p lev) (quasi q lev)))
            ;;; QUASISCHEME: (not (stx? x)) kept a syntax object, a
            ;;; vector in the original, from matching; it's a record now.
            (#(x ...) (quasivector (vquasi x lev)))
            (p (app 'quote p)))))
      (lambda (x)
        (syntax-match x ()
          ((_ e) (quasi e 0))))))
  
  (define quasisyntax-macro
    (let () ;;; FIXME: not really correct
      (define quasi
        (lambda (p lev)
          (syntax-match p (unsyntax unsyntax-splicing quasisyntax)
            ((unsyntax p)
             (if (= lev 0)
                 (let ((g (gensym)))
                   (values (list g) (list p) g))
                 (let-values (((lhs* rhs* p) (quasi p (- lev 1))))
                   (values lhs* rhs* (list 'unsyntax p)))))
            (unsyntax (= lev 0)
             (stx-error p "incorrect use of unsyntax"))
            ;; QUASISCHEME: R6RS 11.19 allows any number of operands in
            ;; (unsyntax e ...) and (unsyntax-splicing e ...) in a list:
            ;; each value is inserted (spliced) in turn.  The 2007 code
            ;; took exactly one.
            (((unsyntax p* ...) . q) (= lev 0)
             (let-values (((lhs* rhs* q) (quasi q lev)))
               (let ((g* (map (lambda (x) (gensym)) p*)))
                 (values (append g* lhs*) (append p* rhs*)
                         (append g* q)))))
            (((unsyntax-splicing p* ...) . q)
             (let-values (((lhs* rhs* q) (quasi q lev)))
               (if (= lev 0)
                   (let ((g* (map (lambda (x) (gensym)) p*)))
                     (values (append (map (lambda (g) `(,g ...)) g*) lhs*)
                             (append p* rhs*)
                             (let f ((g* g*))
                               (if (null? g*) q `(,(car g*) ... . ,(f (cdr g*)))))))
                   (let-values (((lhs2* rhs2* p*) (quasi p* (- lev 1))))
                     (values (append lhs2* lhs*)
                             (append rhs2* rhs*)
                             `((unsyntax-splicing . ,p*) . ,q))))))
            (unsyntax-splicing (= lev 0)
             (stx-error p "incorrect use of unsyntax-splicing"))
            ((quasisyntax p)
             (let-values (((lhs* rhs* p) (quasi p (+ lev 1))))
                (values lhs* rhs* `(quasisyntax ,p))))
            ((p . q)
             (let-values (((lhs* rhs* p) (quasi p lev))
                          ((lhs2* rhs2* q) (quasi q lev)))
                (values (append lhs2* lhs*)
                        (append rhs2* rhs*)
                        (cons p q))))
            ;;; QUASISCHEME: no (not (stx? p)) fender, as in quasi, and
            ;;; the elements are one list, so that unsyntax-splicing works
            ;;; in a vector as in a list.
            (#(x ...)
             (let-values (((lhs* rhs* x*) (quasi x lev)))
               (values lhs* rhs* (list->vector x*))))
            (_ (values '() '() p)))))
      (lambda (x)
        (syntax-match x ()
          ((_ e)
           (let-values (((lhs* rhs* v) (quasi e 0)))
              (bless
                `(syntax-case (list ,@rhs*) ()
                   (,lhs* (syntax ,v))))))))))


  (define define-struct-macro
    (if-wants-define-struct
      (lambda (e)
        (define enumerate
          (lambda (ls)
            (let f ((i 0) (ls ls))
              (cond
                ((null? ls) '())
                (else (cons i (f (+ i 1) (cdr ls))))))))
        (define mkid
          (lambda (id str)
            (datum->stx id (string->symbol str))))
        (syntax-match e ()
          ((_ name (field* ...))
           (let* ((namestr (symbol->string (id->sym name)))
                  (fields (map id->sym field*))
                  (fieldstr* (map symbol->string fields))
                  (rtd (datum->stx name (make-struct-type namestr fields)))
                  (constr (mkid name (string-append "make-" namestr)))
                  (pred (mkid name (string-append namestr "?")))
                  (i* (enumerate field*))
                  (getters
                   (map (lambda (x)
                          (mkid name (string-append namestr "-" x)))
                        fieldstr*))
                  (setters
                   (map (lambda (x)
                          (mkid name (string-append "set-" namestr "-" x "!")))
                        fieldstr*)))
             (bless
               `(begin
                  (define-syntax ,name (cons '$rtd ',rtd))
                  (define ,constr
                    (lambda ,field*
                      ($struct ',rtd ,@field*)))
                  (define ,pred
                    (lambda (x) ($struct/rtd? x ',rtd)))
                  ,@(map (lambda (getter i)
                            `(define ,getter
                               (lambda (x)
                                 (if ($struct/rtd? x ',rtd)
                                     ($struct-ref x ,i)
                                     (error ',getter
                                            "not a struct of required type"
                                            x ',rtd)))))
                         getters i*)
                  ,@(map (lambda (setter i)
                            `(define ,setter
                               (lambda (x v)
                                 (if ($struct/rtd? x ',rtd)
                                     ($struct-set! x ,i v)
                                     (error ',setter
                                            "not a struct of required type"
                                            x ',rtd)))))
                         setters i*)))))))
      (lambda (stx)
        (stx-error stx "define-struct not supported"))))


  (define define-record-type-macro
    (lambda (x)
      (define (id ctxt . str*)
        (datum->syntax ctxt 
          (string->symbol 
            (apply string-append 
              (map (lambda (x) 
                     (cond
                       ((symbol? x) (symbol->string x))
                       ((string? x) x)
                       (else (error 'define-record-type "BUG"))))
                   str*)))))
      (define (get-record-name spec)
        (syntax-match spec ()
          ((foo make-foo foo?) foo)
          (foo foo)))
      (define (get-record-constructor-name spec ctxt)
        (syntax-match spec ()
          ((foo make-foo foo?) make-foo)
          (foo (id ctxt "make-" (stx->datum foo)))))
      (define (get-record-predicate-name spec ctxt)
        (syntax-match spec ()
          ((foo make-foo foo?) foo?)
          (foo (id ctxt (stx->datum foo) "?"))))
      (define (get-clause id ls)
        (syntax-match ls ()
          (() #f)
          (((x . rest) . ls)
           (if (free-id=? (bless id) x)
               `(,x . ,rest)
               (get-clause id ls)))))
      (define (foo-rtd-code ctxt name clause*) 
        (define (convert-field-spec* ls)
          (list->vector
            (map (lambda (x) 
                   (syntax-match x (mutable immutable)
                     ((mutable name . rest) `(mutable ,name))
                     ((immutable name . rest) `(immutable ,name))
                     (name `(immutable ,name))))
               ls)))
        ;;; QUASISCHEME: the clauses are sealed and opaque, not sealed?
        ;;; and opaque?, and a parent can be given as (parent-rtd rtd rcd).
        (let ((parent-rtd-code 
               (syntax-match (get-clause 'parent clause*) ()
                 ((_ name) `(record-type-descriptor ,name))
                 (_ (syntax-match (get-clause 'parent-rtd clause*) ()
                      ((_ rtd rcd) rtd)
                      (_ '#f)))))
              (uid-code
               (syntax-match (get-clause 'nongenerative clause*) ()
                 ((_)     `',(gensym))
                 ((_ uid) `',uid)
                 (_       #f)))
              (sealed?
               (syntax-match (get-clause 'sealed clause*) ()
                 ((_ v) (eq? (stx->datum v) #t))
                 (_     #f)))
              (opaque?
               (syntax-match (get-clause 'opaque clause*) ()
                 ((_ v) (eq? (stx->datum v) #t))
                 (_     #f)))
              (fields 
               (syntax-match (get-clause 'fields clause*) ()
                 ((_ field-spec* ...)
                  `(quote ,(convert-field-spec* field-spec*)))
                 (_ ''#()))))
          (bless
            `(make-record-type-descriptor ',name
               ,parent-rtd-code 
               ,uid-code ,sealed? ,opaque? ,fields))))
      (define (foo-rcd-code clause* foo-rtd protocol) 
        (let ((parent-rcd-code 
               (syntax-match (get-clause 'parent clause*) ()
                 ((_ name) `(record-constructor-descriptor ,name))
                 (_ (syntax-match (get-clause 'parent-rtd clause*) ()
                      ((_ rtd rcd) rcd)
                      (_ #f))))))
          `(make-record-constructor-descriptor ,foo-rtd
               ,parent-rcd-code ,protocol)))
      (define (get-protocol-code clause*)
        (syntax-match (get-clause 'protocol clause*) ()
          ((_ expr) expr)
          (_        #f)))
      (define (get-fields clause*)
        (syntax-match clause* (fields)
          (() '())
          (((fields f* ...) . _) f*)
          ((_ . rest) (get-fields rest))))
      (define (get-mutator-indices fields)
        (let f ((fields fields) (i 0))
          (syntax-match fields (mutable)
            (() '())
            (((mutable . _) . rest)
             (cons i (f rest (+ i 1))))
            ((_ . rest)
             (f rest (+ i 1))))))
      ;;; QUASISCHEME: the final R6RS names the default mutator
      ;;; <record name>-<field name>-set! (library report 6.2); this
      ;;; 2007 code predates that and produced set-<record>-<field>!.
      (define (get-mutators foo fields ctxt)
        (define (gen-name x) 
          (datum->syntax ctxt
            (string->symbol 
              (string-append
                (symbol->string (syntax->datum foo))
                "-"
                (symbol->string (syntax->datum x))
                "-set!"))))
        (let f ((fields fields))
          (syntax-match fields (mutable)
            (() '())
            (((mutable name accessor mutator) . rest) 
             (cons mutator (f rest)))
            (((mutable name) . rest)
             (cons (gen-name name) (f rest)))
            ((_ . rest) (f rest)))))
      (define (get-accessors foo fields ctxt)
        (define (gen-name x) 
          (datum->syntax ctxt
            (string->symbol 
              (string-append
                (symbol->string (syntax->datum foo))
                "-"
                (symbol->string (syntax->datum x))))))
        (map 
          (lambda (field)
            (syntax-match field (mutable immutable)
              ((mutable name accessor mutator) (id? accessor) accessor)
              ((immutable name accessor)       (id? accessor) accessor)
              ((mutable name)                  (id? name) (gen-name name))
              ((immutable name)                (id? name) (gen-name name))
              (name                            (id? name) (gen-name name))
              (others (stx-error field "invalid field spec"))))
          fields))
      (define (enumerate ls)
        (let f ((ls ls) (i 0))
          (cond
            ((null? ls) '())
            (else (cons i (f (cdr ls) (+ i 1)))))))
      ;;; QUASISCHEME: the names made for a record (make-foo, foo?,
      ;;; foo-x, foo-x-set!) are in the record name's context, as Chez
      ;;; makes them, not the define-record-type keyword's: when a macro's
      ;;; output holds the keyword and its use supplies the name, the
      ;;; names are the use's.  Without a macro the two are the same.
      (define (do-define-record ctxt namespec clause*)
        (let* ((foo (get-record-name namespec))
               (foo-rtd (gensym))
               (foo-rcd (gensym))
               (protocol (gensym))
               (make-foo (get-record-constructor-name namespec foo))
               (fields (get-fields clause*))
               (idx* (enumerate fields))
               (foo-x* (get-accessors foo fields foo))
               (set-foo-x!* (get-mutators foo fields foo))
               (set-foo-idx* (get-mutator-indices fields))
               (foo? (get-record-predicate-name namespec foo))
               (foo-rtd-code (foo-rtd-code ctxt foo clause*))
               (foo-rcd-code (foo-rcd-code clause* foo-rtd protocol))
               (protocol-code (get-protocol-code clause*)))
          (bless
            `(begin
               (define ,foo-rtd ,foo-rtd-code)
               (define ,protocol ,protocol-code)
               (define ,foo-rcd ,foo-rcd-code)
               (define-syntax ,foo 
                 (list '$rtd (syntax ,foo-rtd) (syntax ,foo-rcd)))
               (define ,foo? (record-predicate ,foo-rtd))
               (define ,make-foo (record-constructor ,foo-rcd))
               ,@(map 
                   (lambda (foo-x idx)
                     `(define ,foo-x (record-accessor ,foo-rtd ,idx)))
                   foo-x* idx*)
               ,@(map 
                   (lambda (set-foo-x! idx)
                     `(define ,set-foo-x! (record-mutator ,foo-rtd ,idx)))
                   set-foo-x!* set-foo-idx*)))))
      (syntax-match x ()
        ((ctxt namespec clause* ...)
         (do-define-record ctxt namespec clause*)))))
  
  (define define-condition-type-macro
    (lambda (x)
      (define (mkname name suffix)
        (datum->syntax name 
           (string->symbol 
             (string-append 
               (symbol->string (syntax->datum name))
               suffix))))
      (syntax-match x ()
        ((ctxt name super constructor predicate (field* accessor*) ...)
         (and (id? name) 
              (id? super)
              (id? constructor)
              (id? predicate)
              (for-all id? field*)
              (for-all id? accessor*))
         (let ((aux-accessor* (map (lambda (x) (gensym)) accessor*)))
           (bless
              `(begin
                 (define-record-type (,name ,constructor ,(gensym))
                    (parent ,super)
                    (fields ,@(map (lambda (field aux) 
                                     `(immutable ,field ,aux))
                                   field* aux-accessor*))
                    (nongenerative)
                    (sealed #f) (opaque #f))
                 (define ,predicate (condition-predicate
                                      (record-type-descriptor ,name)))
                 ,@(map 
                     (lambda (accessor aux)
                        `(define ,accessor 
                           (condition-accessor
                             (record-type-descriptor ,name) ,aux)))
                     accessor* aux-accessor*))))))))
  
  (define incorrect-usage-macro
    (lambda (e) (stx-error e "incorrect usage of auxilary keyword")))
  
  (define parameterize-transformer ;;; go away
    (lambda (e r mr)
      (syntax-match e ()
        ((_ () b b* ...)
         (chi-internal (cons b b*) r mr))
        ((_ ((olhs* orhs*) ...) b b* ...)
         (let ((lhs* (map (lambda (x) (gen-lexical 'lhs)) olhs*))
               (rhs* (map (lambda (x) (gen-lexical 'rhs)) olhs*))
               (t*   (map (lambda (x) (gen-lexical 't)) olhs*))
               (swap (gen-lexical 'swap)))
           (build-let no-source
             (append lhs* rhs*)
             (append (chi-expr* olhs* r mr) (chi-expr* orhs* r mr))
             (build-let no-source
               (list swap)
               (list (build-lambda no-source '()
                       (build-sequence no-source
                         (map (lambda (t lhs rhs)
                                (build-let no-source
                                  (list t)
                                  (list (build-application no-source
                                          (build-lexical-reference no-source lhs)
                                          '()))
                                  (build-sequence no-source
                                    (list (build-application no-source
                                            (build-lexical-reference no-source lhs)
                                            (list (build-lexical-reference no-source rhs)))
                                          (build-lexical-assignment no-source rhs
                                            (build-lexical-reference no-source t))))))
                              t* lhs* rhs*))))
               (build-application no-source
                 (build-primref no-source 'dynamic-wind)
                 (list (build-lexical-reference no-source swap)
                       (build-lambda no-source '()
                         (chi-internal (cons b b*) r mr))
                       (build-lexical-reference no-source swap))))))))))
  
  (define foreign-call-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ name arg* ...)
         (build-foreign-call no-source
           (chi-expr name r mr)
           (chi-expr* arg* r mr))))))

  ;; p in pattern:                        matches:
  ;;   ()                                 empty list
  ;;   _                                  anything (no binding created)
  ;;   any                                anything
  ;;   (p1 . p2)                          pair
  ;;   #(free-id <key>)                   <key> with free-identifier=?
  ;;   each-any                           any proper list
  ;;   #(each p)                          (p*)
  ;;   #(each+ p1 (p2_1 ... p2_n) p3)      (p1* (p2_n ... p2_1) . p3)
  ;;   #(vector p)                        #(x ...) if p matches (x ...)
  ;;   #(atom <object>)                   <object> with "equal?"
  (define convert-pattern
   ; returns syntax-dispatch pattern & ids
    (lambda (pattern keys)
      ;; QUASISCHEME: ... in keys (from syntax-rules) is a literal.
      (define (ellipsis? x)
        (and (id? x)
             (free-id=? x (scheme-stx '...))
             (not (bound-id-member? x keys))))
      (define cvt*
        (lambda (p* n ids)
          (if (null? p*)
              (values '() ids)
              (let-values (((y ids) (cvt* (cdr p*) n ids)))
                (let-values (((x ids) (cvt (car p*) n ids)))
                  (values (cons x y) ids))))))
      (define cvt
        (lambda (p n ids)
          (syntax-match p ()
            (id (id? id)
             (cond
               ((bound-id-member? p keys)
                (values `#(free-id ,p) ids))
               ((free-id=? p (scheme-stx '_))
                (values '_ ids))
               (else (values 'any (cons (cons p n) ids)))))
            ((p dots) (ellipsis? dots)
             (let-values (((p ids) (cvt p (+ n 1) ids)))
               (values
                 (if (eq? p 'any) 'each-any `#(each ,p))
                 ids)))
            ((x dots ys ... . z) (ellipsis? dots)
             (let-values (((z ids) (cvt z n ids)))
               (let-values (((ys ids) (cvt* ys n ids)))
                 (let-values (((x ids) (cvt x (+ n 1) ids)))
                   (values `#(each+ ,x ,(reverse ys) ,z) ids)))))
            ((x . y)
             (let-values (((y ids) (cvt y n ids)))
               (let-values (((x ids) (cvt x n ids)))
                 (values (cons x y) ids))))
            (() (values '() ids))
            (#(p ...) (not (stx? p))
             (let-values (((p ids) (cvt p n ids)))
               (values `#(vector ,p) ids)))
            (datum
             (values `#(atom ,(stx->datum datum)) ids)))))
      (cvt pattern 0 '())))

  (define syntax-dispatch
    (lambda (e p)
      (define stx^
        (lambda (e m* s*)
          ;;; QUASISCHEME: a list's empty tail is (), as Chez's is.
          (if (or (null? e) (and (null? m*) (null? s*)))
              e
              (mkstx e m* s*))))
      (define match-each
        (lambda (e p m* s*)
          (cond
            ((pair? e)
             (let ((first (match (car e) p m* s* '())))
               (and first
                    (let ((rest (match-each (cdr e) p m* s*)))
                      (and rest (cons first rest))))))
            ((null? e) '())
            ((stx? e)
             (let-values (((m* s*) (join-wraps m* s* e)))
               (match-each (stx-expr e) p m* s*)))
            ((annotation? e) (match-each (annotation-expression e) p m* s*))
            (else #f))))
      (define match-each+
        (lambda (e x-pat y-pat z-pat m* s* r)
          (let f ((e e) (m* m*) (s* s*))
            (cond
              ((pair? e)
               (let-values (((xr* y-pat r) (f (cdr e) m* s*)))
                 (if r
                     (if (null? y-pat)
                         (let ((xr (match (car e) x-pat m* s* '())))
                           (if xr
                               (values (cons xr xr*) y-pat r)
                               (values #f #f #f)))
                         (values
                           '()
                           (cdr y-pat)
                           (match (car e) (car y-pat) m* s* r)))
                     (values #f #f #f))))
              ((stx? e)
               (let-values (((m* s*) (join-wraps m* s* e)))
                 (f (stx-expr e) m* s*)))
              ((annotation? e) (f (annotation-expression e) m* s*))
              (else (values '() y-pat (match e z-pat m* s* r)))))))
      (define match-each-any
        (lambda (e m* s*)
          (cond
            ((pair? e)
             (let ((l (match-each-any (cdr e) m* s*)))
               (and l (cons (stx^ (car e) m* s*) l))))
            ((null? e) '())
            ((stx? e)
             (let-values (((m* s*) (join-wraps m* s* e)))
               (match-each-any (stx-expr e) m* s*)))
            ((annotation? e) (match-each-any (annotation-expression e) m* s*))
            (else #f))))
      (define match-empty
        (lambda (p r)
          (cond
            ((null? p) r)
            ((eq? p '_) r)
            ((eq? p 'any) (cons '() r))
            ((pair? p) (match-empty (car p) (match-empty (cdr p) r)))
            ((eq? p 'each-any) (cons '() r))
            (else
             (case (vector-ref p 0)
               ((each) (match-empty (vector-ref p 1) r))
               ((each+)
                (match-empty
                  (vector-ref p 1)
                  (match-empty
                    (reverse (vector-ref p 2))
                    (match-empty (vector-ref p 3) r))))
               ((free-id atom) r)
               ((vector) (match-empty (vector-ref p 1) r))
               (else (error 'syntax-dispatch "invalid pattern" p)))))))
      (define combine
        (lambda (r* r)
          (if (null? (car r*))
              r
              (cons (map car r*) (combine (map cdr r*) r)))))
      (define match*
        (lambda (e p m* s* r)
          (cond
            ((null? p) (and (null? e) r))
            ((pair? p)
             (and (pair? e)
                  (match (car e) (car p) m* s*
                    (match (cdr e) (cdr p) m* s* r))))
            ((eq? p 'each-any)
             (let ((l (match-each-any e m* s*))) (and l (cons l r))))
            (else
             (case (vector-ref p 0)
               ((each)
                (if (null? e)
                    (match-empty (vector-ref p 1) r)
                    (let ((r* (match-each e (vector-ref p 1) m* s*)))
                      (and r* (combine r* r)))))
               ((free-id)
                (and (symbol? e)
                     (free-id=? (stx^ e m* s*) (vector-ref p 1))
                     r))
               ((each+)
                (let-values (((xr* y-pat r)
                              (match-each+ e (vector-ref p 1)
                                (vector-ref p 2) (vector-ref p 3) m* s* r)))
                  (and r
                       (null? y-pat)
                       (if (null? xr*)
                           (match-empty (vector-ref p 1) r)
                           (combine xr* r)))))
               ((atom) (and (equal? (vector-ref p 1) (strip e m*)) r))
               ((vector)
                (and (vector? e)
                     (match (vector->list e) (vector-ref p 1) m* s* r)))
               (else (error 'syntax-dispatch "invalid pattern" p)))))))
      (define match
        (lambda (e p m* s* r)
          (cond
            ((not r) #f)
            ((eq? p '_) r)
            ((eq? p 'any) (cons (stx^ e m* s*) r))
            ((stx? e)
             (let-values (((m* s*) (join-wraps m* s* e)))
               (match (stx-expr e) p m* s* r)))
            ((annotation? e) (match (annotation-expression e) p m* s* r))
            (else (match* e p m* s* r)))))
      (match e p '() '() '())))
  
  (define ellipsis?
    (lambda (x)
      (and (id? x) (free-id=? x (scheme-stx '...)))))

  (define syntax-case-transformer
    (let ()
      (define build-dispatch-call
        (lambda (pvars expr y r mr)
          (let ((ids (map car pvars))
                (levels (map cdr pvars)))
            (let ((labels (map gen-label ids))
                  (new-vars (map gen-lexical ids)))
              (let ((body
                     (chi-expr
                       (add-subst (make-full-rib ids labels) expr)
                       (append
                         (map (lambda (label var level)
                                (cons label (make-binding 'syntax (cons var level))))
                              labels new-vars (map cdr pvars))
                         r)
                       mr)))
                (build-application no-source
                  (build-primref no-source 'apply)
                  (list (build-lambda no-source new-vars body) y)))))))
      (define invalid-ids-error
        (lambda (id* e class)
          (let find ((id* id*) (ok* '()))
            (if (null? id*)
                (stx-error e) ; shouldn't happen
                (if (id? (car id*))
                    (if (bound-id-member? (car id*) ok*)
                        (syntax-error (car id*) "duplicate " class)
                        (find (cdr id*) (cons (car id*) ok*)))
                    (syntax-error (car id*) "invalid " class))))))
      (define gen-clause
        (lambda (x keys clauses r mr pat fender expr)
          (let-values (((p pvars) (convert-pattern pat keys)))
            (cond
              ((not (distinct-bound-ids? (map car pvars)))
               (invalid-ids-error (map car pvars) pat "pattern variable"))
              ((not (for-all (lambda (x) (not (ellipsis? (car x)))) pvars))
               (stx-error pat "misplaced ellipsis in syntax-case pattern"))
              (else
               (let ((y (gen-lexical 'tmp)))
                 (let ((test
                        (cond
                          ((eq? fender #t) y)
                          (else
                           (let ((call
                                  (build-dispatch-call
                                     pvars fender y r mr)))
                             (build-conditional no-source
                                (build-lexical-reference no-source y)
                                call
                                (build-data no-source #f)))))))
                    (let ((conseq
                           (build-dispatch-call pvars expr
                             (build-lexical-reference no-source y)
                             r mr)))
                      (let ((altern
                             (gen-syntax-case x keys clauses r mr)))
                        (build-application no-source
                          (build-lambda no-source (list y)
                            (build-conditional no-source test conseq altern))
                          (list
                            (build-application no-source
                              (build-primref no-source 'syntax-dispatch)
                              (list
                                (build-lexical-reference no-source x)
                                (build-data no-source p))))))))))))))
      (define gen-syntax-case
        (lambda (x keys clauses r mr)
          (if (null? clauses)
              (build-application no-source
                (build-primref no-source 'syntax-error)
                (list (build-lexical-reference no-source x)))
              (syntax-match (car clauses) ()
                ((pat expr)
                 (if (and (id? pat)
                          (not (bound-id-member? pat keys))
                          (not (ellipsis? pat)))
                     (if (free-id=? pat (scheme-stx '_))
                         (chi-expr expr r mr)
                         (let ((lab (gen-label pat))
                               (lex (gen-lexical pat)))
                           (let ((body
                                  (chi-expr
                                    (add-subst (make-full-rib (list pat) (list lab)) expr)
                                    (cons (cons lab (make-binding 'syntax (cons lex 0))) r)
                                    mr)))
                              (build-application no-source
                                (build-lambda no-source (list lex) body)
                                (list (build-lexical-reference no-source x))))))
                     (gen-clause x keys (cdr clauses) r mr pat #t expr)))
                ((pat fender expr)
                 (gen-clause x keys (cdr clauses) r mr pat fender expr))))))
      (lambda (e r mr)
        (syntax-match e ()
          ((_ expr (keys ...) clauses ...)
           (begin
             ;; QUASISCHEME: ... may be a literal, as in R7RS's
             ;; syntax-rules, which expands into syntax-case.
             (unless (for-all id? keys)
               (stx-error e "invalid literals"))
             (let ((x (gen-lexical 'tmp)))
               (let ((body (gen-syntax-case x keys clauses r mr)))
                 (build-application no-source
                   (build-lambda no-source (list x) body)
                   (list (chi-expr expr r mr)))))))))))
    (define syntax-transformer
      (let ()
        (define gen-syntax
          (lambda (src e r maps ellipsis? vec?)
            (syntax-match e ()
              (dots (ellipsis? dots)
               (stx-error src "misplaced ellipsis in syntax form"))
              (id (id? id)
               (let* ((label (id->label e))
                      (b (label->binding label r)))
                   (if (eq? (binding-type b) 'syntax)
                       (let-values (((var maps)
                                     (let ((var.lev (binding-value b)))
                                       (gen-ref/excess src (car var.lev) (cdr var.lev) maps))))
                         (values (list 'ref var) maps))
                       (values (list 'quote e) maps))))
              ((dots e) (ellipsis? dots)
               (if vec?
                   (stx-error src "misplaced ellipsis in syntax form")
                   (gen-syntax src e r maps (lambda (x) #f) #f)))
              ((x dots . y) (ellipsis? dots)
               (let f ((y y)
                       (k (lambda (maps)
                            (let-values (((x maps)
                                          (gen-syntax src x r
                                            (cons '() maps) ellipsis? #f)))
                              (if (null? (car maps))
                                  (extra-ellipsis src)
                                  (values (gen-map x (car maps)) (cdr maps)))))))
                 (syntax-match y ()
                   (() (k maps))
                   ((dots . y) (ellipsis? dots)
                    (f y
                       (lambda (maps)
                         (let-values (((x maps) (k (cons '() maps))))
                           (if (null? (car maps))
                               (extra-ellipsis src)
                               (values (gen-mappend x (car maps)) (cdr maps)))))))
                   (_
                    (let-values (((y maps)
                                  (gen-syntax src y r maps ellipsis? vec?)))
                      (let-values (((x maps) (k maps)))
                        (values (gen-append x y) maps)))))))
              ((x . y)
               (let-values (((xnew maps)
                             (gen-syntax src x r maps ellipsis? #f)))
                 (let-values (((ynew maps)
                               (gen-syntax src y r maps ellipsis? vec?)))
                   (values (gen-cons e x y xnew ynew) maps))))
              ;;; QUASISCHEME: no (not (stx? e)) fender, as in quasi.
              (#(ls ...)
               (let-values (((lsnew maps)
                             (gen-syntax src ls r maps ellipsis? #t)))
                 (values (gen-vector e ls lsnew) maps)))
              (_ (values `(quote ,e) maps)))))
        ;; QUASISCHEME: SRFI 149: in a syntax-rules template, a pattern
        ;; variable under more ellipses than in its pattern is repeated
        ;; for the innermost excess ones, so it iterates in the outermost
        ;; maps.  Other
        ;; expanders (and code written for them) iterate it in the
        ;; innermost; a template that has no meaning SRFI 149's way gets
        ;; that one (see the syntax transformer below).
        (define gen-ref/excess
          (lambda (src var level maps)
            (let ((excess (- (length maps) level)))
              (if (and (> excess 0) srfi-149-escape)
                  (let-values (((var outer) (gen-ref src var level (list-tail maps excess))))
                    (values var
                            (let f ((maps maps) (n excess))
                              (if (= n 0) outer (cons (car maps) (f (cdr maps) (- n 1)))))))
                  (gen-ref src var level maps)))))
        (define gen-ref
          (lambda (src var level maps)
            (if (= level 0)
                (values var maps)
                (if (null? maps)
                    (stx-error src "missing ellipsis in syntax form")
                    (let-values (((outer-var outer-maps)
                                  (gen-ref src var (- level 1) (cdr maps))))
                      (cond
                        ((assq outer-var (car maps)) =>
                         (lambda (b) (values (cdr b) maps)))
                        (else
                         (let ((inner-var (gen-lexical 'tmp)))
                           (values
                             inner-var
                             (cons
                               (cons (cons outer-var inner-var) (car maps))
                               outer-maps))))))))))
        (define gen-append
          (lambda (x y)
            (if (equal? y '(quote ())) x `(append ,x ,y))))
        (define gen-mappend
          (lambda (e map-env)
            `(apply (primitive append) ,(gen-map e map-env))))
        (define gen-map
          (lambda (e map-env)
            (let ((formals (map cdr map-env))
                  (actuals (map (lambda (x) `(ref ,(car x))) map-env)))
              (cond
               ; identity map equivalence:
               ; (map (lambda (x) x) y) == y
                ((eq? (car e) 'ref)
                 (car actuals))
               ; eta map equivalence:
               ; (map (lambda (x ...) (f x ...)) y ...) == (map f y ...)
                ((for-all
                   (lambda (x) (and (eq? (car x) 'ref) (memq (cadr x) formals)))
                   (cdr e))
                 (let ((args (map (let ((r (map cons formals actuals)))
                                    (lambda (x) (cdr (assq (cadr x) r))))
                                  (cdr e))))
                   `(map (primitive ,(car e)) . ,args)))
                (else (cons* 'map (list 'lambda formals e) actuals))))))
        (define gen-cons
          (lambda (e x y xnew ynew)
            (case (car ynew)
              ((quote)
               (if (eq? (car xnew) 'quote)
                   (let ((xnew (cadr xnew)) (ynew (cadr ynew)))
                     (if (and (eq? xnew x) (eq? ynew y))
                         `(quote ,e)
                         `(quote ,(cons xnew ynew))))
                   ;; QUASISCHEME: and a wrapped (), so that #'(a b)
                   ;; is a list, as other expanders make it
                   (if (or (null? (cadr ynew)) (syntax-null? (cadr ynew)))
                       `(list ,xnew)
                       `(cons ,xnew ,ynew))))
              ((list) `(list ,xnew . ,(cdr ynew)))
              (else `(cons ,xnew ,ynew)))))
        (define gen-vector
          (lambda (e ls lsnew)
            (cond
              ((eq? (car lsnew) 'quote)
               (if (eq? (cadr lsnew) ls)
                   `(quote ,e)
                   `(quote #(,@(cadr lsnew)))))
              ((eq? (car lsnew) 'list)
               `(vector . ,(cdr lsnew)))
              (else `(list->vector ,lsnew)))))
        (define regen
          (lambda (x)
            (case (car x)
              ((ref) (build-lexical-reference no-source (cadr x)))
              ((primitive) (build-primref no-source (cadr x)))
              ((quote) (build-data no-source (cadr x)))
              ((lambda) (build-lambda no-source (cadr x) (regen (caddr x))))
              ((map)
               (let ((ls (map regen (cdr x))))
                 (build-application no-source
                   (build-primref no-source 'map)
                   ls)))
              (else
               (build-application no-source
                 (build-primref no-source (car x))
                 (map regen (cdr x)))))))
        (lambda (e r mr)
          (syntax-match e ()
            ;; QUASISCHEME: a syntax-case template iterates an excess
            ;; pattern variable innermost, as Chez and Guile do: code
            ;; written for them relies on it.
            ((_ x)
             (let-values (((e maps) (gen-syntax e x r '() ellipsis? #f)))
               (regen e)))
            ((_ x srfi-149)
             ;; QUASISCHEME: SRFI 149's way, else the other (above)
             (let ((first (call-with-current-continuation
                           (lambda (k)
                             (set! srfi-149-escape k)
                             (let-values (((e maps) (gen-syntax e x r '() ellipsis? #f)))
                               (list e))))))
               (set! srfi-149-escape #f)
               (if first
                   (regen (car first))
                   (let-values (((e maps) (gen-syntax e x r '() ellipsis? #f)))
                     (regen e)))))))))

  ;;; QUASISCHEME: while a template is expanded SRFI 149's way, the
  ;;; continuation to give up with; else #f.
  (define srfi-149-escape #f)
  (define (extra-ellipsis src)
    (if srfi-149-escape
        (srfi-149-escape #f)
        (stx-error src "extra ellipsis in syntax form")))
  
  ;;; QUASISCHEME: (syntax-parameterize ((keyword transformer) ...)
  ;;; body ...), SRFI 139: the body, with each keyword bound to its new
  ;;; transformer wherever its binding is referred to.
  (define syntax-parameterize-transformer
    (lambda (e r mr)
      (syntax-match e ()
        ((_ ((id* rhs*) ...) b b* ...)
         (begin
           (unless (for-all id? id*)
             (stx-error e "invalid identifiers"))
           (let ((lab* (map (lambda (id)
                              (or (id->label id) (stx-error id "unbound identifier")))
                            id*))
                 (binding* (map (lambda (x) (make-eval-transformer (expand-transformer x mr)))
                                rhs*)))
             (for-each (lambda (lab) (hashtable-set! parameterized-labels lab #t)) lab*)
             (chi-internal (cons b b*)
                           (append (map cons lab* binding*) r)
                           (append (map cons lab* binding*) mr))))))))

  (define core-macro-transformer
    (lambda (name)
      (case name
        ((syntax-parameterize)    syntax-parameterize-transformer) ; QUASISCHEME
        ((quote)                  quote-transformer)
        ((lambda)                 lambda-transformer)
        ((case-lambda)            case-lambda-transformer)
        ((let-values)             let-values-transformer)
        ((letrec)                 letrec-transformer)
        ((letrec*)                letrec*-transformer)
        ((case)                   case-transformer)
        ((if)                     if-transformer)
        ((when)                   when-transformer)
        ((unless)                 unless-transformer)
        ((parameterize)           parameterize-transformer)
        ((foreign-call)           foreign-call-transformer)
        ((syntax-case)            syntax-case-transformer)
        ((syntax)                 syntax-transformer)
        ((type-descriptor)        type-descriptor-transformer)
        ((record-type-descriptor) record-type-descriptor-transformer)
        ((record-constructor-descriptor) record-constructor-descriptor-transformer)
        (else (error 'macro-transformer "cannot find transformer" name)))))
  
  (define file-options-macro
    (lambda (x)
      (syntax-match x ()
        ((_ opt* ...)
         (and (for-all id? opt*) (file-options-spec (map id->sym opt*)))
         (bless `((enum-set-constructor
                     ;; QUASISCHEME: and Chez's (compat.ss, file-options-spec)
                     (make-enumeration '(no-create no-fail no-truncate append compressed exclusive replace)))
                   '(,@(file-options-spec (map id->sym opt*)))))))))

  (define symbol-macro
    (lambda (x set)
      (syntax-match x ()
        ((_ name)
         (and (id? name) (memq (id->sym name) set))
         (bless `(quote ,name))))))

  (define macro-transformer
    (lambda (x)
      (cond
        ((procedure? x) x)
        ((symbol? x)
         (case x
           ((define-record-type)    define-record-type-macro)
           ((define-struct)         define-struct-macro)
           ((include)               include-macro)
           ((cond)                  cond-macro)
           ((let)                   let-macro)
           ((do)                    do-macro)
           ((or)                    or-macro)
           ((and)                   and-macro)
           ((let*-values)                  let*-values-macro)
        ((let*)                  let*-macro)
           ((syntax-rules)          syntax-rules-macro)
           ((quasiquote)            quasiquote-macro)
           ((quasisyntax)           quasisyntax-macro)
           ((with-syntax)           with-syntax-macro)
           ((identifier-syntax)     identifier-syntax-macro)
           ((time)                  time-macro)
           ((delay)                 delay-macro)
           ((assert)                assert-macro)
           ((endianness)            endianness-macro)
           ((guard)                 guard-macro)
           ((define-enumeration)    define-enumeration-macro)
           ((trace-lambda)          trace-lambda-macro)
           ((trace-define)          trace-define-macro)
           ((define-condition-type) define-condition-type-macro)
           ((eol-style)
            (lambda (x) 
              (symbol-macro x '(none lf cr crlf nel crnel ls))))
           ((error-handling-mode)         
            (lambda (x) 
              (symbol-macro x '(ignore raise replace))))
           ((buffer-mode)         
            (lambda (x) 
              (symbol-macro x '(none line block))))
           ((file-options)     file-options-macro)
           ((... => _ else unquote unquote-splicing
             unsyntax unsyntax-splicing 
             fields mutable immutable parent protocol
             sealed opaque nongenerative parent-rtd)
            incorrect-usage-macro)
           (else (error 'macro-transformer "invalid macro" x))))
        (else (error 'core-macro-transformer "invalid macro" x)))))
  
  (define (local-macro-transformer x)
    (car x))

  ;;; chi procedures
  ;;; QUASISCHEME: a transformer may return a procedure, which is
  ;;; called with a lookup procedure for identifier properties, and
  ;;; returns the output (SRFI 213).
  ;;; R is the expansion environment, which the lookup procedure
  ;;; consults for a local compile-time value, (r id).
  (define (call-transformer transformer e r)
    (let ((s (transformer (add-mark anti-mark e))))
      (add-mark (gen-mark)
        (if (procedure? s)
            (s (case-lambda
                 ((id) (property-lookup id r))
                 ((id key) (property-lookup id key r))))
            s))))

  (define chi-macro
    (lambda (p e r)
      (call-transformer (macro-transformer p) e r)))
  
  (define chi-local-macro
    (lambda (p e r)
      (call-transformer (local-macro-transformer p) e r)))
  
  (define (chi-global-macro p e r)
    ;;; FIXME: does not handle macro!?
    (let ((lib (car p))
          (loc (cdr p)))
      (visit-library lib)
      (let ((x (symbol-value loc)))
        (let ((transformer
               (cond
                 ((procedure? x) x)
                 ;; QUASISCHEME: a library's variable transformer
                 ((and (pair? x) (eq? (car x) 'macro!) (procedure? (cdr x))) (cdr x))
                 ;; and a compile-time value isn't syntax to expand
                 ((and (pair? x) (eq? (car x) '$ctv)) (stx-error e "invalid syntax"))
                 (else (error 'chi-global-macro "not a procedure")))))
          (call-transformer transformer e r)))))
  
  (define chi-expr*
    (lambda (e* r mr)
      ;;; expand left to right
      (cond
        ((null? e*) '())
        (else
         (let ((e (chi-expr (car e*) r mr)))
           (cons e (chi-expr* (cdr e*) r mr)))))))

  (define chi-application
    (lambda (e r mr)
      (syntax-match e  ()
        ((rator rands ...)
         (let ((rator (chi-expr rator r mr)))
           (build-application no-source
             rator
             (chi-expr* rands r mr)))))))

  (define chi-expr
    (lambda (e r mr)
      (let-values (((type value kwd) (syntax-type e r)))
        (case type
          ((core-macro)
           (let ((transformer (core-macro-transformer value)))
             (transformer e r mr)))
          ((global)
           (let* ((lib (car value))
                  (loc (cdr value)))
             ((inv-collector) lib)
             (build-global-reference no-source loc)))
          ((core-prim)
           (let ((name value))
             (build-primref no-source name)))
          ((call) (chi-application e r mr))
          ((lexical)
           (let ((lex value))
             (build-lexical-reference no-source lex)))
          ((global-macro global-macro!)
           (chi-expr (chi-global-macro value e r) r mr))
          ((local-macro local-macro!) (chi-expr (chi-local-macro value e r) r mr))
          ((macro macro!) (chi-expr (chi-macro value e r) r mr))
          ((constant)
           (let ((datum value))
             (build-data no-source datum)))
          ((set!) (chi-set! e r mr))
          ((begin)
           (syntax-match e ()
             ((_ x x* ...)
              (build-sequence no-source
                (chi-expr* (cons x x*) r mr)))))
          ((let-syntax letrec-syntax)
           (syntax-match e ()
             ((_ ((xlhs* xrhs*) ...) xbody xbody* ...)
              (unless (valid-bound-ids? xlhs*)
                (stx-error e "invalid identifiers"))
              (let* ((xlab* (map gen-label xlhs*))
                     (xrib (make-full-rib xlhs* xlab*))
                     (xb* (map (lambda (x)
                                (make-eval-transformer
                                  (expand-transformer
                                    (if (eq? type 'let-syntax) x (add-subst xrib x))
                                    mr)))
                              xrhs*)))
                (build-sequence no-source
                  (chi-expr*
                    (map (lambda (x) (add-subst xrib x)) (cons xbody xbody*))
                    (append (map cons xlab* xb*) r)
                    (append (map cons xlab* xb*) mr)))))))
          ((displaced-lexical)
           (stx-error e "identifier out of context"))
          ((syntax) (stx-error e "reference to pattern variable outside a syntax form"))
          ((define define-syntax module import)
           (stx-error e "invalid expression"))
          (else
           ;(error 'chi-expr "invalid type " type (strip e '()))
           (stx-error e "invalid expression"))))))

  (define chi-set!
    (lambda (e r mr)
      (syntax-match e ()
        ((_ x v) (id? x)
         (let-values (((type value kwd) (syntax-type x r)))
           (case type
             ((lexical)
              ;; QUASISCHEME: assigning an exported variable updates
              ;; its location too (see library-body-expander).
              (let ((exported (assq value (library-export-locs))))
                (if exported
                    (build-sequence no-source
                      (list (build-lexical-assignment no-source value (chi-expr v r mr))
                            (build-global-assignment no-source (cdr exported)
                              (build-lexical-reference no-source value))))
                    (build-lexical-assignment no-source
                      value
                      (chi-expr v r mr)))))
             ;; QUASISCHEME: a global of the REPL's own interaction
             ;; library is assignable (as GEN-GLOBAL-VAR-BINDING already
             ;; allows for DEFINE); only imported ones aren't.
             ((global)
              (if (eq? (car value) (interaction-library))
                  (build-global-assignment no-source (cdr value) (chi-expr v r mr))
                  (stx-error e "cannot modify imported identifier in")))
             ((core-prim)
              (stx-error e "cannot modify imported identifier in"))
             ((global-macro!)
              (chi-expr (chi-global-macro value e r) r mr))
             ((local-macro!)
              (chi-expr (chi-local-macro value e r) r mr))
             (else (stx-error e))))))))
  
  (define chi-lambda-clause
    (lambda (fmls body* r mr)
      (syntax-match fmls ()
        ((x* ...)
         (if (valid-bound-ids? x*)
             (let ((lex* (map gen-lexical x*))
                   (lab* (map gen-label x*)))
               (values
                 lex*
                 (chi-internal
                   (add-subst (make-full-rib x* lab*) body*)
                   (add-lexicals lab* lex* r)
                   mr)))
             (stx-error fmls "invalid fmls")))
        ((x* ... . x)
         (if (valid-bound-ids? (cons x x*))
             (let ((lex* (map gen-lexical x*)) (lab* (map gen-label x*))
                   (lex (gen-lexical x)) (lab (gen-label x)))
               (values
                 (append lex* lex)
                 (chi-internal
                   (add-subst
                     (make-full-rib (cons x x*) (cons lab lab*))
                     body*)
                   (add-lexicals (cons lab lab*) (cons lex lex*) r)
                   mr)))
             (stx-error fmls "invalid fmls")))
        (_ (stx-error fmls "invalid fmls")))))
  
  (define chi-lambda-clause*
    (lambda (fmls* body** r mr)
      (cond
        ((null? fmls*) (values '() '()))
        (else
         (let-values (((a b)
                       (chi-lambda-clause (car fmls*) (car body**) r mr)))
           (let-values (((a* b*)
                         (chi-lambda-clause* (cdr fmls*) (cdr body**) r mr)))
             (values (cons a a*) (cons b b*))))))))

  (define chi-rhs
    (lambda (rhs r mr)
      (case (car rhs)
        ((defun)
         (let ((x (cdr rhs)))
           (let ((fmls (car x)) (body* (cdr x)))
             (let-values (((fmls body)
                           (chi-lambda-clause fmls body* r mr)))
               (build-lambda no-source fmls body)))))
        ((expr)
         (let ((expr (cdr rhs)))
           (chi-expr expr r mr)))
        ((top-expr)
         (let ((expr (cdr rhs)))
           (build-sequence no-source
             (list (chi-expr expr r mr)
                   (build-void)))))
        (else (error 'chi-rhs "invalid rhs" rhs)))))

  (define chi-rhs*
    (lambda (rhs* r mr)
      (let f ((ls rhs*))
        (cond ;;; chi-rhs in order
          ((null? ls) '())
          (else
           (let ((a (chi-rhs (car ls) r mr)))
             (cons a (f (cdr ls)))))))))

  (define find-bound=?
    (lambda (x lhs* rhs*)
      (cond
        ((null? lhs*) #f)
        ((bound-id=? x (car lhs*)) (car rhs*))
        (else (find-bound=? x (cdr lhs*) (cdr rhs*))))))

  (define (find-dups ls)
    (let f ((ls ls) (dups '()))
      (cond
        ((null? ls) dups)
        ((find-bound=? (car ls) (cdr ls) (cdr ls)) =>
         (lambda (x) (f (cdr ls) (cons (list (car ls) x) dups))))
        (else (f (cdr ls) dups)))))
  
  (define chi-internal
    (lambda (e* r mr)
      (let ((rib (make-empty-rib)))
        (let-values (((e* r mr lex* rhs* mod** kwd*)
                      (chi-body* (map (lambda (x) (add-subst rib x))
                                      (syntax->list e*))
                         r mr '() '() '() '() rib #f)))
           (when (null? e*)
             (stx-error e* "no expression in body"))
           ;; QUASISCHEME: SRFI 251: definitions after the first
           ;; expression begin a body of their own, in the scope of
           ;; this one's definitions -- unless (mixed-bodies) is #f, as
           ;; at Chez's top level, which has them expanded as
           ;; expressions (and so rejected).
           (let-values (((e* rest) (if (mixed-bodies)
                                       (split-commands e* r rib)
                                       (values e* '()))))
             (let ((rhs* (chi-rhs* rhs* r mr))
                   (init* (chi-expr* (append (apply append (reverse mod**)) e*) r mr)))
               (build-letrec* no-source
                  (reverse lex*) (reverse rhs*)
                  (build-sequence no-source
                    (if (null? rest)
                        init*
                        (append init* (list (chi-internal rest r mr))))))))))))

  (define mixed-bodies (make-parameter #t))

  ;;; QUASISCHEME: E*, a body's forms from its first expression on, as
  ;;; the expressions before any definition and the forms from that
  ;;; definition on.  Macro uses are expanded to tell (in RIB, as
  ;;; chi-body* expands them), and begins spliced.
  (define split-commands
    (lambda (e* r rib)
      (let loop ((e* e*) (cmd* '()))
        (if (null? e*)
            (values (reverse cmd*) '())
            (let ((e (car e*)))
              (let-values (((type value kwd) (syntax-type e r)))
                (case type
                  ((define define-syntax module import alias define-property
                    let-syntax letrec-syntax)
                   (if (null? cmd*)
                       (values '() e*)
                       (values (reverse cmd*) e*)))
                  ((begin)
                   (syntax-match e ()
                     ((_ x* ...) (loop (append x* (cdr e*)) cmd*))))
                  ((global-macro global-macro!)
                   (loop (cons (add-subst rib (chi-global-macro value e r)) (cdr e*)) cmd*))
                  ((local-macro local-macro!)
                   (loop (cons (add-subst rib (chi-local-macro value e r)) (cdr e*)) cmd*))
                  ((macro macro!)
                   (loop (cons (add-subst rib (chi-macro value e r)) (cdr e*)) cmd*))
                  (else (loop (cdr e*) (cons e cmd*))))))))))

  ;;; QUASISCHEME: Chez's (id indirect-id ...) in an export list
  ;;; exports id and the identifiers its expansions may refer to: here
  ;;; they're all simply exported, once each (several may name the
  ;;; same indirect identifier).
  (define (flatten-module-exports e export*)
    (let f ((ls export*) (acc '()))
      (cond
        ((null? ls) (reverse acc))
        ((id? (car ls))
         (f (cdr ls)
            (if (exists (lambda (x) (bound-id=? x (car ls))) acc) acc (cons (car ls) acc))))
        (else
         (let ((x (syntax->list (car ls))))
           (unless (and x (pair? x)) (stx-error e "module exports must be identifiers"))
           (f (cdr ls) (reverse (f x acc))))))))

  (define parse-module
    (lambda (e)
      (syntax-match e ()
        ((_ (export* ...) b* ...)
         (values #f (flatten-module-exports e export*) b*))
        ((_ name (export* ...) b* ...)
         (begin
           (unless (id? name)
             (stx-error e "module name must be an identifier"))
           (values name (flatten-module-exports e export*) b*))))))

  (define chi-internal-module
    (lambda (e r mr lex* rhs* mod** kwd*)
      (let-values (((name exp-id* e*) (parse-module e)))
        (let* ((rib (make-empty-rib))
               (e* (map (lambda (x) (add-subst rib x)) (syntax->list e*))))
          (let-values (((e* r mr lex* rhs* mod** kwd*)
                        (chi-body* e* r mr lex* rhs* mod** kwd* rib #f)))
              (let ((exp-lab*
                     (map (lambda (x)
                             (or (id->label 
                                   (mkstx (id->sym x) (stx-mark* x)
                                     (list rib)))
                                 (stx-error x "cannot find module export")))
                          exp-id*))
                    (mod** (cons e* mod**)))
                (if (not name) ;;; explicit export
                    (values lex* rhs* exp-id* exp-lab* r mr mod** kwd*)
                    (let ((lab (gen-label 'module))
                          (iface (cons exp-id* exp-lab*)))
                      (values lex* rhs*
                              (list name) ;;; FIXME: module cannot
                              (list lab)  ;;;  export itself yet
                              (cons (cons lab (cons '$module iface)) r)
                              (cons (cons lab (cons '$module iface)) mr)
                              mod** kwd*)))))))))

  ;;; QUASISCHEME: Chez's (meta define id expr) and (meta define (id
  ;;; . formals) body ...) -- meta and then the definition -- in a body: ID is bound for the expander only.
  ;;; EXPR is expanded in the meta environment and evaluated now, into a
  ;;; fresh global, which ID names as a lexical in both environments --
  ;;; so transformer code (and, being permissive, run-time code) refers
  ;;; to that global.  BIND! adds ID to the body's rib.
  (define (chi-meta-definition e r mr bind!)
    (syntax-match e ()
      ((_ . def)
       (let-values (((type value kwd) (syntax-type def r)))
         (unless (eq? type 'define)
           (stx-error e "meta supports only define"))
         (let-values (((id rhs) (parse-define def)))
           (let ((expr (if (eq? (car rhs) 'defun)
                           (bless `(lambda ,(cadr rhs) ,@(cddr rhs)))
                           (cdr rhs)))
                 (loc (gen-global (id->sym id)))
                 (lab (gen-label id)))
             (bind! id lab)
             (let ((r (add-lexical lab loc r))
                   (mr (add-lexical lab loc mr)))
               (let* ((expanded (expand-transformer expr mr))
                      (value (eval-core (expanded->core expanded))))
                 (set-symbol-value! loc value)
                 (note-meta-definition! loc value expanded))
               (values r mr))))))
      (_ (stx-error e "malformed meta"))))

  ;;; QUASISCHEME: the meta definitions made while a library is expanded,
  ;;; as (loc value . expanded-expr), latest first: its visit code makes
  ;;; them again before its macros, which may refer to them, so that a
  ;;; library that has them can be compiled into the cache too.  A
  ;;; property's value is one, and what it's the property of is recorded
  ;;; beside it (library-properties).
  (define library-meta-definitions (make-parameter #f))
  (define (note-property! new old key loc)
    (let ((box (library-properties)))
      (when box
        (vector-set! box 0 (cons (list new old key loc) (vector-ref box 0))))))
  (define (note-meta-definition! loc value expanded)
    (let ((box (library-meta-definitions)))
      (when box
        (vector-set! box 0 (cons (cons* loc value expanded) (vector-ref box 0))))))

  (define chi-body*
    (lambda (e* r mr lex* rhs* mod** kwd* rib top?)
      (cond
        ((null? e*) (values e* r mr lex* rhs* mod** kwd*))
        (else
         (let ((e (car e*)))
           (let-values (((type value kwd) (syntax-type e r)))
             (let ((kwd* (if (id? kwd) (cons kwd kwd*) kwd*)))
               (case type
                 ((define)
                  (let-values (((id rhs) (parse-define e)))
                    (when (bound-id-member? id kwd*)
                      (stx-error e "cannot redefine keyword"))
                    (let ((lex (gen-lexical id))
                          (lab (gen-label id)))
                      (extend-rib! rib id lab)
                      (chi-body* (cdr e*)
                         (add-lexical lab lex r) mr
                         (cons lex lex*) (cons rhs rhs*)
                         mod** kwd* rib top?))))
                 ((define-syntax)
                  (let-values (((id rhs) (parse-define-syntax e)))
                    (when (bound-id-member? id kwd*)
                      (stx-error e "cannot redefine keyword"))
                    (let ((lab (gen-label id))
                          (expanded-rhs (expand-transformer rhs mr)))
                        (extend-rib! rib id lab)
                        (let ((b (make-eval-transformer expanded-rhs)))
                          (chi-body* (cdr e*)
                             (cons (cons lab b) r) (cons (cons lab b) mr)
                             lex* rhs* mod** kwd* rib top?)))))
                 ((let-syntax letrec-syntax)
                  (syntax-match e ()
                    ((_ ((xlhs* xrhs*) ...) xbody* ...)
                     (unless (valid-bound-ids? xlhs*)
                       (stx-error e "invalid identifiers"))
                     (let* ((xlab* (map gen-label xlhs*))
                            (xrib (make-full-rib xlhs* xlab*))
                            (xb* (map (lambda (x)
                                       (make-eval-transformer
                                         (expand-transformer
                                           (if (eq? type 'let-syntax) x (add-subst xrib x))
                                           mr)))
                                     xrhs*)))
                       ;; QUASISCHEME: was: splice the body forms, wrapped
                       ;; in xrib, into this body and go on with RIB.  But
                       ;; a macro's output gets RIB prepended (see the
                       ;; macro cases below), so identifiers from the
                       ;; macro's *input* then met RIB before XRIB, and an
                       ;; imported binding in a library's top rib (define,
                       ;; say) shadowed the let-syntax one.  So the body is
                       ;; processed with its own rib, searched first, whose
                       ;; definitions are then copied into RIB: spliced, as
                       ;; R6RS 11.18 requires, but with the right scoping.
                       (let ((irib (make-empty-rib)))
                         (let-values (((e2* r mr lex* rhs* mod** kwd*)
                                       (chi-body*
                                         (map (lambda (x) (add-subst irib (add-subst xrib x)))
                                              xbody*)
                                         (append (map cons xlab* xb*) r)
                                         (append (map cons xlab* xb*) mr)
                                         lex* rhs* mod** kwd* irib top?)))
                           (for-each
                             (lambda (sym mark* label)
                               ;; QUASISCHEME: a property's label
                               ;; replaces the identifier's (SRFI 213)
                               (if (hashtable-ref property-table label #f)
                                   (rib-rebind! rib (make-stx sym mark* '()) label)
                                   (extend-rib! rib (make-stx sym mark* '()) label)))
                             (reverse (rib-sym* irib))
                             (reverse (rib-mark** irib))
                             (reverse (rib-label* irib)))
                           (if (null? e2*)
                               (chi-body* (cdr e*) r mr lex* rhs* mod** kwd* rib top?)
                               (values (append e2* (cdr e*))
                                       r mr lex* rhs* mod** kwd*))))))))
                 ((begin)
                  (syntax-match e ()
                    ((_ x* ...)
                     (chi-body* (append x* (cdr e*))
                        r mr lex* rhs* mod** kwd* rib top?))))
                 ;; QUASISCHEME: Chez's (meta define ...): see
                 ;; chi-meta-definition.
                 ((meta)
                  (let-values (((r mr) (chi-meta-definition e r mr
                                         (lambda (id lab) (extend-rib! rib id lab)))))
                    (chi-body* (cdr e*) r mr lex* rhs* mod** kwd* rib top?)))
                 ((library)
                  (stx-error e "a library form is allowed only at top level"))
                 ;; QUASISCHEME: (alias new old), SRFI 212: NEW is bound
                 ;; to OLD's binding (an unbound OLD's too).  OLD can't
                 ;; then be defined in this body, like a keyword used.
                 ((alias)
                  (syntax-match e ()
                    ((_ new old) (and (id? new) (id? old))
                     (begin
                       (when (bound-id-member? new kwd*)
                         (stx-error e "cannot redefine keyword"))
                       (extend-rib! rib new (or (base-label (id->label old)) (gen-label old)))
                       (chi-body* (cdr e*) r mr lex* rhs* mod** (cons old (cons new kwd*))
                                  rib top?)))))
                 ;; QUASISCHEME: (define-property id key expr), SRFI 213:
                 ;; ID gets a new label, bound as its old one is, with
                 ;; the property; EXPR is evaluated now, as a
                 ;; transformer is.
                 ((define-property)
                  (syntax-match e ()
                    ((_ id key expr) (and (id? id) (id? key))
                     (let ((old (id->label id)) (key-label (property-key key)))
                       (unless old (stx-error id "unbound identifier"))
                       (let* ((b (label->binding old r))
                              (expanded (expand-transformer expr mr))
                              (value (eval-core (expanded->core expanded)))
                              (loc (gen-global 'property))
                              (new (gen-label id)))
                         (hashtable-set! property-table new
                           (cons old (list (cons key-label value))))
                         (set-symbol-value! loc value)
                         (note-meta-definition! loc value expanded)
                         (note-property! new old key-label loc)
                         (rib-rebind! rib id new)
                         (chi-body* (cdr e*) (cons (cons new b) r) (cons (cons new b) mr)
                                    lex* rhs* mod** kwd* rib top?))))))
                 ((global-macro global-macro!)
                  (chi-body*
                     (cons (add-subst rib (chi-global-macro value e r)) (cdr e*))
                     r mr lex* rhs* mod** kwd* rib top?))
                 ((local-macro local-macro!)
                  (chi-body*
                     (cons (add-subst rib (chi-local-macro value e r)) (cdr e*))
                     r mr lex* rhs* mod** kwd* rib top?))
                 ((macro macro!)
                  (chi-body*
                     (cons (add-subst rib (chi-macro value e r)) (cdr e*))
                     r mr lex* rhs* mod** kwd* rib top?))
                 ((module)
                  (let-values (((lex* rhs* m-exp-id* m-exp-lab* r mr mod** kwd*)
                                (chi-internal-module e r mr lex* rhs* mod** kwd*)))
                    (for-each
                      (lambda (id lab) (extend-rib! rib id lab))
                      m-exp-id* m-exp-lab*)
                    (chi-body* (cdr e*) r mr lex* rhs* mod** kwd* rib top?)))
                 ((import)
                  (let ()
                    (define (module-import e r)
                      (syntax-match e ()
                        ((_ id) (id? id)
                         (let-values (((type value kwd) (syntax-type id r)))
                           (case type
                             (($module)
                              (let ((iface value))
                                (let ((id* (car iface)) (lab* (cdr iface)))
                                  (values id* lab*))))
                             (else (stx-error e "invalid import")))))))
                    ;; QUASISCHEME: as in Chez, a body's import may name
                    ;; libraries too, (import (only (foo) bar)): their
                    ;; names are bound in the body, in the context of the
                    ;; import keyword
                    (define (module-name? x)
                      (and (id? x)
                           (let-values (((type value kwd) (syntax-type x r)))
                             (eq? type '$module))))
                    (syntax-match e ()
                      ((kwd spec* ...)
                       (for-each
                         (lambda (spec)
                           (if (module-name? spec)
                               (let-values (((id* lab*) (module-import (list kwd spec) r)))
                                 (for-each
                                   (lambda (id lab) (extend-rib! rib id lab))
                                   id* lab*))
                               (let-values (((subst lib*)
                                             (parse-import-spec*
                                               (list (let ((d (stx->datum spec)))
                                                       ;; a top-level module, as scheme is
                                                       (cond ((and (symbol? d) (assq d (top-level-modules))) => cdr)
                                                             (else d)))))))
                                 (for-each
                                   (lambda (x) (extend-rib! rib (datum->stx kwd (car x)) (cdr x)))
                                   subst)
                                 (for-each (lambda (lib) ((inv-collector) lib) ((vis-collector) lib)) lib*))))
                         spec*))))
                  (chi-body* (cdr e*) r mr lex* rhs* mod** kwd* rib top?))
                 (else
                  (if top?
                      (chi-body* (cdr e*) r mr
                          (cons (gen-lexical 'dummy) lex*)
                          (cons (cons 'top-expr e) rhs*)
                          mod** kwd* rib top?)
                      (values e* r mr lex* rhs* mod** kwd*)))))))))))

  (define set-global-macro-binding!
    (lambda (sym loc b)
      (extend-library-subst! (interaction-library) sym loc)
      (extend-library-env! (interaction-library) loc b)))
  
  (define gen-global-macro-binding
    (lambda (id ctxt) (gen-global-var-binding id ctxt)))
  
  (define gen-global-var-binding
    (lambda (id ctxt)
      (let ((label (id->label id)))
        (let ((b (imported-label->binding label)))
          (case (binding-type b)
            ((global)
             (let ((x (binding-value b)))
               (let ((lib (car x)) (loc (cdr x)))
                 (cond
                   ((eq? lib (interaction-library))
                    loc)
                   (else (shadow-at-top-level id ctxt))))))
            (else (shadow-at-top-level id ctxt)))))))

  ;;; QUASISCHEME: at the REPL, defining an imported name makes a new
  ;;; binding in the interaction library that shadows the import, as
  ;;; R7RS REPLs do (it was "cannot modify imported binding").
  (define (shadow-at-top-level id ctxt)
    (let ((lib (interaction-library)))
      (unless lib (stx-error ctxt "cannot modify imported binding"))
      (let* ((sym (id->sym id))
             (label (gen-label sym))
             (loc (gen-top-global sym lib)))
        (extend-library-subst! lib sym label)
        (extend-library-env! lib label (cons 'global (cons lib loc)))
        loc)))
  
  (define chi-top-set!
    (lambda (e r mr)
      (syntax-match e ()
        ((_ id rhs) (id? id)
         (let ((loc (gen-global-var-binding id e)))
           (let ((rhs (chi-expr rhs r mr)))
             (values loc rhs)))))))
  
  (define chi-top*
    ;; QUASISCHEME: R and MR hold the macros of let-syntax forms around E*
    (lambda (e* init* r mr)
      (cond
        ((null? e*) init*)
        (else
         (let ((e (car e*)))
           (let-values (((type value kwd) (syntax-type e r)))
             (case type
               ((define)
                (let-values (((id rhs) (parse-define e)))
                  (let ((loc (gen-global-var-binding id e)))
                    (let ((rhs (chi-rhs rhs r mr)))
                      (chi-top* (cdr e*) (cons (cons loc rhs) init*) r mr)))))
               ((set!)
                (let-values (((loc rhs) (chi-top-set! e r mr)))
                  (chi-top* (cdr e*) (cons (cons loc rhs) init*) r mr)))
               ((define-syntax)
                (let-values (((id rhs) (parse-define-syntax e)))
                  (let ((loc (gen-global-macro-binding id e)))
                    (let ((expanded-rhs (expand-transformer rhs mr)))
                      (let ((b (make-eval-transformer expanded-rhs)))
                        (set-global-macro-binding! (id->sym id) loc b)
                        (chi-top* (cdr e*) init* r mr))))))
               ;; QUASISCHEME: was "not supported yet at top level".  The
               ;; body is spliced (R6RS 11.18), its definitions global
               ((let-syntax letrec-syntax)
                (syntax-match e ()
                  ((_ ((xlhs* xrhs*) ...) xbody* ...)
                   (begin
                     (unless (valid-bound-ids? xlhs*)
                       (stx-error e "invalid identifiers"))
                     (let* ((xlab* (map gen-label xlhs*))
                            (xrib (make-full-rib xlhs* xlab*))
                            (xb* (map (lambda (x)
                                       (make-eval-transformer
                                         (expand-transformer
                                           (if (eq? type 'let-syntax) x (add-subst xrib x))
                                           mr)))
                                     xrhs*))
                            (xr (map cons xlab* xb*)))
                       (chi-top* (cdr e*)
                         (chi-top* (map (lambda (x) (add-subst xrib x)) xbody*)
                                   init* (append xr r) (append xr mr))
                         r mr))))))
               ((begin)
                (syntax-match e ()
                  ((_ x* ...)
                   (chi-top* (append x* (cdr e*)) init* r mr))))
               ;; QUASISCHEME: (import <import set> ...) at the REPL adds
               ;; the bindings to the interaction library, shadowing
               ;; earlier ones (R7RS 5.2).  (The original only had the
               ;; module system's (import <module-id>) here.)
               ((import)
                (syntax-match e ()
                  ((_ imp* ...)
                   (begin
                     (import-at-top-level
                       (map (lambda (spec)
                              (cond
                                ((and (symbol? spec) (assq spec (top-level-modules))) => cdr)
                                (else spec)))
                            (stx->datum imp*)))
                     (chi-top* (cdr e*) init* r mr)))))
               ;; QUASISCHEME: (define-property id key expr) at top level:
               ;; ID's name in the interaction library gets a new label,
               ;; bound as the old one is, with the property
               ((define-property)
                (syntax-match e ()
                  ((_ id key expr) (and (id? id) (id? key))
                   (let ((old (id->label id)) (key-label (property-key key))
                         (lib (interaction-library)))
                     (unless old (stx-error id "unbound identifier"))
                     (unless lib (stx-error e "invalid context for definition"))
                     (let ((b (label->binding old '()))
                           (value (eval-core (expanded->core (expand-transformer expr mr))))
                           (new (gen-label id)))
                       (hashtable-set! property-table new
                         (cons old (list (cons key-label value))))
                       (extend-library-subst! lib (id->sym id) new)
                       (extend-library-env! lib new b)
                       (chi-top* (cdr e*) init* r mr))))))
               ;; QUASISCHEME: Chez's (alias new old) at top level: NEW's
               ;; name in the interaction library is OLD's label
               ((alias)
                (syntax-match e ()
                  ((_ new old) (and (id? new) (id? old))
                   (let ((label (id->label old)) (lib (interaction-library)))
                     (unless (and label lib) (stx-error e "invalid alias"))
                     (extend-library-subst! lib (id->sym new) label)
                     (chi-top* (cdr e*) init* r mr)))))
               ;; QUASISCHEME: Chez's module at top level (chi-top-module)
               ((module)
                (chi-top-module e)
                (chi-top* (cdr e*) init* r mr))
               ;; QUASISCHEME: Chez's library as a top-level form, so
               ;; that a macro can produce one (top-level-library-expander)
               ((library)
                (top-level-library-expander e)
                (chi-top* (cdr e*) init* r mr))
               ;; QUASISCHEME: Chez's (meta define id expr) at top level:
               ;; evaluated now, and an ordinary global besides
               ((meta)
                (syntax-match e ()
                  ((_ . def)
                   (let-values (((id rhs) (parse-define def)))
                     (let ((loc (gen-global-var-binding id e)))
                       (set-symbol-value! loc
                         (eval-core (expanded->core (chi-rhs rhs r mr))))
                       (chi-top* (cdr e*) init* r mr))))))
               ((global-macro global-macro!)
                (chi-top* (cons (chi-global-macro value e r) (cdr e*)) init* r mr))
               ((local-macro local-macro!)
                (chi-top* (cons (chi-local-macro value e r) (cdr e*)) init* r mr))
               ((macro macro!)
                (chi-top* (cons (chi-macro value e r) (cdr e*)) init* r mr))
               (else
                (chi-top* (cdr e*)
                   (cons (cons #f (chi-expr e r mr))
                      init*)
                   r mr)))))))))
  
;;; QUASISCHEME: the bindings of import specs IMP* added to the
  ;;; interaction library, shadowing earlier ones.
  ;;; Where two of the specs bind one name differently, the first's binding
  ;;; is kept, as in Chez.
  (define (import-at-top-level imp*)
    (for-each
      (lambda (imp)
        (let-values (((subst lib*) (parse-import-spec* (list imp))))
          (for-each
            (lambda (x)
              (extend-library-subst! (interaction-library) (car x) (cdr x)))
            (reverse subst))
          (for-each (lambda (lib) ((inv-collector) lib) ((vis-collector) lib))
            (reverse lib*))))
      (reverse imp*)))

  ;;; QUASISCHEME: Chez's top-level modules, by name: (name . library
  ;;; name), for (import name).
  ;; QUASISCHEME: Chez's scheme module, all of (scheme) (src/chez/chez.lisp)
  (define top-level-modules (make-parameter '((scheme scheme))))

  ;;; QUASISCHEME: Chez's (module name (export ...) body ...) at top
  ;;; level, expanded as a library of its own that imports what the top
  ;;; level has (a library made of the interaction library's bindings
  ;;; and the source library's).  Without a name, its
  ;;; exports are imported here at once; with one, (import name) does that.
  (define (chi-top-module e)
    (let-values (((name exp-id* b*) (parse-module e)))
      (let* ((lib-name (list 'quasischeme 'module
                             (string->symbol (symbol->string (gensym 'module)))))
             (top-subst (library-subst (interaction-library)))
             (source (interaction-source-name))
             (source-subst (if (library-exists? source)
                               (library-subst (find-library-by-name source))
                               '()))
             (top-name (list 'quasischeme 'module
                             (string->symbol (symbol->string (gensym 'top)))))
             ;; the top level's bindings, the latest of each name
             (subst (let ((seen (make-eq-hashtable)))
                      (let f ((ls (append top-subst source-subst)) (acc '()))
                        (cond
                          ((null? ls) acc)
                          ((hashtable-ref seen (caar ls) #f) (f (cdr ls) acc))
                          (else
                           (hashtable-set! seen (caar ls) #t)
                           (f (cdr ls) (cons (car ls) acc)))))))
             (imp* (list top-name)))
        (install-library (gensym) top-name '() '() '() '() subst '()
          (lambda () (if #f #f)) (lambda () (if #f #f)) #f)
        (library-expander-with
          (lambda ()
            (parameterize ((expanding-top-module #t))
              (core-library-expander-parts lib-name (map id->sym exp-id*) imp*
                ;; an export a macro introduced is exported by its name,
                ;; which this aliases to it (the top level goes by names)
                (append b*
                  (let f ((ids exp-id*))
                    (cond
                      ((null? ids) '())
                      ((same-marks? (stx-mark* (car ids)) top-mark*) (f (cdr ids)))
                      (else (cons (list (mkstx 'alias top-mark* '())
                                        (mkstx (id->sym (car ids)) top-mark* '())
                                        (car ids))
                                  (f (cdr ids)))))))
                #t))))
        (if name
            (top-level-modules (cons (cons (id->sym name) lib-name) (top-level-modules)))
            (import-at-top-level (list lib-name))))))

  (define (expand-transformer expr r)
    (let ((rtc (make-collector)))
      (let ((expanded-rhs
             (parameterize ((inv-collector rtc)
                            (vis-collector (lambda (x) (values))))
                 (chi-expr expr r r))))
        (for-each
          (let ((mark-visit (vis-collector)))
            (lambda (x)
              (invoke-library x)
              (mark-visit x)))
          (rtc))
        expanded-rhs)))

  (define (parse-exports exp*)
    (let f ((exp* exp*) (int* '()) (ext* '()))
      (cond
        ((null? exp*)
         ;;; QUASISCHEME: an identifier exported twice, under one name, is
         ;;; exported once, as in Chez.
         (let g ((int* int*) (ext* ext*) (once? #f))
           (let ((id* (map (lambda (x) (mkstx x top-mark* '())) ext*)))
             (cond
               ((valid-bound-ids? id*) (values int* ext*))
               (once? (error 'expander "invalid exports" (find-dups id*)))
               (else
                (let h ((i* int*) (e* ext*) (int* '()) (ext* '()))
                  (cond
                    ((null? i*) (g (reverse int*) (reverse ext*) #t))
                    ((let ((p (memq (car e*) (cdr e*))))
                       (and p
                            (eq? (car i*)
                                 (list-ref i* (- (length e*) (length p))))))
                     (h (cdr i*) (cdr e*) int* ext*))
                    (else
                     (h (cdr i*) (cdr e*) (cons (car i*) int*)
                        (cons (car e*) ext*))))))))))
        (else
         (syntax-match (car exp*) ()
           ((rename (i* e*) ...)
            (begin
              (unless (and (eq? rename 'rename) (for-all symbol? i*)
                           (for-all symbol? e*))
                (error 'expander "invalid export specifier" (car exp*)))
              (f (cdr exp*) (append i* int*) (append e* ext*))))
           (ie
            (begin
              (unless (symbol? ie) (error 'expander "invalid export" ie))
              (f (cdr exp*) (cons ie int*) (cons ie ext*)))))))))

  ;;; given a library name, like (foo bar (1 2 3)), 
  ;;; returns the identifiers and the version of the library
  ;;; as (foo bar) (1 2 3).  
  (define (parse-library-name spec)
    (define (parse x)
      (syntax-match x ()
        (((v* ...)) 
         (for-all (lambda (x) (and (integer? x) (exact? x))) v*)
         (values '() v*))
        ((x . rest) (symbol? x)
         (let-values (((x* v*) (parse rest)))
           (values (cons x x*) v*)))
        (() (values '() '()))
        (_ (stx-error spec "invalid library name"))))
    (let-values (((name* ver*) (parse spec)))
      (when (null? name*) (stx-error spec "empty library name"))
      (values name* ver*)))

  ;;; given a library form, returns the name part, the export 
  ;;; specs, import specs and the body of the library.  
  (define parse-library
    (lambda (e)
      (syntax-match e ()
        ((library (name* ...)
            (export exp* ...)
            (import imp* ...)
            b* ...)
         ;; QUASISCHEME: an annotated form's header is data; its body
         ;; keeps its annotations
         (and (eq? (strip-annotations export) 'export) (eq? (strip-annotations import) 'import)
              (eq? (strip-annotations library) 'library))
         (values (strip-annotations name*) (strip-annotations exp*) (strip-annotations imp*) b*))
        (_ (stx-error e "malformed library")))))

  ;;; given a list of import-specs, return a subst and the list of
  ;;; libraries that were imported.
  ;;; Example: given ((rename (only (foo) x z) (x y)) (only (bar) q))
  ;;; returns: ((z . z$label) (y . x$label) (q . q$label))
  ;;;     and  (#<library (foo)> #<library (bar)>)
  (define (parse-import-spec* imp*)
    (define imp-collector (make-collector))
    (define (same-core-prim? l1 l2)
      (let ((b1 (imported-label->binding l1)) (b2 (imported-label->binding l2)))
        (and (pair? b1) (pair? b2)
             (eq? (car b1) 'core-prim) (eq? (car b2) 'core-prim)
             (eq? (cdr b1) (cdr b2)))))
    (define (merge-substs s subst)
      (define (insert-to-subst a subst)
        (let ((name (car a)) (label (cdr a)))
          (cond
            ((assq name subst) =>
             (lambda (x)
               (cond
                 ((eq? (cdr x) label) subst)
                 ;; QUASISCHEME: one binding, one of the labels a
                 ;; define-property's (SRFI 213), whose properties the
                 ;; other's lacks: that one's kept
                 ((eq? (base-label (cdr x)) (base-label label))
                  (if (eq? (cdr x) (base-label (cdr x)))
                      (map (lambda (y) (if (eq? y x) a y)) subst)
                      subst))
                 ;; QUASISCHEME: two labels of one host primitive, as
                 ;; (rnrs)'s string? and (scheme base)'s: one binding
                 ((same-core-prim? (cdr x) label) subst)
                 (else
                  (error 'import
                     "two imports with different bindings"
                     name)))))
            (else
             (cons a subst)))))
      (cond
        ((null? s) subst)
        (else
         (insert-to-subst (car s)
           (merge-substs (cdr s) subst)))))
    (define (exclude* sym* subst)
      (define (exclude sym subst)
        (cond
          ((null? subst)
           (error 'import "cannot rename unbound identifier" sym))
          ((eq? sym (caar subst))
           (values (cdar subst) (cdr subst)))
          (else
           (let ((a (car subst)))
             (let-values (((old subst) (exclude sym (cdr subst))))
               (values old (cons a subst)))))))
      (cond
        ((null? sym*) (values '() subst))
        (else
         (let-values (((old subst) (exclude (car sym*) subst)))
           (let-values (((old* subst) (exclude* (cdr sym*) subst)))
             (values (cons old old*) subst))))))
    (define (find* sym* subst)
      (map (lambda (x)
             (cond
               ((assq x subst) => cdr)
               (else (error 'import "cannot find identifier" x))))
           sym*))
    (define (rem* sym* subst)
      (let f ((subst subst))
        (cond
          ((null? subst) '())
          ((memq (caar subst) sym*) (f (cdr subst)))
          (else (cons (car subst) (f (cdr subst)))))))
    (define (remove-dups ls)
      (cond
        ((null? ls) '())
        ((memq (car ls) (cdr ls)) (remove-dups (cdr ls)))
        (else (cons (car ls) (remove-dups (cdr ls))))))
    (define (parse-library-name spec)
      (define (subversion? x) 
        (and (integer? x) (exact? x) (>= x 0)))
      (define (subversion-pred x*) 
        (syntax-match x* ()
          (n (subversion? n)
           (lambda (x) (= x n)))
          ((p? sub* ...) (eq? p? 'and)
           (let ((p* (map subversion-pred sub*)))
             (lambda (x) 
               (for-all (lambda (p) (p x)) p*))))
          ((p? sub* ...) (eq? p? 'or)
           (let ((p* (map subversion-pred sub*)))
             (lambda (x) 
               (exists (lambda (p) (p x)) p*))))
          ((p? sub) (eq? p? 'not)
           (let ((p (subversion-pred sub)))
             (lambda (x) 
               (not (p x)))))
          ((p? n) (and (eq? p? '<=) (subversion? n))
           (lambda (x) (<= x n)))
          ((p? n) (and (eq? p? '>=) (subversion? n))
           (lambda (x) (>= x n)))
          (_ (error 'import "invalid sub-version spec" x* spec))))
      (define (version-pred x*)
        (syntax-match x* ()
          (() (lambda (x) #t))
          ((c ver* ...) (eq? c 'and)
           (let ((p* (map version-pred ver*)))
             (lambda (x) 
               (for-all (lambda (p) (p x)) p*))))
          ((c ver* ...) (eq? c 'or)
           (let ((p* (map version-pred ver*)))
             (lambda (x) 
               (exists (lambda (p) (p x)) p*))))
          ((c ver) (eq? c 'not)
           (let ((p (version-pred ver)))
             (lambda (x) (not (p x)))))
          ((sub* ...) 
           (let ((p* (map subversion-pred sub*)))
             (lambda (x) 
               (let f ((p* p*) (x x))
                 (cond
                   ((null? p*) #t)
                   ((null? x) #f)
                   (else 
                    ;; QUASISCHEME: was (cdr x*), stepping through the
                    ;; spec instead of the version being tested.
                    (and ((car p*) (car x)) 
                         (f (cdr p*) (cdr x)))))))))
          (_ (error 'import "invalid version spec" x* spec))))
      (let f ((x spec))
        (syntax-match x ()
          (((version-spec* ...)) 
           (values '() (version-pred version-spec*)))
          ((x . x*) (symbol? x)
           (let-values (((name pred) (f x*)))
             (values (cons x name) pred)))
          (() (values '() (lambda (x) #t)))
          (_ (stx-error spec "invalid import spec")))))
    (define (get-import spec)
      (syntax-match spec ()
        ((rename isp (old* new*) ...) 
         (and (eq? rename 'rename) (for-all symbol? old*) (for-all symbol? new*))
         (let ((subst (get-import isp)))
           (let ((old-label* (find* old* subst)))
             (let ((subst (rem* old* subst)))
               ;;; FIXME: make sure map is valid
               (merge-substs (map cons new* old-label*) subst)))))
        ((except isp sym* ...) 
         (and (eq? except 'except) (for-all symbol? sym*))
         (let ((subst (get-import isp)))
           (rem* sym* subst)))
        ((only isp sym* ...)
         (and (eq? only 'only) (for-all symbol? sym*))
         (let ((subst (get-import isp)))
           (let ((sym* (remove-dups sym*)))
             (let ((lab* (find* sym* subst)))
               (map cons sym* lab*)))))
        ((prefix isp p) 
         (and (eq? prefix 'prefix) (symbol? p))
         (let ((subst (get-import isp)))
           (map
             (lambda (x)
               (cons
                 (string->symbol
                   (string-append 
                     (symbol->string p)
                     (symbol->string (car x))))
                 (cdr x)))
             subst)))
        ((library (spec* ...)) (eq? library 'library)
         ;;; FIXME: versioning stuff
         (let-values (((name pred) (parse-library-name spec*)))
           (when (null? name) 
             (error 'import "empty library name" spec*))
           (let ((lib (find-library-by-name name)))
             (unless lib
               (error 'import 
                  "cannot find library with required name"
                  name))
             (unless (pred (library-version lib))
               (error 'import 
                  "library does not satisfy version specification"
                  ;; QUASISCHEME: its name and version: the library
                  ;; record prints all it depends on (megabytes)
                  (append (library-name lib) (list (library-version lib)))
                  spec*))
             (imp-collector lib)
             (library-subst lib))))
        ;; QUASISCHEME: (for <import set> <import level> ...) (R6RS 7.1).
        ;; With implicit phasing the levels are irrelevant.
        ((for isp . level*) (eq? for 'for)
         (get-import isp))
        ((x x* ...)
         (not (memq x '(for rename except only prefix library)))
         (get-import `(library (,x . ,x*))))
        ;; QUASISCHEME: a Chez top-level module's name, as in
        ;; (only scheme list)
        (spec (and (symbol? spec) (assq spec (top-level-modules)))
         (get-import `(library ,(cdr (assq spec (top-level-modules))))))
        (spec (error 'import "invalid import spec" spec))))
    (let f ((imp* imp*) (subst '()))
      (cond
        ((null? imp*) (values subst (imp-collector)))
        (else
         (f (cdr imp*) (merge-substs (get-import (car imp*)) subst))))))

  ;;; a top rib is constructed as follows:
  ;;; given a subst: name* -> label*,
  ;;; generate a rib containing:
  ;;;  - name* as the rib-sym*,
  ;;;  - a list of top-mark* as the rib-mark**
  ;;;  - label* as the rib-label*
  ;;; so, a name in a top rib maps to its label if and only if
  ;;; its set of marks is top-mark*.
  (define (make-top-rib subst)
    ;;; QUASISCHEME: a subst's names are distinct, so the lists are made
    ;;; at once; extend-rib! searched them for each of a few thousand.
    (let ((rib (make-empty-rib)))
      (let f ((subst subst) (sym* '()) (mark** '()) (label* '()))
        (if (null? subst)
            (begin
              (set-rib-sym*! rib sym*)
              (set-rib-mark**! rib mark**)
              (set-rib-label*! rib label*)
              rib)
            (f (cdr subst)
               (cons (caar subst) sym*)
               (cons top-mark* mark**)
               (cons (cdar subst) label*))))))

  (define (make-collector)
    (let ((ls '()))
      (case-lambda
        (() ls)
        ((x) (set! ls (set-cons x ls))))))

  (define inv-collector
    (make-parameter
      (lambda args
        (error 'inv-collector "not initialized"))
      (lambda (x)
        (unless (procedure? x)
          (error 'inv-collector "not a procedure" x))
        x)))
  
  (define vis-collector
    (make-parameter
      (lambda args
        (error 'vis-collector "not initialized"))
      (lambda (x)
        (unless (procedure? x)
          (error 'vis-collector "not a procedure" x))
        x)))
  
  (define chi-library-internal
    (lambda (e* rib top?)
      (let-values (((e* r mr lex* rhs* mod** _kwd*)
                    (chi-body* e* '() '() '() '() '() '() rib top?)))
        ;; QUASISCHEME: in top-level mode every expression became a
        ;; dummy definition; keep a final one as the body's value.
        (let-values (((e* lex* rhs*)
                      (if (and top? (null? e*) (pair? rhs*)
                               (pair? (car rhs*)) (eq? (caar rhs*) 'top-expr))
                          (values (list (cdar rhs*)) (cdr lex*) (cdr rhs*))
                          (values e* lex* rhs*))))
          (values (append (apply append (reverse mod**)) e*)
             r mr (reverse lex*) (reverse rhs*))))))
  
  ;;; QUASISCHEME: ((lexical . location) ...) for the exported
  ;;; variables of the library being expanded.
  (define library-export-locs (make-parameter '()))

  ;;; QUASISCHEME: whether the body being expanded is a top-level
  ;;; program's.  Nothing outside a program refers to its variables, so
  ;;; they get no global locations: a library's get them all, since an
  ;;; exported macro may expand into a reference to any of them.  A
  ;;; program's procedures then don't escape through their locations,
  ;;; and the optimizer and the continuation analysis know their calls.
  (define expanding-program (make-parameter #f))

  ;;; QUASISCHEME: B* may be syntax objects already wrapped for the top
  ;;; level (WRAPPED?, a library a macro produced there), which get only
  ;;; the library's rib.
  (define library-body-expander
    (lambda (exp* imp* b* . wrapped?)
      (let-values (((exp-int* exp-ext*) (parse-exports exp*))
                   ((subst imp*) (parse-import-spec* imp*)))
        (let ((rib (make-top-rib subst)))
          (let ((b* (if (and (pair? wrapped?) (car wrapped?))
                        (map (lambda (x) (add-subst rib x)) b*)
                        (map (lambda (x) (mkstx x top-mark* (list rib))) b*)))
                (rtc (make-collector))
                (vtc (make-collector)))
            (parameterize ((inv-collector rtc)
                           (vis-collector vtc))
              ;; QUASISCHEME: #t (top-level-program mode) lets
              ;; definitions and expressions interleave, as R7RS library
              ;; bodies may; for R6RS bodies that's a harmless extension.
              (let-values (((init* r mr lex* rhs*)
                            (chi-library-internal b* rib #t)))
               ;; QUASISCHEME: exported variables get their global
               ;; locations now, so that a set! in the library can update
               ;; the location as well (see chi-set!), and importers see
               ;; the new value; psyntax copied each variable to its
               ;; location once, at the end of initialization.
               (parameterize ((library-export-locs
                               (let f ((ids exp-int*) (locs '()))
                                 (if (null? ids)
                                     locs
                                     (let* ((label (id->label
                                                     (mkstx (car ids) top-mark* (list rib))))
                                            (b (and label (label->binding label r))))
                                       (if (and b (eq? (binding-type b) 'lexical)
                                                (not (assq (binding-value b) locs)))
                                           (f (cdr ids)
                                              (cons (cons (binding-value b)
                                                          (gen-global (binding-value b)))
                                                    locs))
                                           (f (cdr ids) locs)))))))
                (seal-rib! rib)
                (let ((rhs* (chi-rhs* rhs* r mr))
                      (init* (chi-expr* init* r mr)))
                  (unseal-rib! rib)
                  (let ((export-subst (make-export-subst exp-int* exp-ext* rib)))
                    (let-values (((export-env global* macro*)
                                  (make-export-env/macros r)))
                      (let* ((global* (if (expanding-program) '() global*))
                             (invoke-body
                             (build-letrec* no-source lex* rhs* 
                                (build-exports global* init*)))
                            (invoke-definitions 
                             (map build-global-define (map cdr global*))))
                        ;; QUASISCHEME: every imported library is
                        ;; invoked, not only those whose variables are
                        ;; referenced: R7RS libraries may rely on the
                        ;; side effects of their imports' bodies.
                        (for-each rtc imp*)
                        (values
                          imp* (rtc) (vtc)
                          (build-sequence no-source 
                            (append invoke-definitions
                              (list invoke-body)))
                          macro* export-subst export-env)))))))))))))

  (define core-library-expander
    (lambda (e)
      (let-values (((name* exp* imp* b*) (parse-library e)))
        (core-library-expander-parts name* exp* imp* b* #f))))

  ;;; QUASISCHEME: whether the library being expanded is a top-level
  ;;; module (chi-top-module)
  (define expanding-top-module (make-parameter #f))

  (define core-library-expander-parts
    (lambda (name* exp* imp* b* wrapped?)
        (let-values (((name ver) (parse-library-name name*)))
          (let-values (((imp* invoke-req* visit-req* invoke-code
                              visit-code export-subst export-env)
                        ;; QUASISCHEME: a library expanded while the REPL
                        ;; runs (imported there) doesn't see the REPL's
                        ;; bindings: its unbound identifiers stay unbound
                        ;; -- except a top-level module's: what a macro
                        ;; defined at the top level introduces there is
                        ;; the top level's
                        (parameterize ((interaction-library
                                        (and (expanding-top-module) (interaction-library)))
                                       (expanding-top-module #f)
                                       (expanding-program #f))
                          (library-body-expander exp* imp* b* wrapped?))))
             (values name ver imp* invoke-req* visit-req* 
                     invoke-code visit-code export-subst
                     export-env)))))
  
  (define (parse-top-level-program e*)
    (syntax-match e* ()
      (((import imp* ...) b* ...) (eq? import 'import)
       (values imp* b*))
      (_ (error "invalid syntax of top-level program"))))

  (define top-level-expander
    (lambda (e*)
      (let-values (((imp* b*) (parse-top-level-program e*)))
          (let-values (((imp* invoke-req* visit-req* invoke-code
                         visit-code export-subst export-env)
                        (parameterize ((expanding-program #t))
                          (library-body-expander '() imp* b*))))
            (values invoke-req* invoke-code)))))

  ;;; An env record encapsulates a substitution and a set of
  ;;; libraries.
  ;;; QUASISCHEME: rib is the top rib made of subst, sealed, or #f
  ;;; until something is expanded in the environment (expand-1); table maps
  ;;; subst's names to their labels, or is #f until environment-lookup.
  (define-record env (subst imp* rib table)
    (lambda (x p)
      (unless (env? x)
        (error 'record-type-printer "not an environment"))
      (display "#<environment>" p)))
  
  (define environment?
    (lambda (x) (env? x)))

  ;;; QUASISCHEME: Ikarus's environment-symbols, the names an
  ;;; environment binds, for the (ikarus) compatibility library.
  (define environment-symbols
    (lambda (x)
      (unless (env? x)
        (assertion-violation 'environment-symbols "not an environment" x))
      (map car (env-subst x))))

  ;;; QUASISCHEME: what NAME is in the environment x, without expanding it
  ;;; (Chez's top-level-value and top-level-bound?, src/chez/top-level.scm):
  ;;; #f, syntax, a library's variable as (value . its value), or eval, for
  ;;; anything else, which eval knows.
  (define (environment-lookup x name)
    (unless (env-table x)
      (let ((table (make-eq-hashtable)))
        (for-each (lambda (a) (hashtable-set! table (car a) (cdr a))) (env-subst x))
        (set-env-table! x table)))
    (let* ((label (hashtable-ref (env-table x) name #f))
           (b (and label (imported-label->binding label))))
      (cond
        ((not label) #f)
        ((not b) 'eval)
        ((eq? (car b) 'global)
         (invoke-library (cadr b))
         (cons 'value (symbol-value (cddr b))))
        ((eq? (car b) 'core-prim) 'eval)
        (else 'syntax))))
  
  ;;; This is R6RS's environment.  It parses the import specs 
  ;;; and constructs an env record that can be used later by 
  ;;; eval and/or expand.
  (define environment
    (lambda imp*
      ;;; QUASISCHEME: a name that two of the specs import is the later
      ;;; one's, as in Chez (R6RS leaves it open).
      (let f ((imp* imp*) (subst '()) (lib* '()))
        (if (null? imp*)
            (make-env subst lib* #f #f)
            (let-values (((s l*) (parse-import-spec* (list (car imp*)))))
              (if (null? subst)
                  (f (cdr imp*) s l*)
                  (let ((names (make-eq-hashtable)))
                    (for-each (lambda (a) (hashtable-set! names (car a) #t)) s)
                    (f (cdr imp*)
                       (let g ((subst subst))
                         (cond
                           ((null? subst) s)
                           ((hashtable-ref names (caar subst) #f) (g (cdr subst)))
                           (else (cons (car subst) (g (cdr subst))))))
                       (append l* lib*)))))))))
  
  ;;; R6RS's null-environment and scheme-report-environment are
  ;;; constructed simply using the corresponding libraries.
  (define (null-environment n)
    (unless (eqv? n 5)
      (error 'null-environment "not 5" n))
    (environment '(psyntax null-environment-5)))
  (define (scheme-report-environment n)
    (unless (eqv? n 5)
      (error 'scheme-report-environment "not 5" n))
    (environment '(psyntax scheme-report-environment-5)))

  ;;; The expand procedure is the interface to the internal expression
  ;;; expander (chi-expr).   It takes an expression and an environment.
  ;;; It returns two values: The resulting core-expression and a list of
  ;;; libraries that must be invoked before evaluating the core expr.
  (define expand
    (lambda (x env)
      (unless (env? env)
        (error 'expand "not an environment" env))
      (with-expansion-lock (lambda () (expand-1 x env)))))

  (define expand-1
    (lambda (x env)
      (begin
        (unless (env-rib env)
          (set-env-rib! env (make-top-rib (env-subst env)))
          (seal-rib! (env-rib env)))
        (let ((rib (env-rib env)))
          (let ((x (mkstx x top-mark* (list rib)))
                (rtc (make-collector))
                (vtc (make-collector)))
              (let ((x
                     (parameterize ((inv-collector rtc)
                                    (vis-collector vtc))
                        (chi-expr x '() '()))))
                (values x (rtc))))))))

  ;;; This is R6RS's eval.  It takes an expression and an environment,
  ;;; expands the expression, invokes its invoke-required libraries and
  ;;; evaluates its expanded core form.
  ;;; QUASISCHEME: as in Chez, the environment is optional; without one,
  ;;; or with one that isn't psyntax's (the host's interaction
  ;;; environment), eval calls (eval-hook) with the expression and the
  ;;; environment or #f.
  (define eval
    (lambda (x . rest)
      (let ((env (if (pair? rest) (car rest) #f)))
        (if (env? env)
            (with-expansion-lock
              (lambda ()
                (let-values (((x invoke-req*) (expand-1 x env)))
                  (for-each invoke-library invoke-req*)
                  (eval-core (expanded->core x)))))
            ((eval-hook) x env)))))

  (define eval-hook
    (make-parameter
      (lambda (x env) (error 'eval "not an environment" env))))

  ;;; QUASISCHEME: psyntax's state (the library table, the interaction
  ;;; library, its parameters) is global, so one thread at a time may
  ;;; expand.  The host sets this hook to call its thunk holding a
  ;;; recursive lock, which its eval-core lets go of while expanded code
  ;;; runs (src/psyntax.lisp): what's serialized is expanding, not
  ;;; running.  By default (a seed building psyntax), no lock.
  (define expansion-lock-hook (make-parameter (lambda (thunk) (thunk))))
  (define (with-expansion-lock thunk) ((expansion-lock-hook) thunk))

  ;;; Given a (library . _) s-expression, library-expander expands
  ;;; it to core-form, registers it with the library manager, and
  ;;; returns its invoke-code, visit-code, subst and env.
  (define (library-expander x)
    (library-expander-with (lambda () (core-library-expander x))))

  ;;; QUASISCHEME: Chez's library as a top-level form, which a macro may
  ;;; have produced: its body keeps its syntax (an identifier the macro
  ;;; put there refers to what it did where the macro was defined); its
  ;;; name, exports and imports are data.
  (define (top-level-library-expander e)
    (syntax-match e ()
      ((_ (name* ...) (export exp* ...) (import imp* ...) b* ...)
       (and (id? export) (id? import)
            (eq? (id->sym export) 'export) (eq? (id->sym import) 'import))
       (library-expander-with
         (lambda ()
           (core-library-expander-parts (stx->datum name*) (stx->datum exp*)
             (stx->datum imp*) b* #t))))
      (_ (stx-error e "malformed library"))))

  (define (library-expander-with expand-library)
    (with-expansion-lock (lambda () (library-expander-with-1 expand-library))))

  (define (library-expander-with-1 expand-library)
    (define (build-visit-code macro*)
      (if (null? macro*)
          (build-void)
          (build-sequence no-source
            (map (lambda (x)
                   (let ((loc (car x)) (src (cddr x)))
                     (build-global-assignment no-source loc src)))
                 macro*))))
    (define (visit! macro*)
      (for-each (lambda (x)
                  (let ((loc (car x)) (proc (cadr x)))
                    (set-symbol-value! loc proc)))
                macro*))
    (let ((metas (vector '())) (properties (vector '())))
     (let-values (((name ver imp* inv* vis* invoke-code macro* export-subst export-env)
                   (parameterize ((library-meta-definitions metas)
                                  (library-properties properties))
                     (expand-library))))
      (let ((id (gensym))
            (macro* (append (reverse (vector-ref metas 0)) macro*))
            (name name)
            (ver ver)  ;;; FIXME
            (imp* (map library-spec imp*))
            (vis* (map library-spec vis*))
            (inv* (map library-spec inv*)))
        (install-library id name ver
           imp* vis* inv* export-subst export-env
           (lambda () (visit! macro*))
           (lambda () (eval-core (expanded->core invoke-code)))
           #t)
        ;; QUASISCHEME: for compiled libraries (library-manager.ss).
        ;; The code is passed as thunks: converting it to core forms
        ;; looks up primitives, which a bootstrap may not have.
        (unless (null? (vector-ref properties 0))
          (hashtable-set! properties-by-library id (vector-ref properties 0)))
        ((library-expanded-hook) id name ver imp* vis* inv*
           export-subst export-env
           (lambda () (expanded->core (build-visit-code macro*)))
           (lambda () (expanded->core invoke-code)))
        (values invoke-code
                (build-visit-code macro*)
                export-subst export-env)))))

  ;;; when bootstrapping the system, visit-code is not (and cannot
  ;;; be) be used in the "next" system.  So, we drop it.
  (define (boot-library-expand x)
    (let-values (((invoke-code visit-code export-subst export-env)
                  (library-expander x)))
      (values invoke-code export-subst export-env)))
  
  (define (rev-map-append f ls ac)
    (cond
      ((null? ls) ac)
      (else
       (rev-map-append f (cdr ls)
          (cons (f (car ls)) ac)))))
  
  (define build-exports
    (lambda (lex*+loc* init*)
      (build-sequence no-source
        (cons (build-void)
          (rev-map-append
            (lambda (x)
              (build-global-assignment no-source (cdr x) (car x)))
            lex*+loc*
            init*)))))
  
  (define (make-export-subst int* ext* rib)
    (map
      (lambda (int ext)
        (let* ((id (mkstx int top-mark* (list rib)))
               (label (id->label id)))
          (unless label
            (stx-error id "cannot export unbound identifier"))
          (cons ext label)))
      int* ext*))
  
  (define (make-export-env/macros r)
    (let f ((r r) (env '()) (global* '()) (macro* '()))
      (cond
        ((null? r) (values env global* macro*))
        (else
         (let ((x (car r)))
           (let ((label (car x)) (b (cdr x)))
             (case (binding-type b)
               ;; QUASISCHEME: a meta definition's location is its own
               ;; global, which the library's visit code makes: its
               ;; invoke code mustn't read it (a library from the
               ;; compiled-library cache is invoked before it's visited)
               ((lexical)
                (if (let ((box (library-meta-definitions)))
                      (and box (assq (binding-value b) (vector-ref box 0))))
                    (f (cdr r)
                       (cons (cons* label 'global (binding-value b)) env)
                       global*
                       macro*)
                (let ((loc (cond
                             ((assq (binding-value b) (library-export-locs)) => cdr)
                             (else (gen-global (binding-value b))))))
                  (f (cdr r)
                     (cons (cons* label 'global loc) env)
                     (cons (cons (binding-value b) loc) global*)
                     macro*))))
               ((local-macro)
                (let ((loc (gensym)))
                  (f (cdr r)
                     (cons (cons* label 'global-macro loc) env)
                     global*
                     (cons (cons loc (binding-value b)) macro*))))
               ((local-macro!)
                (let ((loc (gensym)))
                  (f (cdr r)
                     (cons (cons* label 'global-macro! loc) env)
                     global*
                     (cons (cons loc (binding-value b)) macro*))))
               (($rtd $module) (f (cdr r) (cons x env) global* macro*))
               ;; QUASISCHEME: an imported binding a define-property
               ;; gave a label of this library's (SRFI 213: SRFI 262's
               ;; library gives quasiquote a pattern transformer and
               ;; exports it): exported as it is, its properties kept
               ;; under the new label
               ((core-prim core-macro macro macro! global global-macro global-macro!)
                (f (cdr r) (cons x env) global* macro*))
               ;; QUASISCHEME: a compile-time value: a global macro whose
               ;; value is ($ctv . value)
               (($ctv)
                (let ((loc (gensym)))
                  (f (cdr r)
                     (cons (cons* label 'global-macro loc) env)
                     global*
                     (cons (cons loc (cons (cons '$ctv (cadr b)) (cddr b))) macro*))))
               (else
                (error 'expander "BUG: do not know how to export"
                       (binding-type b) (binding-value b))))))))))
  
  (define generate-temporaries
    (lambda (ls)
      (syntax-match ls ()
        ((ls ...)
         (map (lambda (x) (make-stx (gensym 't) top-mark* '())) ls))
        (_ 
         (error 'generate-temporaries "not a list")))))
  
  (define free-identifier=?
    (lambda (x y)
      (if (id? x)
          (if (id? y)
              (free-id=? x y)
              (error 'free-identifier=? "not an identifier" y))
          (error 'free-identifier=? "not an identifier" x))))
  
  (define bound-identifier=?
    (lambda (x y)
      (if (id? x)
          (if (id? y)
              (bound-id=? x y)
              (error 'bound-identifier=? "not an identifier" y))
          (error 'bound-identifier=? "not an identifier" x))))
  
  (define syntax-error
    (lambda (x . args)
      (unless (for-all string? args)
        (error 'syntax-error "invalid argument" args))
      ;; QUASISCHEME: a syntax violation (R6RS 12.1), as in Chez
      (let ((msg (apply string-append args)))
        (syntax-violation 'expander
                          (if (string=? msg "") "invalid syntax" msg)
                          x))))
  
  ;;; QUASISCHEME: a bare symbol is an identifier to the expander
  ;;; (id?), but not to identifier?: only a syntax object is.
  (define identifier? (lambda (x) (and (stx? x) (id? x))))
  
  (define datum->syntax
    (lambda (id datum)
      (if (id? id)
          (datum->stx id datum)
          (error 'datum->syntax "not an identifier" id))))
  
  (define syntax->datum
    (lambda (x) (stx->datum x)))

  (define eval-r6rs-top-level
    (lambda (x*)
      (with-expansion-lock
        (lambda ()
          (let-values (((lib* invoke-code) (top-level-expander x*)))
            (for-each invoke-library lib*)
            (eval-core (expanded->core invoke-code)))))))

  ;;; QUASISCHEME: a top-level program expanded but not run, for Chez's
  ;;; compile-program: a list of the specs (id name version) of the
  ;;; libraries it invokes, in order, and its core form.
  (define expand-r6rs-top-level
    (lambda (x*)
      (with-expansion-lock
        (lambda ()
          (let-values (((lib* invoke-code) (top-level-expander x*)))
            (list (map library-spec lib*) (expanded->core invoke-code)))))))

  ;;; The interaction-library is a parameter that is either #f 
  ;;; (the default, for r6rs scripts) or set to an extensible library
  ;;; that serves as the base for an r5rs-like top-level environment.
  ;;; The identifiers in the top-level library are copied on demand from
  ;;; the (ikarus) library which contains all the public bindings of the
  ;;; system.  QUASISCHEME: (quasischeme) and (quasischeme interaction)
  ;;; here.

  (define interaction-library (make-parameter #f))

  ;;; QUASISCHEME: which library is the REPL's, and which one unknown
  ;;; names are copied from on demand; R6RS and R7RS sessions differ.
  (define interaction-library-name (make-parameter '(quasischeme interaction)))
  (define interaction-source-name (make-parameter '(quasischeme)))

  (define (interaction-sym->label sym) 
    (cond
      ((interaction-library) =>
       (lambda (lib)
         (cond
           ((library-label lib sym))
           (else
              (cond
                ((and (library-exists? (interaction-source-name))
                      (library-label (find-library-by-name (interaction-source-name)) sym)) =>
                 (lambda (label)
                     (extend-library-subst! lib sym label)
                     label))
                (else
                 (let ((label (gen-label sym)))
                   (extend-library-subst! lib sym label)
                   (extend-library-env! lib label
                     (cons 'global (cons lib (gen-top-global sym lib))))
                   label)))))))
      (else #f)))

;;; QUASISCHEME: for the REPL (src/repl/), without adding to the
  ;;; interaction library as a reference would: the names visible at
  ;;; the top level running, and what one of them is bound to there --
  ;;; #f if nothing, else its binding, (global lib . location),
  ;;; (core-prim . name), (global-macro ...), ..., or 'variable for a
  ;;; top-level variable not yet defined.
  (define (top-level-substs)
    (let ((top (interaction-library-name))
          (source (interaction-source-name)))
      (append
        (if (library-exists? top) (library-subst (find-library-by-name top)) '())
        (if (library-exists? source) (library-subst (find-library-by-name source)) '()))))

  (define (interaction-symbols)
    (let ((seen (make-eq-hashtable)))
      (let f ((ls (top-level-substs)) (acc '()))
        (cond
          ((null? ls) acc)
          ((hashtable-ref seen (caar ls) #f) (f (cdr ls) acc))
          (else
           (hashtable-set! seen (caar ls) #t)
           (f (cdr ls) (cons (caar ls) acc)))))))

  (define (top-level-binding sym)
    (let ((x (assq sym (top-level-substs))))
      (and x
           (or (imported-label->binding (cdr x)) 'variable))))

;;; QUASISCHEME: X expanded at the top level running, as
  ;;; eval-top-level would before evaluating it: the core forms, a
  ;;; definition's as (define location expression).  (The REPL's
  ;;; ,expand; a definition's name is bound by it, as by evaluating.)
  (define (expand-top-level x)
    (with-expansion-lock (lambda () (expand-top-level-1 x))))

  (define (expand-top-level-1 x)
    (let ((init*
           (parameterize ((inv-collector (make-collector))
                          (vis-collector (make-collector))
                          (interaction-library
                           (find-library-by-name (interaction-library-name))))
             (chi-top* (list (mkstx x top-mark* '())) '() '() '()))))
      (let ((forms (map (lambda (b)
                          (let ((e (expanded->core (cdr b))))
                            (if (car b) (list 'define (car b) e) e)))
                        (reverse init*))))
        (if (and (pair? forms) (null? (cdr forms)))
            (car forms)
            (cons 'begin forms)))))

  (define eval-top-level
    (lambda (x) (with-expansion-lock (lambda () (eval-top-level-1 x)))))

  (define eval-top-level-1
    (lambda (x)
      (define (eval-binding x)
        (let ((loc (car x)) (expr (cdr x)))
          (cond
            (loc (set-symbol-value! loc (eval-core (expanded->core expr))))
            (else (eval-core (expanded->core expr))))))
      (let ((rtc (make-collector))
            (vtc (make-collector)))
        (let ((init*
               (parameterize ((inv-collector rtc)
                              (vis-collector vtc)
                              (interaction-library
                               (find-library-by-name (interaction-library-name))))
                 (chi-top* (list (mkstx x top-mark* '())) '() '() '()))))
          (for-each invoke-library (rtc))
          (unless (null? init*)
            (for-each eval-binding (reverse (cdr init*)))
            (eval-binding (car init*)))))))

  ;;; register the expander with the library manager
  (current-library-expander library-expander))



