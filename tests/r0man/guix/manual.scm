;;; Manual completeness test: checks the Texinfo manual in doc/ against
;;; the live modules of the channel.
;;;
;;; Forward checks, for every module under (r0man guix home services),
;;; (r0man guix home) and (r0man guix system services):
;;;
;;;   * every exported service type has a `@defvar NAME';
;;;   * every exported `define-record-type*' record has a
;;;     `@deftp {Data Type} NAME', and every field of the record has an
;;;     `@item @code{FIELD}' line inside that `@deftp' block.
;;;
;;; Reverse checks, against every module of the channel:
;;;
;;;   * every `@defvar' and `@deffn' names a variable some module still
;;;     exports;
;;;   * every `@deftp {Data Type}' names a record type that still exists,
;;;     and every `@item @code{FIELD}' inside it names one of its fields.
;;;
;;; Structure check: every `@node' except `Top' is listed in a `@menu'.
;;;
;;; A module that fails to load is a test failure, never a skip.

(define-module (test-r0man-manual)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-64))


;;;
;;; Locating the sources.
;;;

;; The Makefile sets `abs_top_srcdir' (AM_TESTS_ENVIRONMENT), which is
;; what makes this work for VPATH builds and `make distcheck'.  Fall
;; back to the location of this file so the test also runs by hand.
(define %top-srcdir
  (or (getenv "abs_top_srcdir")
      (and=> (current-filename)
             (lambda (file)
               ;; tests/r0man/guix/manual.scm -> four levels up.
               (dirname (dirname (dirname (dirname file))))))
      (getcwd)))

(define %doc-directory
  (string-append %top-srcdir "/doc"))

(define %modules-directory
  (string-append %top-srcdir "/modules"))


;;;
;;; Reading the manual.
;;;

(define (file-lines file)
  "Return the lines of FILE as a list of strings."
  (call-with-input-file file
    (lambda (port)
      (let loop ((lines '()))
        (let ((line (read-line port)))
          (if (eof-object? line)
              (reverse lines)
              (loop (cons line lines))))))))

(define %manual-files
  ;; `version.texi' is generated (in the build directory for VPATH
  ;; builds) and holds no definitions, so it does not matter whether it
  ;; is picked up.
  (map (cut string-append %doc-directory "/" <>)
       (or (scandir %doc-directory (cut string-suffix? ".texi" <>))
           '())))

(define %manual-lines
  (append-map file-lines %manual-files))

(define (first-match-group rx line)
  (and=> (regexp-exec rx line) (cut match:substring <> 1)))

(define (matching-lines rx)
  "Return the first group of RX for every manual line it matches."
  (filter-map (cut first-match-group rx <>) %manual-lines))

(define %documented-variables
  ;; Names given to @defvar and @defvarx.
  (matching-lines (make-regexp "^@defvarx? +([^ ]+)")))

;; @deffn and @deffnx take a category, possibly in braces, then the name.
(define %deffn-rx
  (make-regexp "^@deffnx? +(\\{[^}]*\\}|[^ ]+) +([^ ]+)"))

(define %documented-procedure-names
  (filter-map (lambda (line)
                (and=> (regexp-exec %deffn-rx line)
                       (cut match:substring <> 2)))
              %manual-lines))

(define %deftp-rx
  (make-regexp "^@deftp +\\{Data Type\\} +([^ ]+)"))

(define %end-deftp-rx
  (make-regexp "^@end +deftp"))

(define %field-item-rx
  (make-regexp "^@itemx? +@code\\{([^}]+)\\}"))

(define %documented-data-types
  ;; Association list mapping the name of each `@deftp {Data Type}' to
  ;; the list of field names given as `@item @code{FIELD}' inside its
  ;; block.
  (let loop ((lines %manual-lines)
             (current #f)
             (fields '())
             (result '()))
    (match lines
      (()
       (reverse (if current
                    (cons (cons current (reverse fields)) result)
                    result)))
      ((line . rest)
       (cond ((first-match-group %deftp-rx line)
              => (lambda (name)
                   (loop rest name '()
                         (if current
                             (cons (cons current (reverse fields)) result)
                             result))))
             ((and current (regexp-exec %end-deftp-rx line))
              (loop rest #f '()
                    (cons (cons current (reverse fields)) result)))
             ((and current (first-match-group %field-item-rx line))
              => (lambda (field)
                   (loop rest current (cons field fields) result)))
             (else
              (loop rest current fields result)))))))

(define %nodes
  ;; A node name ends at the first comma, if any.
  (map string-trim-both
       (matching-lines (make-regexp "^@node +([^,]+)"))))

(define %menu-entries
  ;; Names listed in any @menu, in either the `* Node::' or the
  ;; `* Entry: Node.' form.
  (let ((short (make-regexp "^\\* +([^:]+)::"))
        (long (make-regexp "^\\* +[^:]+: +([^.]+)\\."))
        (start (make-regexp "^@menu"))
        (end (make-regexp "^@end +menu")))
    (let loop ((lines %manual-lines)
               (in-menu? #f)
               (result '()))
      (match lines
        (() result)
        ((line . rest)
         (cond ((regexp-exec start line) (loop rest #t result))
               ((regexp-exec end line) (loop rest #f result))
               ((and in-menu?
                     (or (first-match-group short line)
                         (first-match-group long line)))
                => (lambda (name)
                     (loop rest #t (cons (string-trim-both name) result))))
               (else (loop rest in-menu? result))))))))


;;;
;;; Inspecting the modules.
;;;

(define (scheme-files directory)
  "Return the sorted names of the '.scm' files directly in DIRECTORY."
  (or (scandir directory (cut string-suffix? ".scm" <>))
      '()))

(define (directory-modules . components)
  "Return the names of the modules whose files are directly in the
sub-directory COMPONENTS of the module tree, such as (r0man guix home)."
  (let ((directory (string-join (cons %modules-directory
                                      (map symbol->string components))
                                "/")))
    (map (lambda (file)
           (append components
                   (list (string->symbol (string-drop-right file 4)))))
         (scheme-files directory))))

(define %documented-modules
  ;; The modules every service type and record of which must be
  ;; documented.
  (append (directory-modules 'r0man 'guix 'home 'services)
          (directory-modules 'r0man 'guix 'home)
          (directory-modules 'r0man 'guix 'system 'services)))

(define %other-modules
  ;; The remaining modules the manual documents variables of.  Test
  ;; support modules are left out.
  (append (directory-modules 'r0man 'guix)
          (directory-modules 'r0man 'guix 'deploy)
          (directory-modules 'r0man 'guix 'home 'environments)
          (directory-modules 'r0man 'guix 'system)))

;; `pre-inst-env' puts the module tree of the channel on
;; GUIX_PACKAGE_PATH.  (r0man guix system base) calls
;; `specification->package' when it is loaded, which then makes Guix load
;; every module below the package path in search of packages---among
;; them the modules that are waiting for (r0man guix system base) to
;; finish loading.  Those fail with an unbound variable, Guix reports
;; that as a warning, and the module is left half-defined for the rest
;; of the process.  Keep the package search away from the channel's own
;; modules, which define no packages, so that every module loads whole.
(define (channel-modules-directory? entry)
  (let ((directory (match entry
                     ((directory . _) directory)
                     (directory directory))))
    (and (file-exists? directory)
         (string=? (canonicalize-path directory)
                   (canonicalize-path %modules-directory)))))

(%package-module-path
 (remove channel-modules-directory? (%package-module-path)))

(define (load-module name)
  "Return the module called NAME, or #f when it cannot be loaded."
  (catch #t
    (lambda ()
      (resolve-interface name)
      (resolve-module name #:ensure #f))
    (lambda (key . args)
      (format (current-error-port) "cannot load ~a: ~a ~s~%" name key args)
      #f)))

(define (module-exports? module symbol)
  (and (module-variable (module-public-interface module) symbol) #t))

(define (exported-service-types module)
  "Return the names of the service types MODULE exports, as strings."
  (let ((result '()))
    (module-for-each
     (lambda (symbol variable)
       (when (and (variable-bound? variable)
                  (service-type? (variable-ref variable)))
         (set! result (cons (symbol->string symbol) result))))
     (module-public-interface module))
    (sort result string<?)))

(define (record-types module)
  "Return an association list of the record types MODULE defines: the name
of each record without the angle brackets, as a string, and its record
type descriptor."
  ;; `define-record-type*' binds <NAME> to a macro and keeps the record
  ;; type descriptor in a variable with an internal name, so go by the
  ;; values and ask each descriptor for its name.
  (let ((result '()))
    (module-for-each
     (lambda (symbol variable)
       (when (and (variable-bound? variable)
                  (record-type? (variable-ref variable)))
         (let* ((rtd (variable-ref variable))
                (name (symbol->string (record-type-name rtd))))
           (when (and (string-prefix? "<" name)
                      (string-suffix? ">" name))
             (set! result
                   (alist-cons (string-drop-right (string-drop name 1) 1)
                               rtd result))))))
     module)
    (sort result (lambda (a b) (string<? (car a) (car b))))))

(define (exported-record-types module)
  "Return the record types of MODULE that it exports, be it the record
type descriptor <NAME>, the constructor NAME or the predicate NAME?."
  (filter (match-lambda
            ((name . _)
             (any (lambda (symbol)
                    (module-exports? module (string->symbol symbol)))
                  (list name
                        (string-append "<" name ">")
                        (string-append name "?")))))
          (record-types module)))

(define (record-field-names rtd)
  (map symbol->string (record-type-fields rtd)))


;;;
;;; Tests.
;;;
;;; Each test compares a list of problems with the empty list, so that a
;;; failure shows in the log exactly what is missing or stale.
;;;

(test-begin "r0man-manual")

(test-assert "manual sources found"
  (and (pair? %manual-files)
       (pair? %documented-variables)
       (pair? %documented-data-types)))

(test-assert "modules found"
  (and (pair? %documented-modules) (pair? %other-modules)))

;; A module that does not load is a failure of its own; it is not left
;; out of the checks below silently.
(define (load-modules names)
  "Return two values: the modules called NAMES that load, and the names of
those that do not."
  (let loop ((names names) (loaded '()) (failed '()))
    (match names
      (() (values (reverse loaded) (reverse failed)))
      ((name . rest)
       (let ((module (load-module name)))
         (if module
             (loop rest (cons module loaded) failed)
             (loop rest loaded (cons name failed))))))))

(define-values (%loaded-documented-modules %failed-documented-modules)
  (load-modules %documented-modules))

(define-values (%loaded-other-modules %failed-other-modules)
  (load-modules %other-modules))

(define %all-modules
  (append %loaded-documented-modules %loaded-other-modules))

(test-equal "every module loads"
  '()
  (append %failed-documented-modules %failed-other-modules))

;; Forward: the code is documented.
(test-equal "every exported service type has a @defvar"
  '()
  (remove (cut member <> %documented-variables)
          (append-map exported-service-types
                      %loaded-documented-modules)))

(define %exported-record-types
  (append-map exported-record-types %loaded-documented-modules))

;; Guard against the checks below passing because nothing was found.
(test-assert "service types and record types found"
  (and (pair? (append-map exported-service-types
                          %loaded-documented-modules))
       (pair? %exported-record-types)
       (every (compose pair? record-field-names cdr)
              %exported-record-types)))

(test-equal "every exported record type has a @deftp {Data Type}"
  '()
  (remove (cut assoc <> %documented-data-types)
          (map car %exported-record-types)))

(test-equal "every record field has an @item @code{FIELD} in its @deftp"
  '()
  (append-map
   (match-lambda
     ((name . rtd)
      (let ((documented (or (assoc-ref %documented-data-types name) '())))
        (filter-map (lambda (field)
                      (and (not (member field documented))
                           (string-append name "." field)))
                    (record-field-names rtd)))))
   %exported-record-types))

;; Reverse: the manual does not document what is gone.
(define (exported-somewhere? name)
  (let ((symbol (string->symbol name)))
    (any (cut module-exports? <> symbol) %all-modules)))

(test-equal "every @defvar names an exported variable"
  '()
  (remove exported-somewhere? %documented-variables))

(test-equal "every @deffn names an exported procedure"
  '()
  (remove exported-somewhere? %documented-procedure-names))

(define %all-record-types
  (append-map record-types %all-modules))

(test-equal "every @deftp {Data Type} names a record type"
  '()
  (remove (cut assoc <> %all-record-types)
          (map car %documented-data-types)))

(test-equal "every @item @code{FIELD} in a @deftp names a field"
  '()
  (append-map
   (match-lambda
     ((name . documented)
      (match (assoc-ref %all-record-types name)
        (#f '())                                  ;reported above
        (rtd
         (let ((fields (record-field-names rtd)))
           (filter-map (lambda (field)
                         (and (not (member field fields))
                              (string-append name "." field)))
                       documented))))))
   %documented-data-types))

;; Structure: every node is reachable from a menu.
(test-assert "nodes found"
  (member "Top" %nodes))

(test-equal "every @node is in a @menu"
  '()
  (remove (lambda (node)
            (or (string=? node "Top")
                (member node %menu-entries)))
          %nodes))

(test-end "r0man-manual")
