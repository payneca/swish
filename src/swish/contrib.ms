;;; Copyright 2026 Chris Payne
;;;
;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use, copy,
;;; modify, merge, publish, distribute, sublicense, and/or sell copies
;;; of the Software, and to permit persons to whom the Software is
;;; furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;;; SOFTWARE.

(import
 (chezscheme)
 (swish script-testing)
 (swish testing)
 )

(define swish-build-src (path-combine "src" "swish" "swish-build"))

(define (contrib-root)
  (path-combine (output-dir) "contrib"))

(define (data-home) (path-combine (contrib-root) "data"))
(define (cache-home) (path-combine (contrib-root) "cache"))
(define (user-dir) (path-combine (data-home) "swish" "contrib"))

;; Run thunk with the contribution environment variables pointing into
;; (contrib-root). Child processes inherit these settings.
(define (with-contrib-env contrib-dirs thunk)
  (define vars '("XDG_DATA_HOME" "XDG_CACHE_HOME" "SWISH_CONTRIB_DIR"))
  (let ([saved (map (lambda (v) (or (getenv v) "")) vars)])
    (delete-tree (contrib-root))
    (on-exit (for-each putenv vars saved)
      (putenv "XDG_DATA_HOME" (data-home))
      (putenv "XDG_CACHE_HOME" (cache-home))
      (putenv "SWISH_CONTRIB_DIR"
        (join contrib-dirs (if windows? #\; #\:)))
      (thunk))))

(define (write-lib dir name exprs)
  (let ([fn (path-combine dir (format "~a.ss" name))])
    (let ([op (open-file-to-replace (make-directory-path fn))])
      (on-exit (close-port op)
        (for-each (lambda (x) (write x op) (newline op)) exprs)))
    fn))

(define (write-script name exprs)
  (write-test-file (path-combine "contrib" (format "~a.ss" name))
    (lambda () (for-each write exprs))))

(define (run-script filename patterns)
  (test-os-process swish-exe (list filename) "" patterns))

(define (object-dir src)
  (match (assoc (get-real-path src) (contrib-directories))
    [(,_ . ,obj-dir) obj-dir]))

(isolate-mat directories ()
  (with-contrib-env
   (list (path-combine (contrib-root) "a")
     (path-combine (contrib-root) "missing")
     ""
     (path-combine (contrib-root) "b")
     (path-combine (contrib-root) "a"))
   (lambda ()
     (for-each make-directory-path
       (list (path-combine (contrib-root) "a" "x")
         (path-combine (contrib-root) "b" "x")
         (path-combine (user-dir) "x")))
     (let ([dirs (contrib-directories)])
       ;; SWISH_CONTRIB_DIR first, then the user directory; missing and
       ;; duplicate directories are omitted
       (match (map car dirs)
         [(,a ,b ,user)
          (assert (equal? a (get-real-path (path-combine (contrib-root) "a"))))
          (assert (equal? b (get-real-path (path-combine (contrib-root) "b"))))
          (assert (equal? user (get-real-path (user-dir))))])
       ;; each source directory gets its own object directory in the cache
       (let ([obj-dirs (map cdr dirs)])
         (match obj-dirs
           [(,a ,b ,c)
            (assert (not (or (equal? a b) (equal? a c) (equal? b c))))])
         (for-each
          (lambda (obj-dir)
            (assert (equal? (path-parent obj-dir)
                      (path-combine (cache-home) "swish" "contrib")))
            (assert (pregexp-match "^[[:xdigit:]]{16}$" (path-last obj-dir))))
          obj-dirs))))))

(isolate-mat enable-disable ()
  ;; restore the original settings after restoring the environment
  (disable-contribs!)
  (on-exit (enable-contribs!)
    (with-contrib-env '()
      (lambda ()
        (make-directory-path (path-combine (user-dir) "x"))
        (let ([dirs (contrib-directories)]
              [libdirs (library-directories)]
              [cil (compile-imported-libraries)])
          (assert (not (ormap (lambda (d) (member d libdirs)) dirs)))
          (enable-contribs!)
          ;; contribution directories follow the existing directories
          (assert (equal? (library-directories) (append libdirs dirs)))
          (assert (eq? (compile-imported-libraries) #t))
          ;; idempotent
          (enable-contribs!)
          (assert (equal? (library-directories) (append libdirs dirs)))
          (disable-contribs!)
          (assert (equal? (library-directories) libdirs))
          (assert (eq? (compile-imported-libraries) cil))
          (disable-contribs!)
          (assert (equal? (library-directories) libdirs)))))))

(isolate-mat script ()
  (with-contrib-env '()
    (lambda ()
      (define lib-src
        (write-lib (path-combine (user-dir) "contrib-test") "abc"
          '((library (contrib-test abc)
              (export abc)
              (import (chezscheme) (contrib-test def))
              (define abc (list 'abc def))))))
      (define dep-src
        (write-lib (path-combine (user-dir) "contrib-test") "def"
          '((library (contrib-test def)
              (export def)
              (import (chezscheme))
              (define def 1)))))
      (define local-src
        (write-lib (path-combine (contrib-root) "local") "ghi"
          '((library (ghi)
              (export ghi)
              (import (chezscheme) (contrib-test abc))
              (define ghi (list 'ghi abc))))))
      (define script
        (write-script "script"
          `((library-directories
             (cons ,(path-combine (contrib-root) "local") (library-directories)))
            (import (ghi))
            (printf "ghi: ~s\n" ghi))))
      (define obj-dir (object-dir (user-dir)))
      (define lib-obj (path-combine obj-dir "contrib-test" "abc.so"))
      (define dep-obj (path-combine obj-dir "contrib-test" "def.so"))
      (define (mtime fn)
        (match (get-stat fn)
          [`(<stat> [mtime (,sec . ,nsec)]) (make-time 'time-duration nsec sec)]))
      (run-script script '("ghi: \\(ghi \\(abc 1\\)\\)"))
      ;; contributions compile into the cache; other libraries do not
      (assert (file-exists? lib-obj))
      (assert (file-exists? dep-obj))
      (assert (not (file-exists? (path-combine (contrib-root) "local" "ghi.so"))))
      (assert (not (file-exists? (path-combine (user-dir) "contrib-test" "abc.so"))))
      ;; reuse compiled code
      (let ([t (mtime lib-obj)])
        (run-script script '("ghi: \\(ghi \\(abc 1\\)\\)"))
        (assert (time=? t (mtime lib-obj))))
      ;; recompile dependents when a contribution changes;
      ;; sleep to account for low-resolution file timestamps
      (sleep-ms 1100)
      (write-lib (path-combine (user-dir) "contrib-test") "def"
        '((library (contrib-test def)
            (export def)
            (import (chezscheme))
            (define def 2))))
      (let ([t (mtime lib-obj)])
        (run-script script '("ghi: \\(ghi \\(abc 2\\)\\)"))
        (assert (time>? (mtime lib-obj) t)))
      ;; no temporary files remain
      (assert
       (equal? '("abc.so" "def.so")
         (sort string<?
           (map car (list-directory (path-combine obj-dir "contrib-test")))))))))

(isolate-mat env-precedence ()
  (with-contrib-env (list (path-combine (contrib-root) "env"))
    (lambda ()
      (for-each
       (lambda (dir who)
         (write-lib (path-combine dir "contrib-test") "who"
           `((library (contrib-test who)
               (export who)
               (import (chezscheme))
               (define who ',who)))))
       (list (user-dir) (path-combine (contrib-root) "env"))
       '(user env))
      (run-script
       (write-script "precedence"
         '((import (contrib-test who))
           (printf "who: ~s\n" who)))
       '("who: env")))))

(isolate-mat compile-error ()
  (with-contrib-env '()
    (lambda ()
      (write-lib (path-combine (user-dir) "contrib-test") "bad"
        '((library (contrib-test bad)
            (export)
            (import (chezscheme))
            (define))))
      (match (catch
              (run-script
               (write-script "bad"
                 '((import (contrib-test bad))))
               '()))
        [#(EXIT `(<os-process-failed> [exit-status 1])) 'ok])
      ;; no partial object files remain
      (let ([dir (path-combine (object-dir (user-dir)) "contrib-test")])
        (assert
         (or (not (file-exists? dir))
             (null? (list-directory dir))))))))

(isolate-mat swish-build ()
  (with-contrib-env '()
    (lambda ()
      (define src
        (write-script "build"
          '((import (scheme) (contrib-test xyz))
            (printf "xyz: ~s\n" xyz))))
      (define out (path-combine (contrib-root) (fix-exe "build")))
      (write-lib (path-combine (user-dir) "contrib-test") "xyz"
        '((library (contrib-test xyz)
            (export xyz)
            (import (chezscheme))
            (define xyz 'contributed))))
      ;; scripts see the contribution
      (run-script src '("xyz: contributed"))
      ;; swish-build refuses it without --allow-contrib
      (match (catch (script-test swish-build-src `("-o" ,out ,src) "" '()))
        [#(EXIT `(<os-process-failed>
                  [stderr ("swish-build: library (contrib-test xyz) not found.")]))
         'ok])
      (script-test swish-build-src `("--allow-contrib" "-o" ,out ,src) "" '())
      (test-os-process swish-exe (list out) "" '("xyz: contributed")))))

