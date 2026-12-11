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

(library (swish contrib)
  (export
   contrib-directories
   disable-contribs!
   enable-contribs!
   )
  (import
   (chezscheme)
   (swish digest)
   (swish io)
   (swish meta)
   (swish osi)
   (swish software-info)
   (swish string-utils)
   )

  ;; Contributions are libraries installed in a system directory under
  ;; the installation prefix, in a per-user directory, or in directories
  ;; listed in SWISH_CONTRIB_DIR. Scripts and the REPL find them
  ;; automatically. Compiled code goes to a per-user cache directory so
  ;; that the contribution directories may be read-only.

  (define (env name)
    (let ([x (getenv name)])
      (and x (not (string=? x "")) x)))

  (define (local-app-data)
    (or (env "LOCALAPPDATA")
        (path-combine (osi_get_home_directory) "AppData" "Local")))

  ;; The executable is installed in <prefix>/lib/swish<version>/<arch>,
  ;; so the system directory, <prefix>/share/swish/contrib, does not
  ;; depend on the version or machine type.
  (define (system-contrib-dir)
    (path-combine (path-parent (osi_get_executable_path))
      ".." ".." ".." "share" "swish" "contrib"))

  (define (user-contrib-dir)
    (if windows?
        (path-combine (local-app-data) "swish" "contrib")
        (path-combine
         (or (env "XDG_DATA_HOME")
             (path-combine (osi_get_home_directory) ".local" "share"))
         "swish" "contrib")))

  (define (cache-dir)
    (if windows?
        (path-combine (local-app-data) "swish" "cache" "contrib")
        (path-combine
         (or (env "XDG_CACHE_HOME")
             (path-combine (osi_get_home_directory) ".cache"))
         "swish" "contrib")))

  (define (env-contrib-dirs)
    (cond
     [(env "SWISH_CONTRIB_DIR") =>
      (lambda (s)
        (remp (lambda (x) (string=? x ""))
          (split s (if windows? #\; #\:))))]
     [else '()]))

  ;; Object directories depend on the source directory and on the
  ;; versions of Swish and Chez Scheme that compile the code.
  (define (object-dir cache src)
    (let ([digest (open-digest 'sha1)])
      (hash! digest
        (string->utf8
         (format "~s"
           (list (software-revision 'swish)
                 (software-revision 'chezscheme)
                 (machine-type)
                 src))))
      (let ([hash (get-hash digest)])
        (close-digest digest)
        (path-combine cache (substring (hash->hex-string hash) 0 16)))))

  (define (contrib-directories)
    (let ([cache (cache-dir)])
      (let lp ([dirs (append (env-contrib-dirs)
                       (list (user-contrib-dir) (system-contrib-dir)))]
               [acc '()])
        (cond
         [(null? dirs) (reverse acc)]
         [(directory? (car dirs))
          (let ([src (get-real-path (car dirs))])
            (lp (cdr dirs)
              (if (assoc src acc)
                  acc
                  (cons (cons src (object-dir cache src)) acc))))]
         [else (lp (cdr dirs) acc)]))))

  (define (path-under? path dir)
    (let ([n (string-length dir)])
      (and (> (string-length path) n)
           (starts-with? path dir)
           (directory-separator? (string-ref path n)))))

  ;; Compile into a temporary file and rename it so that concurrent
  ;; scripts never load a partially written object file.
  (define (compile-contrib default src dest)
    (let ([tmp (format "~a-~36r.tmp" (path-root dest)
                 (bytevector-uint-ref (osi_make_uuid) 0 'little 16))])
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([compile-file-message #f])
            (default src tmp))
          (rename-path tmp dest))
        (lambda ()
          (when (file-exists? tmp)
            (delete-file tmp))))))

  ;; #f or #(dirs compile-imported-libraries compile-library-handler)
  (define saved #f)

  (define (enable-contribs!)
    (unless saved
      (let ([dirs (contrib-directories)]
            [cil (compile-imported-libraries)]
            [default (compile-library-handler)])
        (set! saved (vector dirs cil default))
        (unless (null? dirs)
          (library-directories (append (library-directories) dirs))
          ;; Compile contributions when they are imported. Other libraries
          ;; are loaded from source unless compile-imported-libraries was
          ;; already enabled or profiling, which needs compiled libraries,
          ;; is enabled.
          (compile-imported-libraries #t)
          (compile-library-handler
           (lambda (src dest)
             (cond
              [(ormap (lambda (dir) (path-under? dest (cdr dir))) dirs)
               (compile-contrib default src dest)]
              [(or cil (compile-profile)) (default src dest)]
              [else (load-library src)])))))))

  (define (disable-contribs!)
    (when saved
      (let ([dirs (vector-ref saved 0)])
        (unless (null? dirs)
          (library-directories
           (remp (lambda (x) (member x dirs)) (library-directories)))
          (compile-imported-libraries (vector-ref saved 1))
          (compile-library-handler (vector-ref saved 2))))
      (set! saved #f)))
  )
