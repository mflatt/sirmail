#lang racket/base
(require racket/port)

(provide convert-html-port)

(define (convert-html-port a-port)
  (define bstr (peek-bytes 1024 0 a-port))
  (define charset-m (regexp-match #rx#"<meta charset=\"([^\"]*)\">|<meta http-equiv=\"Content-Type\" content=\"text/html; charset=([^\"]*)\">"
                                  bstr))
  (define encoding (and charset-m (bytes->string/latin-1 (or (cadr charset-m) (caddr charset-m)))))
  (cond
    [(and charset-m
          (not (string-ci=? encoding "utf-8"))
          (bytes-open-converter encoding "utf-8"))
     => (lambda (c)
          (bytes-close-converter c)
          (reencode-input-port a-port encoding #"?" #t))]
    [else a-port]))
