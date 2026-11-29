#lang racket/base
;; Shell integration: the assignments printed by `env`, and the direnv
;; function printed by `direnv`.
(require racket/string)
(provide shell-from-env
         env-assignments
         direnv-library)

;; The shell named by $SHELL: 'fish or 'sh.
(define (shell-from-env [shell (getenv "SHELL")])
  (cond
    [(regexp-match? #rx"fish" (or shell "")) 'fish]
    [else 'sh]))

;; Single quotes, so neither shell expands anything in the value.
(define (quote-sh s) (string-append "'" (string-replace s "'" "'\\''") "'"))
(define (quote-fish s)
  (string-append "'" (string-replace (string-replace s "\\" "\\\\") "'" "\\'") "'"))

;; vars : (listof (cons name value))
(define (env-assignments vars shell)
  (for/list ([kv (in-list vars)])
    (case shell
      [(sh) (format "export ~a=~a" (car kv) (quote-sh (cdr kv)))]
      [(fish) (format "set -gx ~a ~a;" (car kv) (quote-fish (cdr kv)))])))

;; direnv runs `use raco mod` in an .envrc as `use_raco mod`. The .envrc is
;; expected in the project root, next to info.rkt.
(define direnv-library #<<EOF
# raco mod integration for direnv. Install with
#   mkdir -p ~/.config/direnv/lib
#   raco mod direnv > ~/.config/direnv/lib/raco-mod.sh
# then write `use raco mod` in the .envrc of a project root.
use_raco() {
  if [[ $1 != mod ]]; then
    log_error "use raco: unknown subcommand '$1' (expected: mod)"
    return 1
  fi
  # `raco mod sync` writes info.sum; reload when it or the manifest changes.
  watch_file info.rkt info.sum
  # Before the first sync the project environment would hide user-scope
  # packages without providing the build list, so leave it unset.
  if [[ ! -d .rkt/addon ]]; then
    log_status "raco mod: no .rkt/addon yet, run 'raco mod sync'"
    return 0
  fi
  eval "$(raco mod env --sh)"
}

EOF
  )

(module+ test
  (require rackunit racket/system racket/port)

  (define vars '(("PLTADDONDIR" . "/p/it's $HOME/`x`\\y/.rkt/addon")
                 ("PLTCOMPILEDROOTS" . "/p/.rkt/compiled:")))
  ;; run `script` with `shell`, returning stdout
  (define (run shell script)
    (with-output-to-string (λ () (system* shell "-c" script))))
  (define (round-trip shell kind)
    (run shell (string-append (string-join (env-assignments vars kind) "\n")
                              "\nprintf '%s\\n' \"$PLTADDONDIR\" \"$PLTCOMPILEDROOTS\"")))
  (define expected (string-append (cdar vars) "\n" (cdadr vars) "\n"))

  (test-case "shell-from-env"
    (check-equal? (shell-from-env "/opt/homebrew/bin/fish") 'fish)
    (check-equal? (shell-from-env "/bin/zsh") 'sh)
    (check-equal? (shell-from-env #f) 'sh))

  (test-case "sh assignments keep values verbatim"
    (check-equal? (round-trip (find-executable-path "sh") 'sh) expected))

  (define fish (find-executable-path "fish"))
  (when fish
    (test-case "fish assignments keep values verbatim"
      (check-equal? (round-trip fish 'fish) expected)))

  (define bash (find-executable-path "bash"))
  (when bash
    (test-case "the direnv library is valid bash"
      (check-true (parameterize ([current-input-port (open-input-string direnv-library)])
                    (system* bash "-n"))))))
