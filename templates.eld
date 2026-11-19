;; All the Tempo syntax elements are fully supported. The syntax elements
;; are described in detail in the docstring of tempo-define-template in
;; tempo.el. We document the important ones here:
;;
;; “string” Inserts a string literal.
;; p Inserts an unnamed placeholder field.
;; n Inserts a newline.
;; > Indents with indent-according-to-mode.
;; r Inserts the current region. If no region is active, quits the
;; containing template when jumped to. r> Acts like r, but indent
;; region.
;; n> Inserts a newline and indents.
;; & Insert newline unless there is only whitespace between line start and point.
;; % Insert newline unless there is only whitespace between point and line end.
;; o Like % but leaves the point before newline.
;; (s NAME) Inserts a named field.
;; (p PROMPT <NAME> <NOINSERT>) Insert an optionally named field with
;; a prompt. The PROMPT is displayed directly in the buffer as default
;; value. If NOINSERT is non-nil, no field is inserted. Then the
;; minibuffer is used for prompting and the value is bound to NAME.
;;
;; (r PROMPT <NAME> <NOINSERT>) Insert region or act like (p ...).
;; (r> PROMPT <NAME> <NOINSERT>) Act like (r ...), but indent region.
;; Furthermore Tempel supports syntax extensions:
;;
;; (p FORM <NAME> <NOINSERT>) Like p described above, but FORM is evaluated.
;; (FORM ...) Other Lisp forms are evaluated. Named fields are lexically bound.
;; q Quits the containing template when jumped to.

fundamental-mode text-mode prog-mode

(/date (format-time-string "%F") q)
(/time (format-time-string "%H:%M") q)
(/now (format-time-string "%FT%H:%M") q)

prog-mode yaml-mode yaml-ts-mode

(c (--tempel-maybe-comment) q)
(cc (--tempel-maybe-comment) q)

(dd (--tempel-maybe-comment) "DEBUG (pangt): " q)
(ff (--tempel-maybe-comment) "FIXME (pangt): " q)
(nn (--tempel-maybe-comment) "NOTE (pangt): " q)
(tt (--tempel-maybe-comment) "TODO (pangt): " q)
(rr (--tempel-maybe-comment) "REVIEW COMMENT (pangt): " q)

(ddd (--tempel-maybe-comment) "DEBUG: " q)
(fff (--tempel-maybe-comment) "FIXME: " q)
(nnn (--tempel-maybe-comment) "NOTE: " q)
(ttt (--tempel-maybe-comment) "TODO: " q)
(rrr (--tempel-maybe-comment) "REVIEW COMMENT:" q)

;; I think I got too used to this
(M "=> " q)
(m "-> " q)

emacs-lisp-mode

(l "(lambda (" p ")" p ")" q >)

markdown-mode markdown-ts-mode gfm-mode org-mode

(-- "- [ ] " q)

markdown-mode markdown-ts-mode gfm-mode

(\`\`\` "```" n> q n> "```")

rust-mode rust-ts-mode

;; lambda expansion
(l "|" p "|" q)

;; docstrings
(C "/// " q)
(d "/// " q)
(D "//! " q)

;; asserts
(as "assert!(" p ");" q)
(am "assert_matches!(" p ", " p ");" q)
(an "assert_ne!(" p ", " p ");" q)
(ae "assert_eq!(" p ", " p ");" q)

(das "debug_assert!(" p ");" q)
(dam "debug_assert_matches!(" p ", " p ");" q)
(dan "debug_assert_ne!(" p ", " p ");" q)
(dae "debug_assert_eq!(" p ", " p ");" q)

(ma "matches!(" p ", " (s pattern) ")" q)

(print "// DEBUG (pangt): " > n>
       "println!(\"" q "\");" >)

(todo "todo!(\"" q "\")")

(dbg "// DEBUG (pangt): " > n>
     "dbg!(" r ");" > q)

(i "impl " p " {" > n> q > n "}" >)
(ii "impl " p " for " p " {" > n> q > n "}" >)

(if "if " p " {" n> p n> "}" q)
(ifl "if let " p " = " p " {" n> p n> "}" q)

;; functions
(f "fn " (p "foo")  "(" p ") " p "{"
   n> (p "todo!()") q >
   n "}" >)

(pf "pub fn " (p "foo")  "(" p ") " p "{"
    n> (p "todo!()") q >
    n "}" >)

(af "async fn " (p "foo")  "(" p ") " p "{"
    n> (p "todo!()") q >
    n "}" >)

(paf "pub async fn " (p "foo")  "(" p ") " p "{"
     n> (p "todo!()") q >
     n "}" >)

;; tests
(t "#[test]" >
   n "fn " (p "foo") "() {" >
   n> (p "todo!()") q >
   n "}" >)

(at "#[tokio::test]" >
   n "async fn " (p "foo") "() {" >
   n> (p "todo!()") q >
   n "}" >)

(tmod "#[cfg(test)]" >
    n "mod tests {" >
    n> "use super::*;" >
    n>
    n> q >
    n "}" >)

;; structs/enums

(ps "pub struct " q >)
(s "struct " q >)

(pe "pub enum " (s "Foo") " {" n> p n "}" q >)
(e "enum " (s "Foo") " {" n> p n "}" q >)

org-mode

(src "#+begin_src " > q n> "#+end_src")
(\`\`\` "#+begin_src " > q n> "#+end_src")

;; specific src blocks
(elisp "#+begin_src emacs-lisp" n> q n> "#+end_src")
(rust "#+begin_src rust" n> q n> "#+end_src")
(bash "#+begin_src bash" n> q n> "#+end_src")
(json "#+begin_src json" n> q n> "#+end_src")
(sql "#+begin_src sql" n> q n> "#+end_src")
(sqlx "#+begin_src sql" n> q n> "#+end_src")

(h (--org-tempel-heading #'org-insert-heading) q)
(sh (--org-tempel-heading #'--org-insert-subheading nil) q)
(ht (--org-tempel-heading #'org-insert-todo-heading '(4)) q)
(sht (--org-tempel-heading #'org-insert-todo-subheading '(4)) q)

;; end of subtree
(hh (--org-tempel-heading #'org-insert-heading '(4)) q)
(shh (--org-tempel-heading #'--org-insert-subheading '(4)) q)
(htt (--org-tempel-heading #'org-insert-todo-heading '(4) '(4)) q)
(shtt (--org-tempel-heading #'--org-insert-todo-subheading '(4) '(4)) q)

(ii "- [ ] " q)

;; not _actually_ an org quote block, but feels more natural to me
(quote "#+begin_example " > n q n> "#+end_example")
(ex "#+begin_example " > n q n> "#+end_example")

sh-mode bash-ts-mode

(if "if " p " ; then" n> p n "fi")
(f "function " p " {" n> "# TODO: " q n "}")
