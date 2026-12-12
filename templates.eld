;; Templates for tempel: see docs/GUIDE.md and
;; https://github.com/minad/tempel#template-syntax
;; Type <NAME in a buffer of that mode, then pick it from the popup.

fundamental-mode

(today (format-time-string "%Y-%m-%d"))

prog-mode

(todo comment-start "TODO: " q comment-end)
(fixme comment-start "FIXME: " q comment-end)

lua-ts-mode

(lfn "local function " p "(" p ")" n> q n "end" >)
