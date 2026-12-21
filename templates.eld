;; -*- mode: emacs-lisp; lexical-binding: t -*-

;; Templates available in ALL buffers:
fundamental-mode

(today (format-time-string "%Y-%m-%d"))
(yesterday (format-time-string "%Y-%m-%d" (time-subtract nil (days-to-time 1))))
(now (format-time-string "%Y-%m-%d %H:%M"))

;; Templates available only in Org Mode:
org-mode

(todo "TODO: " p)
(checklist "[ ] " p)
(meeting "## Meeting: " p n
         "Date: " (format-time-string "%Y-%m-%d") n
         "Attendees: " (p "Names") n
         "- " q)


;; Templates available in go mode
go-mode go-ts-mode

(method "func (" (p (z-re-backward "func (\\([^()]*\\))" 1)) ") "
      (p "Method") "(" (p "args") ") " (p "bool") " {" n>
      q n
      "}")
