;;; aoc.el --- Advent of Code helpers -*- lexical-binding: t; -*-

;;; Commentary:
;; Open the solution, input, example or puzzle page for the AoC day of the
;; current buffer.  The day comes from the file name (dayNN); when there is
;; none, the commands ask for it.

;;; Code:

(defvar aoc-root (expand-file-name "~/projects/advent-of-code/2026/c++/")
  "Root of the AoC C++ project, where the ./aoc script lives.")

(defvar aoc-year 2026
  "Advent of Code year, used for the puzzle URL.")

(defun aoc--day-from-buffer ()
  "Return the day of the current buffer's file as a two-digit string, or nil.
Examples: src/day03.cpp -> \"03\", inputs/day02.2.in -> \"02\", *scratch* -> nil."
  (let ((name (buffer-file-name)))
    (when (and name (string-match "day\\([0-9][0-9]\\)" name))
      (match-string 1 name))))

(defun aoc--day ()
  "Day of the current buffer, or ask for it (default: today's date)."
  (or (aoc--day-from-buffer)
      (format "%02d" (read-number "AoC day: "
                                  (decoded-time-day (decode-time))))))

(defun aoc--find (fmt)
  "Open the file FMT (with %s for the day) relative to `aoc-root'."
  (find-file (expand-file-name (format fmt (aoc--day)) aoc-root)))

(defun aoc-open-solution ()
  "Open the solution source for the current AoC day."
  (interactive)
  (aoc--find "src/day%s.cpp"))

(defun aoc-open-input ()
  "Open the puzzle input for the current AoC day."
  (interactive)
  (aoc--find "inputs/day%s.in"))

(defun aoc-open-example ()
  "Open the example input for the current AoC day."
  (interactive)
  (aoc--find "examples/day%s.in"))

(defun aoc-open-problem ()
  "Open the puzzle page for the current AoC day in a browser."
  (interactive)
  (browse-url (format "https://adventofcode.com/%d/day/%d"
                      aoc-year (string-to-number (aoc--day)))))

(provide 'aoc)
;;; aoc.el ends here
