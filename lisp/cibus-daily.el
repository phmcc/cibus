;;; cibus-daily.el --- Daily logs for Cibus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; Author: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Maintainer: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; URL: https://codefloe.com/phmcc/cibus
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The daily log: the buffer that shows a day, with the totals of its
;; nutrients against the goals in force and its entries by meal; body
;; weight, and goals.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cibus-core)
(require 'cibus-schema)
(require 'cibus-food)
(require 'cibus-intake)
(require 'cibus-recipe)

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-details-mode-map)
(defvar tabularium-details-width)

;;; * 1 Daily Logs

(defvar-local cibus-daily--all nil
  "Non-nil when the daily buffer shows every nutrient, not only those tracked.")

(defvar cibus-daily-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabularium-details-mode-map)
    ;; Logging.
    (define-key map (kbd "L") #'cibus-log-food)
    (define-key map (kbd "N") #'cibus-new-food)
    (define-key map (kbd "S") #'cibus-scan)
    (dotimes (i 10)
      (define-key map (kbd (number-to-string i)) #'cibus-scan))
    (define-key map (kbd "/") #'cibus-search)
    (define-key map (kbd "R") #'cibus-recipe)
    (define-key map (kbd "G") #'cibus-set-goal)
    ;; The entry at point, with the keys a Tabularium view has for rows.
    (define-key map (kbd "RET") #'cibus-daily-edit-entry)
    (define-key map (kbd "M") #'cibus-daily-set-meal)
    (define-key map (kbd "Q") #'cibus-daily-set-amount)
    (define-key map (kbd "+") #'cibus-daily-duplicate)
    (define-key map (kbd "x") #'cibus-daily-remove)
    (define-key map (kbd "D") #'cibus-daily-delete)
    (define-key map (kbd "X") #'cibus-daily-expunge)
    (define-key map (kbd "C-/") #'cibus-undo)
    (define-key map (kbd "C-_") #'cibus-undo)
    (define-key map (kbd "C-x u") #'cibus-undo)
    (define-key map (kbd "C-?") #'cibus-redo)
    (define-key map (kbd "C-S-/") #'cibus-redo)
    (define-key map (kbd "M-_") #'cibus-redo)
    (define-key map (kbd "n") #'cibus-next-entry)
    (define-key map (kbd "p") #'cibus-previous-entry)
    (define-key map (kbd "TAB") #'cibus-next-entry)
    (define-key map (kbd "<backtab>") #'cibus-previous-entry)
    (define-key map [remap next-line] #'cibus-next-entry)
    (define-key map [remap previous-line] #'cibus-previous-entry)
    (define-key map (kbd "m") #'cibus-mark)
    (define-key map (kbd "U") #'cibus-unmark-all)
    ;; The day.
    (define-key map (kbd "]") #'cibus-daily-next-day)
    (define-key map (kbd "[") #'cibus-daily-previous-day)
    (define-key map (kbd "}") #'cibus-daily-next-week)
    (define-key map (kbd "{") #'cibus-daily-previous-week)
    (define-key map (kbd "t") #'cibus-daily-today)
    (define-key map (kbd "'") #'cibus-daily-goto-day)
    (define-key map (kbd "W") #'cibus-daily-weigh)
    (define-key map (kbd "v") #'cibus-daily-toggle-all)
    (define-key map (kbd "O") #'cibus-daily-open)
    (define-key map (kbd "g") #'cibus-refresh-buffer)
    (define-key map (kbd "=") #'cibus-refresh-buffer)
    map)
  "Keymap for `cibus-daily-mode'.")

(define-derived-mode cibus-daily-mode tabularium-details-mode "Cibus"
  "Major mode of the daily buffer: a day's intake against its goals.
\\{cibus-daily-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-details-refresh))))

;;;###autoload (autoload 'cibus-daily "cibus" nil t)
(defun cibus-daily (&optional day)
  "Show the intake of DAY, today by default, against the goals in force.
DAY is a time on the day.  Interactively, with a prefix argument, the
day is read from the calendar."
  (interactive
   (list (when current-prefix-arg
           (cibus--read-day))))
  (cibus--ensure-loaded)
  (let ((buffer (get-buffer-create "*Cibus Daily*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'cibus-daily-mode)
        (cibus-daily-mode))
      (setq cibus-daily--day (cibus--noon day)
            cibus--marks nil)
      (tabularium-details-set-renderer #'cibus-daily--render)
      (let ((inhibit-read-only t))
        (cibus-daily--render))
      (goto-char (point-min))
      (cibus--goto-line))
    (cibus--show-details buffer)
    (cibus--settle-point buffer)
    buffer))

(defun cibus--daily-buffer ()
  "Return the daily buffer to act on, as current: this buffer, or the one shown.
Outside a daily buffer, the daily buffer is shown, on the day it showed before,
or today."
  (if (derived-mode-p 'cibus-daily-mode)
      (current-buffer)
    (let ((old (get-buffer "*Cibus Daily*")))
      (cibus-daily (and old (buffer-local-value 'cibus-daily--day old))))))

(defun cibus-daily--show (day)
  "Show DAY, a time on it, in the daily buffer, after it has been shown if need be."
  (with-current-buffer (cibus--daily-buffer)
    (setq cibus-daily--day (cibus--noon day)
          cibus--marks nil)
    (tabularium-details-refresh)
    (goto-char (point-min))
    (cibus--goto-line)
    (cibus--settle-point (current-buffer))))

(defun cibus-daily--move (days)
  "Show the day DAYS after the daily buffer's day."
  (with-current-buffer (cibus--daily-buffer)
    (cibus-daily--show (time-add (or cibus-daily--day (cibus--noon)) (* days 86400)))))

;;;###autoload (autoload 'cibus-daily-next-day "cibus" nil t)
(defun cibus-daily-next-day (n)
  "Show the day N days after the day of the daily buffer.
Called from another buffer, the daily buffer is shown first."
  (interactive "p")
  (cibus-daily--move n))

;;;###autoload (autoload 'cibus-daily-previous-day "cibus" nil t)
(defun cibus-daily-previous-day (n)
  "Show the day N days before the day of the daily buffer.
Called from another buffer, the daily buffer is shown first."
  (interactive "p")
  (cibus-daily--move (- n)))

;;;###autoload (autoload 'cibus-daily-next-week "cibus" nil t)
(defun cibus-daily-next-week (n)
  "Show the day N weeks after the day of the daily buffer.
Called from another buffer, the daily buffer is shown first."
  (interactive "p")
  (cibus-daily--move (* 7 n)))

;;;###autoload (autoload 'cibus-daily-previous-week "cibus" nil t)
(defun cibus-daily-previous-week (n)
  "Show the day N weeks before the day of the daily buffer.
Called from another buffer, the daily buffer is shown first."
  (interactive "p")
  (cibus-daily--move (* -7 n)))

;;;###autoload (autoload 'cibus-daily-today "cibus" nil t)
(defun cibus-daily-today ()
  "Show today in the daily buffer, which is displayed if it is not shown."
  (interactive)
  (cibus-daily--show nil))

;;;###autoload (autoload 'cibus-daily-goto-day "cibus" nil t)
(defun cibus-daily-goto-day ()
  "Show a day read from the calendar in the daily buffer.
Called from another buffer, the daily buffer is shown first."
  (interactive)
  (let ((shown (and (derived-mode-p 'cibus-daily-mode) cibus-daily--day)))
    (cibus-daily--show (cibus--read-day shown))))

(defun cibus-daily-toggle-all ()
  "Toggle between all nutrients eaten or with goals and those shown daily."
  (interactive)
  (with-current-buffer (cibus--daily-buffer)
    (setq cibus-daily--all (not cibus-daily--all))
    (cibus--redraw)))

(defun cibus--entry-at-point ()
  "Return the key of the entry at point, or signal a `user-error'.
The entry is a row of the intake in a daily buffer, and an ingredient
in a recipe's buffer; a meal's line has none."
  (let ((key (cibus--line-key)))
    (if (integerp key)
        key
      (user-error (if (derived-mode-p 'cibus-recipe-mode)
                      "No ingredient at point"
                    "No entry at point")))))

(defun cibus--entry (id)
  "Return entry ID's food, amount, unit, and meal, as an alist."
  (car (cibus--select 'intake '(food_id food amount unit meal) "intake_id = ?" id)))

(defun cibus-daily-set-amount ()
  "Change the quantity of the entry at point, or of each marked entry.
On a meal's line, the quantity of each entry of the meal is changed."
  (interactive)
  (dolist (id (cibus--targets))
    (let* ((entry (cibus--entry id))
           (food (alist-get 'food_id entry))
           (amount (cibus--read-amount food
                                       (cons (cibus--round (cibus--number (alist-get 'amount entry)))
                                             (alist-get 'unit entry)))))
      (cibus--check-unit food (cdr amount))
      (cibus--update 'intake id `((amount . ,(car amount)) (unit . ,(cdr amount))))
      (message "%s" (cibus--logged-text id))))
  (setq cibus--marks nil)
  (cibus--refresh))

(defun cibus-daily-set-meal ()
  "Move the entry at point, or the marked entries, to another meal.
On a meal's line, every entry of the meal is moved."
  (interactive)
  (let* ((ids (cibus--targets))
         (meal (cibus--read-meal (alist-get 'meal (cibus--entry (car ids))))))
    (dolist (id ids)
      (cibus--update 'intake id `((meal . ,meal))))
    (setq cibus--marks nil)
    (cibus--refresh)))

(defun cibus-daily-remove ()
  "Remove the entry at point, or the marked entries, from the day.
On a meal's line, every entry of the meal is removed.  The foods
remain in the database."
  (interactive)
  (let* ((ids (cibus--targets))
         (first (alist-get 'food (cibus--entry (car ids)))))
    (tabularium-delete-rows (cibus--table 'intake) ids)
    (setq cibus--marks nil)
    (cibus--refresh)
    (message "%s" (if (cdr ids)
                      (format "Removed %d entries" (length ids))
                    (format-message "Removed `%s'" first)))))

(defun cibus-daily-delete ()
  "Remove the entry at point, or the marked entries, and their unused foods.
This lies between \\<cibus-daily-mode-map>\\[cibus-daily-remove], which keeps the foods, and \\[cibus-daily-expunge],
which deletes them with everything that refers to them.  A food is
deleted, with the user's consent, when no other entry and no
ingredient refers to it and it records no recipe.  On a meal's line,
every entry of the meal is removed."
  (interactive)
  (let* ((ids (cibus--targets))
         (foods (delete-dups (mapcar (lambda (id) (alist-get 'food_id (cibus--entry id)))
                                     ids)))
         (unused (cibus--ask-delete-foods (cibus--foods-used-only-by foods 'intake ids))))
    (tabularium-delete-rows (cibus--table 'intake) ids)
    (when unused
      (tabularium-delete-rows (cibus--table 'foods) unused))
    (setq cibus--marks nil)
    (cibus--refresh)
    (message "Deleted %d entr%s%s" (length ids) (if (cdr ids) "ies" "y")
             (if unused (format " and %d food%s" (length unused) (if (cdr unused) "s" "")) ""))))

(defun cibus-daily-expunge ()
  "Delete the food of the entry at point, or of each marked entry.
Every entry of the intake, on any day, and every ingredient of any
recipe that refers to such a food is deleted with it, once the user
has agreed; the prompt gives their numbers.  On a meal's line, the
foods of every entry of the meal are deleted."
  (interactive)
  (cibus--expunge-food
   (delete-dups (mapcar (lambda (id) (alist-get 'food_id (cibus--entry id)))
                        (cibus--targets))))
  (setq cibus--marks nil))

(defun cibus-daily-duplicate ()
  "Log the entry at point, or each marked entry, once more on the day shown.
Each copy has the food and quantity of its original.  Its meal is the
meal of the hour when the day shown is today, and the meal of the
original on any other day.  On a meal's line, every entry of the meal
is copied.  Return the key of the last new entry."
  (interactive)
  (let ((day (cibus--daily-day))
        (ids (cibus--targets))
        (last nil))
    (setq cibus--marks nil)
    (cibus--call-deferring
     (lambda ()
       (dolist (id ids)
         (let ((entry (cibus--entry id)))
           (setq last (cibus-log (alist-get 'food_id entry)
                                 (cibus--number (alist-get 'amount entry))
                                 (alist-get 'unit entry)
                                 (if (equal (cibus--date day) (cibus--date nil))
                                     (cibus--meal-now)
                                   (alist-get 'meal entry))
                                 day))))))
    last))

(defun cibus-daily-edit-entry ()
  "Open the entry at point in its form."
  (interactive)
  (cibus--edit-row 'intake (cibus--entry-at-point)))

(defun cibus-daily-open ()
  "Show the intake in Tabularium's view, with point on the entry at point.
The view is shown as `cibus-database-view' shows it."
  (interactive)
  (let ((id (and (derived-mode-p 'cibus-daily-mode)
                 (integerp (cibus--line-key))
                 (cibus--line-key))))
    (cibus-database-view 'intake)
    (when id
      (tabularium-view-goto-id id))))

;;; ** 1.1 Weight

(defconst cibus--kg-per-lb 0.45359237
  "Kilograms in a pound.")

(defun cibus--weight-unit ()
  "Return the unit body weight is shown in, \"lb\" or \"kg\".
As `cibus-weight-unit' says."
  (or cibus-weight-unit (if (eq cibus-label-standard 'eu) "kg" "lb")))

(defun cibus--in-weight-unit (kg)
  "Return KG, a body weight, in the unit it is shown in."
  (if (equal (cibus--weight-unit) "lb") (/ kg cibus--kg-per-lb) kg))

(defun cibus--weight-text (kg)
  "Return KG, a body weight, as text in the unit it is shown in."
  (format "%.1f %s" (cibus--in-weight-unit kg) (cibus--weight-unit)))

(defun cibus--parse-body-weight (text)
  "Return TEXT read as a body weight in kilograms, or nil when it is none.
A number alone is in the unit body weight is shown in; lb or kg may
follow it."
  (when (string-match "\\`[ \t]*\\([0-9]*\\.?[0-9]+\\)[ \t]*\\([[:alpha:]]*\\)[ \t]*\\'"
                      text)
    (let ((number (string-to-number (match-string 1 text)))
          (unit (pcase (downcase (match-string 2 text))
                  ("" (cibus--weight-unit))
                  ((or "lb" "lbs" "pound" "pounds") "lb")
                  ((or "kg" "kgs" "kilogram" "kilograms") "kg"))))
      (when (and unit (> number 0))
        (if (equal unit "lb") (* number cibus--kg-per-lb) number)))))

(defun cibus--body-weight (date)
  "Return the body weight logged on DATE, in kilograms, or nil."
  (cibus--number (caar (cibus--query 'weights
                                     (format "SELECT weight_kg FROM %s WHERE weighed_on = ?"
                                             (cibus--sql-table 'weights))
                                     date))))

(defun cibus--weight-before (date)
  "Return (DATE KG), the last body weight logged before DATE, or nil."
  (pcase-let ((`(,on ,kg) (car (cibus--query 'weights
                                             (format "SELECT weighed_on, weight_kg FROM %s \
WHERE weighed_on < ? ORDER BY weighed_on DESC LIMIT 1" (cibus--sql-table 'weights))
                                             date))))
    (and on (cibus--number kg) (list on (cibus--number kg)))))

(defun cibus--read-body-weight (default)
  "Read a body weight, DEFAULT, in kilograms, for nothing typed; return kilograms."
  (let ((shown (and default (cibus--weight-text default))))
    (catch 'done
      (while t
        (let* ((text (string-trim (read-string (cibus--prompt "Weight (%s)%s: "
                                                              (cibus--weight-unit)
                                                              (if shown (format " [%s]" shown) "")))))
               (kg (if (and (string-empty-p text) default)
                       default
                     (cibus--parse-body-weight text))))
          (if kg
              (throw 'done kg)
            (message "Weight: 180.4, 180.4 lb, or 81.8 kg")
            (sit-for 1)))))))

;;;###autoload (autoload 'cibus-daily-weigh "cibus" nil t)
(defun cibus-daily-weigh (kg &optional day)
  "Log KG kilograms as the body weight of DAY, today by default.
DAY is a time on the day: interactively, that of the daily buffer when
called from one.  A weight logged for the day already is replaced.
Interactively, the weight is read in the unit of `cibus-weight-unit',
or in lb or kg written after the number, the weight of the day, or
else the last weight before it, being offered.  The command is
available only while `cibus-track-weight' is non-nil."
  (interactive
   (progn
     (unless cibus-track-weight
       (user-error "Weight tracking is off"))
     (let* ((day (cibus--daily-day))
            (date (cibus--date day)))
       (list (cibus--read-body-weight (or (cibus--body-weight date)
                                          (nth 1 (cibus--weight-before date))))
             day))))
  (cibus--ensure-writable 'weights "log weight")
  (let* ((date (cibus--date day))
         (kg (/ (round (* kg 1000)) 1000.0))
         (same (caar (cibus--query 'weights (format "SELECT weight_id FROM %s WHERE weighed_on = ?"
                                                    (cibus--sql-table 'weights))
                                   date))))
    (if same
        (cibus--update 'weights same `((weight_kg . ,kg)))
      (cibus--insert 'weights `((weighed_on . ,date) (weight_kg . ,kg))))
    (cibus--refresh)
    (message "Logged weight %s for %s" (cibus--weight-text kg) (cibus--for-day date))))

(defun cibus--weight-line (date)
  "Return the daily buffer's line of the body weight of DATE.
Beside it the change since the last weight before it, or that weight
when DATE has none."
  (let ((kg (cibus--body-weight date))
        (before (cibus--weight-before date))
        (minus (if (char-displayable-p ?−) "−" "-")))
    (concat
     "  "
     (cond
      (kg (concat (cibus--weight-text kg)
                  (if before
                      (let ((change (- (cibus--in-weight-unit kg)
                                       (cibus--in-weight-unit (nth 1 before)))))
                        (propertize (format "   %s%.1f %s since %s"
                                            (if (< change -0.05) minus "+")
                                            (abs change) (cibus--weight-unit)
                                            (cibus--day-name (car before)))
                                    'face 'shadow))
                    "")))
      (before (propertize (format "Not weighed (%s on %s)"
                                  (cibus--weight-text (nth 1 before))
                                  (cibus--day-name (car before)))
                          'face 'shadow))
      (t (propertize "Not weighed" 'face 'shadow))))))

;;; ** 1.2 Goals

;;;###autoload (autoload 'cibus-set-goal "cibus" nil t)
(defun cibus-set-goal (nutrient kind amount &optional day)
  "Set a goal of KIND for NUTRIENT, of AMOUNT, in force from DAY.
The goal is in force on DAY and on every later day, until a goal for
NUTRIENT set on a later day supersedes it.  A goal for NUTRIENT set on
DAY already is replaced, and one set on an earlier day remains in
force before DAY.  DAY is a time on the day: interactively, that of
the daily buffer when called from one, and today otherwise.

NUTRIENT is a column of `cibus-nutrients'.  KIND is one of:
- \"target\", an amount to approach, as of energy: met within
  `cibus-target-margin' of it on either side, and exceeded beyond;
- \"minimum\", an amount to reach, as of protein or fiber: met once
  reached, and never exceeded;
- \"maximum\", an amount not to exceed, as of sodium or saturated fat:
  met below it, near it within `cibus-target-margin' below, and
  exceeded above it.
AMOUNT is positive, or, for a maximum, zero or positive.
Interactively, each is asked for, the nutrients with a goal in force
on the day being offered first."
  (interactive
   (let* ((day (cibus--daily-day))
          (goals (mapcar #'car (cibus--goals (cibus--date day))))
          (nutrients (cibus--nutrients))
          (ordered (append (seq-filter (lambda (n) (member (symbol-name n) goals)) nutrients)
                           (seq-remove (lambda (n) (member (symbol-name n) goals)) nutrients)))
          (choices (mapcar (lambda (n) (cons (format "%s (%s)" (cibus--label n) (cibus--unit n))
                                             n))
                           ordered))
          (nutrient (cdr (assoc (completing-read
                                 (cibus--prompt "Goal for: ")
                                 (lambda (string pred action)
                                   (if (eq action 'metadata)
                                       '(metadata (display-sort-function . identity)
                                                  (cycle-sort-function . identity))
                                     (complete-with-action action (mapcar #'car choices)
                                                           string pred)))
                                 nil t)
                                choices)))
          (kind (downcase (cibus--choose "Goal type: " '("Target" "Minimum" "Maximum")))))
     (list nutrient kind
           (read-number (cibus--prompt "%s of %s (%s): " (capitalize kind)
                                       (downcase (cibus--label nutrient))
                                       (cibus--unit nutrient)))
           day)))
  (unless (member kind '("target" "minimum" "maximum"))
    (user-error "Invalid goal type: %s" kind))
  ;; A maximum of none, as of trans fat, is a goal; a target or a
  ;; minimum of none is not.
  (unless (and (numberp amount)
               (if (equal kind "maximum") (>= amount 0) (> amount 0)))
    (user-error "Invalid %s: %s" kind amount))
  (let* ((date (cibus--date day))
         (same (mapcar #'car (cibus--query 'goals
                                           (format "SELECT goal_id FROM %s \
WHERE nutrient = ? AND since = ?" (cibus--sql-table 'goals))
                                           (symbol-name nutrient) date))))
    (when same
      (tabularium-delete-rows (cibus--table 'goals) same))
    (cibus--insert 'goals `((nutrient . ,(symbol-name nutrient)) (kind . ,kind)
                            (amount . ,amount) (since . ,date)))
    (cibus--refresh)
    (message "Set a %s of %s %s for %s" kind
             (cibus--amount amount (cibus--unit nutrient))
             (cibus--unit nutrient) (downcase (cibus--label nutrient)))))

(defun cibus--goals (date)
  "Return the goals in force on DATE, as (NUTRIENT KIND AMOUNT) lists.
A nutrient's goal is the one set most recently on or before DATE."
  (let ((seen '())
        (out '()))
    (dolist (row (cibus--query
                  'goals
                  (format "SELECT nutrient, kind, amount FROM %s WHERE since <= ? \
ORDER BY since DESC, goal_id DESC" (cibus--sql-table 'goals))
                  date))
      (unless (member (car row) seen)
        (push (car row) seen)
        (when (cibus--number (nth 2 row))
          (push (list (car row) (nth 1 row) (cibus--number (nth 2 row))) out))))
    out))

(defun cibus--bar-face (kind ratio)
  "Return the face of a bar at RATIO of a goal of KIND."
  (let ((margin cibus-target-margin))
    (pcase kind
      ("maximum" (cond ((> ratio 1.0) 'cibus-bar-over)
                       ((>= ratio (- 1 margin)) 'cibus-bar-near)
                       (t 'cibus-bar-met)))
      ("minimum" (if (>= ratio 1.0) 'cibus-bar-met 'cibus-bar))
      (_ (cond ((> ratio (+ 1 margin)) 'cibus-bar-over)
               ((>= ratio (- 1 margin)) 'cibus-bar-met)
               (t 'cibus-bar))))))

(defun cibus--bar (ratio face width)
  "Return a bar RATIO of WIDTH columns long, in FACE, over its track.
Drawn in eighths of a column where the frame can show block elements,
and in ASCII where it cannot.  A bar past its goal is drawn full."
  (let* ((blocks (cl-every #'char-displayable-p '(?█ ?▏ ?░)))
         (eighths (round (* (min (max ratio 0) 1) width 8)))
         (full (/ eighths 8))
         (part (if blocks (% eighths 8) 0))
         (used (+ full (if (> part 0) 1 0))))
    (concat (propertize (concat (make-string full (if blocks ?█ ?#))
                                (if (> part 0) (string (aref "▏▎▍▌▋▊▉" (1- part))) ""))
                        'face face)
            (propertize (make-string (- width used) (if blocks ?░ ?.))
                        'face 'shadow))))

;;; ** 1.3 Drawing

(defun cibus--totals (entries nutrients)
  "Return the NUTRIENTS of ENTRIES summed, as (COLUMN . AMOUNT) pairs."
  (mapcar (lambda (n)
            (cons n (apply #'+ (delq nil (mapcar (lambda (e) (cibus--number (alist-get n e)))
                                                 entries)))))
          nutrients))

(defun cibus--total-text (nutrient total goal)
  "Return what the daily buffer line of NUTRIENT gives of TOTAL, eaten.
Against GOAL, (NUTRIENT KIND AMOUNT), when it has one: \"1,240 / 2,000
kcal\", a minimum marked ≥ and a maximum ≤."
  (let* ((unit (cibus--unit nutrient))
         (eaten (cibus--amount total unit)))
    (if (null goal)
        (concat eaten " " unit)
      (pcase-let ((`(,_ ,kind ,amount) goal))
        (format "%s / %s%s %s" eaten
                (pcase kind
                  ("minimum" (if (char-displayable-p ?≥) "≥" ">="))
                  ("maximum" (if (char-displayable-p ?≤) "≤" "<="))
                  (_ ""))
                (cibus--amount amount unit) unit)))))

(defun cibus--nutrient-line (nutrient total goal widths)
  "Return the daily buffer line of NUTRIENT, TOTAL eaten, against GOAL.
GOAL is (NUTRIENT KIND AMOUNT), or nil for a nutrient without one.
WIDTHS is (LABEL TOTAL BAR), the columns of its label, of what it gives
of TOTAL, and of its bar: the bar takes what the line has left."
  (pcase-let* ((`(,label-width ,total-width ,bar-width) widths)
               (label (truncate-string-to-width (cibus--label nutrient) label-width
                                                nil ?\s "…"))
               (text (cibus--total-text nutrient total goal))
               (shown (concat (make-string (max 0 (- total-width (string-width text))) ?\s)
                              text)))
    (if (null goal)
        (format "  %s   %s" label shown)
      (let* ((amount (nth 2 goal))
             ;; A maximum of none is passed by any amount at all.
             (ratio (cond ((> amount 0) (/ total (float amount)))
                          ((> total 0) 2.0)
                          (t 0.0))))
        (format "  %s   %s   %s %4s" label shown
                (cibus--bar ratio (cibus--bar-face (nth 1 goal) ratio) bar-width)
                (if (> amount 0) (format "%d%%" (min 999 (round (* 100 ratio)))) ""))))))

(defun cibus--entry-lines (entries goal)
  "Insert ENTRIES under the meals they are logged at, each a line naming its row.
A line for each meal of the intake table, whether anything is logged at
it or not, and for any other meal entries name: the meal, its share of
GOAL, the energy goal in force as (NUTRIENT KIND AMOUNT), when there is
one, and its energy.  Under it a line for each of its entries: food,
quantity, and energy, three columns apart, within the box's margins,
the food taking what the others leave.  Point stops at each line: on a
meal's, the commands for entries act on its entries, and food logged
is offered that meal."
  (let* ((choices (cibus--meal-choices))
         (food-width (max 16 (- tabularium-details-width 4 2 3 12 3 12)))
         (kcal-of (lambda (e) (or (cibus--number (alist-get 'kcal e)) 0)))
         (others (seq-uniq (seq-remove (lambda (m) (member m choices))
                                       (mapcar (lambda (e) (alist-get 'meal e)) entries))))
         (amount (nth 2 goal))
         (counts (cibus--food-counts (mapcar (lambda (e) (alist-get 'food_id e)) entries))))
    (dolist (meal (append choices others))
      (let* ((group (seq-filter (lambda (e) (equal (alist-get 'meal e) meal)) entries))
             (kcal (apply #'+ (mapcar kcal-of group)))
             (title (cibus--meal-title meal))
             (share (if (and group amount (> amount 0))
                        (format " [%d%%]" (round (* 100 (/ kcal amount))))
                      ""))
             (total (if group (format "%7s kcal" (cibus--amount kcal "kcal")) ""))
             (gap (max 1 (- tabularium-details-width 4
                            (string-width title) (string-width share) (string-width total)))))
        (insert (propertize (concat "  "
                                    (propertize title 'face (if group 'bold 'shadow))
                                    (propertize share 'face 'cibus-meal-percentage)
                                    (if group (make-string gap ?\s) "")
                                    (propertize total 'face 'bold))
                            'cibus-line (cons 'meal meal))
                "\n")
        (dolist (e group)
          (insert (propertize (format "    %s   %12s   %7s kcal"
                                      (truncate-string-to-width (or (alist-get 'food e) "")
                                                                food-width nil ?\s "…")
                                      (cibus--amount-text (alist-get 'amount e)
                                                          (alist-get 'unit e)
                                                          (alist-get (alist-get 'food_id e)
                                                                     counts nil nil #'equal))
                                      (cibus--amount (funcall kcal-of e) "kcal"))
                              'cibus-line (alist-get 'intake_id e))
                  "\n"))))))

(defun cibus-daily--render ()
  "Draw the daily buffer of `cibus-daily--day' here."
  (cibus--sync-servings)
  (let* ((date (cibus--date cibus-daily--day))
         (goals (cibus--goals date))
         ;; Only the nutrients drawn are read: each is computed from the
         ;; entry's food, and reading all of them costs tenfold.
         (read (if cibus-daily--all (cibus--nutrients) (cibus--shown)))
         (entries (cibus--select 'intake
                                 (delete-dups
                                  (append '(intake_id meal food_id food amount unit kcal)
                                          read))
                                 "logged = ?" date))
         (totals (cibus--totals entries read))
         (nutrients (if cibus-daily--all
                        ;; Every nutrient the day holds, and every one with a goal.
                        (seq-filter (lambda (n)
                                      (or (assoc (symbol-name n) goals)
                                          (not (zerop (alist-get n totals)))))
                                    read)
                      read))
         ;; The label and the total as narrow as what they hold, three
         ;; columns apart, and the bar the rest of the line, within the
         ;; box's margins.
         (room (- tabularium-details-width 4))
         (label-width (min 20 (apply #'max 6 (mapcar (lambda (n) (string-width (cibus--label n)))
                                                     nutrients))))
         (total-width (apply #'max 1 (mapcar (lambda (n)
                                               (string-width
                                                (cibus--total-text n (alist-get n totals)
                                                                   (assoc (symbol-name n) goals))))
                                             nutrients)))
         (widths (list label-width total-width
                       (max 10 (- room label-width 3 total-width 3 1 4))))
         (map (current-local-map)))
    (tabularium-details-begin
     (concat (format-time-string "%A, %B %-d, %Y" cibus-daily--day)
             (if (equal date (cibus--date (current-time))) " (today)" "")))
    (tabularium-details-section (if cibus-daily--all "All nutrients" "Tracked nutrients"))
    (dolist (n nutrients)
      (insert (cibus--nutrient-line n (alist-get n totals)
                                    (assoc (symbol-name n) goals) widths)
              "\n"))
    (when cibus-track-weight
      (tabularium-details-section "Weight")
      (insert (cibus--weight-line date) "\n"))
    (tabularium-details-section (format "Food entries (%d)" (length entries)))
    (cibus--entry-lines entries (assoc "kcal" goals))
    (insert "\n" (tabularium-details-footer) "\n"
            (tabularium-hint-line map
                                  '("Log" (cibus-log-food "L"))
                                  '("New" (cibus-new-food "N"))
                                  '("Scan" (cibus-scan "S") (cibus-scan "0" "0-9"))
                                  '("Search" (cibus-search "/"))
                                  '("Recipe" (cibus-recipe "R"))
                                  '("Goal" (cibus-set-goal "G")))
            (tabularium-hint-line map
                                  '("Item ↓/↑" (cibus-next-entry "TAB")
                                    (cibus-previous-entry "<backtab>" "S-TAB"))
                                  '("Edit" (cibus-daily-edit-entry "RET"))
                                  '("Meal" (cibus-daily-set-meal "M"))
                                  '("Quantity" (cibus-daily-set-amount "Q")))
            (tabularium-hint-line map
                                  '("Mark" (cibus-mark "m"))
                                  '("Duplicate" (cibus-daily-duplicate "+"))
                                  '("Remove" (cibus-daily-remove "x"))
                                  '("Delete" (cibus-daily-delete "D"))
                                  '("Expunge" (cibus-daily-expunge "X")))
            (tabularium-hint-line map
                                  '("Day ←/→" (cibus-daily-previous-day "[")
                                    (cibus-daily-next-day "]"))
                                  '("Week ←/→" (cibus-daily-previous-week "{")
                                    (cibus-daily-next-week "}"))
                                  '("Today" (cibus-daily-today "t"))
                                  '("Date" (cibus-daily-goto-day "'")))
            (apply #'tabularium-hint-line map
                   (append (and cibus-track-weight '(("Weight" (cibus-daily-weigh "W"))))
                           '(("View nutrients" (cibus-daily-toggle-all "v"))
                             ("Open database" (cibus-daily-open "O")))))
            (tabularium-hint-line map
                                  '("Quit" (quit-window "q"))
                                  '("Refresh" (cibus-refresh-buffer "g")
                                    (cibus-refresh-buffer "="))
                                  '("Undo/redo" (cibus-undo "C-/") (cibus-redo "C-?"))))
    (cibus--paint-marks)))

(provide 'cibus-daily)

;;; cibus-daily.el ends here
