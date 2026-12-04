;;; cibus-intake.el --- Intake for Cibus  -*- lexical-binding: t; -*-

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

;; The intake: the days and meals of entries, the logging of foods by
;; name, by search, and by barcode, and what the buffers of Cibus
;; share: the lines of their entries, marks, and redrawing.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cibus-core)
(require 'cibus-food)

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-date-format)

;; Of the libraries that this file requires where it first needs them.
(declare-function org-read-date "org" (&optional with-time to-time from-string
                                                 prompt default-time default-input
                                                 inactive))

;; Defined in modules that load after this one.
(declare-function cibus--recipe-sync "cibus-recipe")

;;; * 1 Intake

(defvar-local cibus-daily--day nil
  "The day the daily buffer shows, as a time at its noon.")

(defun cibus--noon (&optional time)
  "Return noon of the day of TIME, now by default."
  (let ((d (decode-time time)))
    (encode-time (list 0 0 12 (decoded-time-day d) (decoded-time-month d)
                       (decoded-time-year d) nil -1 nil))))

(defun cibus--read-day (&optional default)
  "Read a day from the calendar, DEFAULT, a time, by default; return a time on it.
As Org reads a date, which is loaded for it."
  (require 'org)
  (cibus--noon (org-read-date nil t nil (cibus--prompt "Day: ") default)))

(defun cibus--meal-title (meal)
  "Return MEAL as a heading names it: its first letter capitalized.
Only the first, as \"Snack(s)\" is."
  (if (cibus--blank-p meal)
      "Other"
    (concat (upcase (substring meal 0 1)) (substring meal 1))))

(defun cibus--date (time)
  "Return the day of TIME as Tabularium writes a date."
  (format-time-string tabularium-date-format time))

(defun cibus--day-name (date)
  "Return DATE as a sentence begins with it: Today, or its weekday and day."
  (if (equal date (cibus--date (current-time)))
      "Today"
    (format-time-string "%a %b %-d" (date-to-time (concat date " 12:00:00")))))

(defun cibus--for-day (date)
  "Return DATE as a message ends with it: today, or its weekday and day."
  (if (equal date (cibus--date (current-time)))
      "today"
    (cibus--day-name date)))

(defun cibus--meal-choices ()
  "Return the meal choices of the intake table."
  (cibus--ensure-loaded)
  (plist-get (tabularium-schema-column 'meal (cibus--table 'intake)) :choice))

(defun cibus--meal-at (hour)
  "Return the meal `cibus-meals' places at HOUR."
  (cdr (or (car (last (seq-filter (lambda (m) (<= (car m) hour)) cibus-meals)))
           (car (last cibus-meals)))))

(defun cibus--meal-choice (meal)
  "Return the meal choice of the intake table that MEAL stands for, or nil.
MEAL itself; or else, ignoring case, the choice it begins, or begins
with, as \"snack\" stands for \"snack(s)\"."
  (let ((choices (cibus--meal-choices))
        (m (downcase meal)))
    (or (car (member meal choices))
        (seq-find (lambda (c) (string-prefix-p m (downcase c))) choices)
        (seq-find (lambda (c) (string-prefix-p (downcase c) m)) choices))))

(defun cibus--meal-now ()
  "Return the meal of the hour, as a meal choice of the intake table.
`cibus-meals' names it, and `cibus--meal-choice' finds its choice: a
setting kept from an earlier Cibus, whose meals were named otherwise,
still names one."
  (let ((meal (cibus--meal-at (decoded-time-hour (decode-time)))))
    (or (cibus--meal-choice meal)
        (user-error "Invalid meal in `cibus-meals': %s" meal))))

(defun cibus--meal (&optional default)
  "Return the meal to log food at: asked for, or by the hour.
As `cibus-meal-by-hour' says; DEFAULT is offered, or taken without
asking: by default the meal at point in a daily buffer, or else the
meal of the hour."
  (if cibus-meal-by-hour
      (or default (cibus--default-meal))
    (cibus--read-meal default)))

(defun cibus--default-meal ()
  "Return the meal food is logged at by default.
That of the meal's line at point in a daily buffer, or the meal of the
hour."
  (or (cibus--meal-at-point) (cibus--meal-now)))

(defun cibus--read-meal (&optional default)
  "Read a meal, DEFAULT by default, and return its choice in the intake table.
The meals are offered as headings name them, as Breakfast.  DEFAULT is
by default the meal at point in a daily buffer, or that of the hour."
  (let* ((choices (mapcar (lambda (m) (cons (cibus--meal-title m) m)) (cibus--meal-choices)))
         (title (cibus--meal-title (or default (cibus--default-meal))))
         (answer (completing-read (cibus--prompt "Meal [%s]: " title)
                                  (mapcar #'car choices) nil t nil nil title)))
    (or (cdr (assoc-string answer choices t))
        (user-error "Invalid meal: %s" answer))))

(defun cibus--daily-day ()
  "Return the day of the current daily buffer, or nil outside one."
  (and (derived-mode-p 'cibus-daily-mode) cibus-daily--day))

(defun cibus--typed-digit ()
  "Return the digit typed to run this command, as text, or nil.
A barcode scanned into a buffer begins with one."
  (let ((keys (this-command-keys-vector)))
    (and (= (length keys) 1)
         (characterp (aref keys 0))
         (<= ?0 (aref keys 0) ?9)
         (string (aref keys 0)))))

(defun cibus--logged-text (id)
  "Return what entry ID logged, as a line: food, quantity, meal, and day."
  (let ((row (car (cibus--select 'intake '(logged meal food_id food amount unit)
                                 "intake_id = ?" id))))
    (format-message "Logged `%s' (%s)%s for %s"
                    (alist-get 'food row)
                    (cibus--amount-text (alist-get 'amount row) (alist-get 'unit row)
                                        (cibus--food-count (alist-get 'food_id row)))
                    (if (cibus--blank-p (alist-get 'meal row))
                        ""
                      (concat " under " (alist-get 'meal row)))
                    (cibus--for-day (alist-get 'logged row)))))

;;;###autoload (autoload 'cibus-log "cibus")
(defun cibus-log (food amount unit meal &optional day)
  "Log AMOUNT of FOOD, in UNIT, at MEAL on DAY; return the key of the entry.
FOOD is the key of a food, UNIT is \"g\" or \"serving\", MEAL is a meal
choice of the intake table, and DAY is a time on the day, today when
nil.  A food that records a recipe is first brought up to date with
the recipe.  A `user-error' is signaled when FOOD cannot be logged in
UNIT: in servings without a serving size, or in grams when it is given
per serving and the weight of its serving is unknown.

This is the function by which every command logs food; it asks
nothing.  For the command, see `cibus-log-food'."
  (when-let* ((recipe (cibus--food-recipe food)))
    ;; A recipe changed since its food was last brought up to date.
    (cibus--recipe-sync recipe))
  (cibus--check-unit food unit)
  (let ((id (cibus--insert 'intake `((logged . ,(cibus--date (or day (current-time))))
                                     (meal . ,meal)
                                     (food_id . ,food)
                                     (amount . ,amount)
                                     (unit . ,unit)))))
    (cibus--refresh)
    (message "%s" (cibus--logged-text id))
    id))

(defun cibus--log-usual (food ask day &optional spec meal)
  "Log FOOD on DAY, in the amount of SPEC or as last time, at MEAL.
SPEC is an amount as text, as `cibus--resolve-amount' reads it.  With
ASK, the amount is asked for, SPEC or last time's offered.  Without
MEAL, the meal is asked for or taken from the hour, as
`cibus-meal-by-hour' says.  A number alone is in grams for a recipe, and
for any other food in the unit it would be logged in.  Return the key
of the entry."
  (let* ((usual (cibus--usual-amount food))
         (unit (and (cibus--food-recipe food) "g"))
         (given (and spec (not (string-empty-p spec))
                     (or (cibus--resolve-amount spec usual unit food)
                         (user-error "`%s' is not a quantity of `%s'" spec
                                     (cibus--food-text food)))))
         (amount (if ask
                     (cibus--read-amount food (or given usual) unit)
                   (or given usual))))
    (cibus-log food (car amount) (cdr amount) (or meal (cibus--meal)) day)))

(defun cibus--ask-amount-p (food)
  "Return non-nil when `cibus-log-food' is to ask how much of FOOD to log.
As `cibus-ask-amount' says."
  (pcase cibus-ask-amount
    ('always t)
    ('new-and-recipes (or (cibus--food-recipe food)
                          (null (cibus--last-amount 'intake food))))))

;;;###autoload (autoload 'cibus-log-food "cibus" nil t)
(defun cibus-log-food (food &optional ask day)
  "Log FOOD, the key of a food, on DAY; return the key of the entry.
Interactively, FOOD is read by name with completion, the foods eaten
most recently first, each annotated with the quantity last logged and
how long ago.  A barcode may be typed or scanned instead, and a name
that matches no food may be searched for online or entered from its
label.

The quantity is asked for as `cibus-ask-amount' specifies, with the
quantity last logged, or `cibus-default-amount', offered; with ASK,
interactively the prefix argument, it is asked for in every case.
The meal is asked for, or taken from the hour, as `cibus-meal-by-hour'
specifies.  DAY is a time on the day: interactively, that of the daily
buffer when called from one, and today otherwise."
  (interactive
   (progn
     (cibus--ensure-writable 'intake "log food")
     (let ((ask current-prefix-arg)
           (day (cibus--daily-day)))
       (list (cibus--read-food "Log food (name or barcode): " nil (cibus--log-then day))
             ask day))))
  (when (integerp food)
    (cibus--call-deferring
     (lambda () (cibus--log-usual food (or ask (cibus--ask-amount-p food)) day)))))

;;;###autoload (autoload 'cibus-search "cibus" nil t)
(defun cibus-search (words &optional day)
  "Search for a food by WORDS, add it if it is new, and log it on DAY.
The sources searched are those of `cibus-search-sources', and the
foods found are chosen among with completion, each annotated with its
source and its energy.  A food the database has already is logged as
that food.  The quantity is always asked for, the quantity last logged
or `cibus-default-amount' being offered, and the meal as
`cibus-meal-by-hour' specifies.  A food found without its energy may
instead be entered from its label, and is then logged once its form is
saved.  DAY is a time on the day: interactively, that of the daily
buffer when called from one, and today otherwise.  Return the key of
the entry, or nil."
  (interactive (list (cibus--read-words) (cibus--daily-day)))
  (cibus--ensure-writable 'intake "log food")
  (let ((food (cibus--search-food words (cibus--log-then day))))
    (cond ((integerp food)
           (cibus--log-usual food t day))
          ((null food) (user-error "No food chosen")))))

(defun cibus--split-scan (input)
  "Return INPUT as (BARCODE . AMOUNT): its barcode, and the rest."
  (let* ((words (split-string input))
         (barcode (seq-find #'cibus--barcode-p words)))
    (cons barcode (string-join (remove barcode words) " "))))

(defun cibus--scan-1 (input day ask &optional meal)
  "Log the food of INPUT's barcode on DAY, in the amount in INPUT, at MEAL.
With ASK, the amount is asked for; without MEAL, the meal is asked
for or taken from the hour, as `cibus-meal-by-hour' says.  Return the
key of the entry, or `form' when a form was opened for the food to be
entered from its label."
  (pcase-let ((`(,barcode . ,spec) (cibus--split-scan input)))
    (unless barcode
      (user-error "No barcode in `%s'" input))
    (unless (cibus--barcode-valid-p barcode)
      (user-error "Invalid barcode: %s" barcode))
    (unless (or (string-empty-p spec) (cibus--parse-amount spec "g"))
      (user-error "`%s' is not a quantity" spec))
    (let ((food (cibus--barcode-food barcode (cibus--log-then day spec))))
      (cond ((eq food 'form) 'form)
            ((null food) (user-error "Nothing logged for %s" barcode))
            (t (cibus--log-usual food
                                 (or ask (and (string-empty-p spec)
                                              (cibus--ask-amount-p food)))
                                 day spec meal))))))

;;;###autoload (autoload 'cibus-scan "cibus" nil t)
(defun cibus-scan (&optional ask initial)
  "Log foods by their barcodes, one after another, until an empty input.
Each barcode is scanned, or typed and ended with RET.  A product new
to the database is looked up in Open Food Facts and added, its brand
being asked for; a product Open Food Facts lacks may be entered from
its label.  The quantity of each is asked for as `cibus-ask-amount'
specifies, and with ASK, interactively the prefix argument, in every
case.  A quantity typed before a barcode, such as 250 g, 1.5 s for
servings, 2x for twice the usual quantity, or a number alone in the
usual unit, is logged without asking.

INITIAL begins the first barcode, as the digit that invoked the
command in a daily buffer does.  Called from a daily buffer, the foods
are logged on the day that buffer shows.  Their meal is asked for
once, after the last barcode, unless `cibus-meal-by-hour' is
non-nil.  The daily buffer is drawn once every question is answered."
  (interactive (list current-prefix-arg (cibus--typed-digit)))
  (cibus--ensure-writable 'intake "log food")
  (cibus--call-deferring
   (lambda ()
     (let ((day (cibus--daily-day))
           (now (cibus--default-meal))
           (logged '())
           (note nil))
       (catch 'done
         (while t
           (let ((input (string-trim
                         (read-string (cibus--prompt "%sBarcode%s: "
                                                     (if note (concat note "  ") "")
                                                     (if note ", or RET to stop" ""))
                                      initial))))
             (setq initial nil)
             (when (string-empty-p input)
               (throw 'done nil))
             (condition-case err
                 (let ((entry (cibus--scan-1 input day ask now)))
                   (when (eq entry 'form)
                     (throw 'done nil))
                   (push entry logged)
                   (setq note (cibus--scan-note entry)))
               (user-error (setq note (concat (error-message-string err) ".")))))))
       (when logged
         (let ((meal (if cibus-meal-by-hour now (cibus--read-meal now))))
           (unless (equal meal now)
             (dolist (id logged)
               (cibus--update 'intake id `((meal . ,meal))))
             (cibus--refresh))
           (message "%s" (if (cdr logged)
                             (format "Logged %d items under %s for %s" (length logged)
                                     meal
                                     (cibus--for-day (cibus--date day)))
                           (cibus--logged-text (car logged))))))))))

(defun cibus--scan-note (id)
  "Return a short note of what entry ID logged, for the next prompt."
  (let ((row (car (cibus--select 'intake '(food_id food amount unit) "intake_id = ?" id))))
    (format-message "Logged `%s' (%s)."
                    (alist-get 'food row)
                    (cibus--amount-text (alist-get 'amount row) (alist-get 'unit row)
                                        (cibus--food-count (alist-get 'food_id row))))))

;;;###autoload (autoload 'cibus-undo "cibus" nil t)
(defun cibus-undo ()
  "Undo the last change to the intake.
The change may be an entry logged, changed, or deleted, wherever it
was made: in the daily buffer, in a form, or in a view."
  (interactive)
  (cibus--with-table 'intake (tabularium-undo))
  (cibus--refresh))

;;;###autoload (autoload 'cibus-redo "cibus" nil t)
(defun cibus-redo ()
  "Redo the last change to the intake that was undone."
  (interactive)
  (cibus--with-table 'intake (tabularium-redo))
  (cibus--refresh))

;;; ** 1.1 Cibus's Buffers

(defun cibus--buffer-p (&optional buffer)
  "Return non-nil when BUFFER, the current one by default, is a Cibus buffer."
  (with-current-buffer (or buffer (current-buffer))
    (derived-mode-p 'cibus-daily-mode 'cibus-recipe-mode)))

(defun cibus--line-key (&optional pos)
  "Return the key of the line at POS, point by default, or nil.
Each line point stops at has one: an entry's key in a daily buffer, an
ingredient's in a recipe's, and (meal . MEAL) for the line of a meal."
  (get-text-property (save-excursion (goto-char (or pos (point))) (line-beginning-position))
                     'cibus-line))

(defun cibus--line-starts ()
  "Return the beginnings of the lines point stops at in this buffer, in order.
The lines of its entries, and of the meals they are logged at."
  (let ((starts '()))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (get-text-property (point) 'cibus-line)
          (push (point) starts))
        (forward-line 1)))
    (nreverse starts)))

(defun cibus--line-at-point ()
  "Return the key of the line at point, and its place among such lines.
As (KEY . INDEX), or nil on a line point does not stop at."
  (let ((key (cibus--line-key)))
    (when key
      (cons key (cl-position (line-beginning-position) (cibus--line-starts))))))

(defun cibus--goto-line (&optional key index)
  "Move to the line of KEY, or else to the line at INDEX, or to the first entry.
INDEX past the last line means the last.  The first entry, without
either, is the first line of an entry rather than of a meal: or, when
there is none, the line of the meal food would be logged at now.
Point is left where it is when there is no such line at all."
  (let ((starts (cibus--line-starts)))
    (when starts
      (goto-char
       (or (and key (seq-find (lambda (pos) (equal (cibus--line-key pos) key)) starts))
           (and index (nth (min index (1- (length starts))) starts))
           (seq-find (lambda (pos) (integerp (cibus--line-key pos))) starts)
           (and (derived-mode-p 'cibus-daily-mode)
                (seq-find (lambda (pos) (equal (cibus--line-key pos)
                                               (cons 'meal (cibus--meal-now))))
                          starts))
           (car starts))))))

(defun cibus-next-entry (&optional n)
  "Move to the Nth line after the line at point, wrapping around.
After the last line comes the first.  The lines are those at which
point stops: in a daily buffer, those of the entries and of the meals;
in a recipe's buffer, those of the ingredients.  From any other line,
the first step is to the next such line below it."
  (interactive "p")
  (let ((starts (cibus--line-starts))
        (n (or n 1)))
    (if (null starts)
        (message "No entries")
      (let* ((here (line-beginning-position))
             (index (or (cl-position here starts)
                        (if (> n 0)
                            (1- (or (cl-position-if (lambda (pos) (> pos here)) starts)
                                    (length starts)))
                          (or (cl-position-if (lambda (pos) (> pos here)) starts)
                              (length starts))))))
        (goto-char (nth (mod (+ index n) (length starts)) starts))))))

(defun cibus-previous-entry (&optional n)
  "Move to the Nth line before the line at point, wrapping around.
Before the first line comes the last.  See `cibus-next-entry'."
  (interactive "p")
  (cibus-next-entry (- (or n 1))))

(defun cibus--meal-at-point ()
  "Return the meal of the meal's line at point in a daily buffer, or nil.
Nil, too, on the line of a meal that is not a choice of the intake
table, as that of entries logged without a meal."
  (and (derived-mode-p 'cibus-daily-mode)
       (let ((key (cibus--line-key)))
         (and (consp key)
              (member (cdr key) (cibus--meal-choices))
              (cdr key)))))

(defun cibus--meal-entries ()
  "Return the keys of the entries under the meal's line at point, in order."
  (save-excursion
    (let ((ids '()))
      (forward-line 1)
      (while (and (not (eobp)) (integerp (cibus--line-key)))
        (push (cibus--line-key) ids)
        (forward-line 1))
      (nreverse ids))))

(defvar-local cibus--marks nil
  "The entries marked in this daily or recipe buffer, by their keys.")

(defun cibus-mark ()
  "Mark the entry at point, or unmark it; then move to the next line.
On a meal's line, the entries of the meal are marked, or unmarked when
all of them are marked already.  While any entry is marked, the
commands for entries act on the marked entries; otherwise they act on
the entry at point, or on the entries of the meal at point."
  (interactive)
  (let* ((key (or (cibus--line-key) (user-error "No entry at point")))
         (ids (if (integerp key) (list key) (cibus--meal-entries))))
    (unless ids
      (user-error "Nothing logged at %s" (cdr key)))
    (setq cibus--marks (if (cl-every (lambda (id) (member id cibus--marks)) ids)
                           (seq-difference cibus--marks ids)
                         (seq-union cibus--marks ids)))
    (cibus--paint-marks)
    (cibus-next-entry)))

(defun cibus-unmark-all ()
  "Unmark every entry of this buffer."
  (interactive)
  (setq cibus--marks nil)
  (cibus--paint-marks))

(defun cibus--paint-marks ()
  "Paint the marked entries of this buffer, as Tabularium paints rows.
A star before each, and the line in `tabularium-marked', drawn
over the buffer rather than in it, so that marking draws nothing again;
marks of entries no longer here are dropped."
  (remove-overlays (point-min) (point-max) 'cibus-mark t)
  (let ((here '()))
    (dolist (start (cibus--line-starts))
      (let ((id (cibus--line-key start)))
        (when (and (integerp id) (member id cibus--marks))
          (push id here)
          (let ((line (make-overlay start (save-excursion (goto-char start)
                                                          (line-end-position))))
                (star (make-overlay start (1+ start))))
            (dolist (o (list line star))
              (overlay-put o 'cibus-mark t)
              (overlay-put o 'evaporate t))
            (overlay-put line 'face 'tabularium-marked)
            (overlay-put star 'display "*")))))
    (setq cibus--marks here)))

(defun cibus--targets ()
  "Return the keys of the entries a command acts on.
The marked entries, in the order shown; or else the one at point, or
those of the meal at point."
  (let* ((shown (seq-filter #'integerp (mapcar #'cibus--line-key (cibus--line-starts))))
         (marked (seq-filter (lambda (id) (member id cibus--marks)) shown))
         (key (cibus--line-key)))
    (cond (marked)
          ((integerp key) (list key))
          ((consp key) (or (cibus--meal-entries)
                           (user-error "Nothing logged at %s" (cdr key))))
          (t (user-error "No entry at point")))))

(defun cibus--redraw ()
  "Draw this daily or recipe buffer again, keeping point on the entry it was on.
On the entry that took its place when it is gone, and on the first
when point was on none.  Point in a window showing the buffer, other
than the selected one, is the point kept."
  (let ((window (get-buffer-window (current-buffer) t)))
    (when (and window (not (eq window (selected-window))))
      (goto-char (window-point window))))
  (let ((item (cibus--line-at-point)))
    (tabularium-details-refresh)
    (if item
        (cibus--goto-line (car item) (cdr item))
      (cibus--goto-line))
    (cibus--settle-point (current-buffer))))

(defun cibus--settle-point (buffer)
  "Move point in each window showing BUFFER to the buffer's point.
Drawing a buffer erases it first, which leaves point at its start in
each window showing it, whatever point the buffer is left with."
  (with-current-buffer buffer
    (let ((pos (point)))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window pos)))))

(defun cibus-refresh-buffer ()
  "Draw this daily buffer or recipe's buffer again from the database."
  (interactive)
  (cibus--redraw))

(defun cibus--show-details (buffer)
  "Display BUFFER, a daily or recipe buffer, and select its window; return it.
From a daily buffer or a recipe, it takes that buffer's window, a side window
as any other, so that one replaces the other; quitting it there shows
the other again.  Otherwise it is displayed as Tabularium displays its
details."
  (let ((window (selected-window)))
    (if (and (cibus--buffer-p (window-buffer window))
             (not (eq (window-buffer window) buffer)))
        (cibus--display-in window buffer)
      (tabularium-details-display buffer))))

(defun cibus--display-in (window buffer)
  "Display BUFFER in WINDOW, a side window as any other; select it, and return it.
Quitting BUFFER there shows what WINDOW showed before."
  (select-window window)
  (let* ((side (window-parameter window 'window-side))
         (shown (display-buffer
                 buffer
                 (if side
                     `(display-buffer-in-side-window
                       (side . ,side)
                       (slot . ,(or (window-parameter window 'window-slot) 0)))
                   '(display-buffer-same-window)))))
    (when (window-live-p shown)
      (select-window shown))
    shown))

(defun cibus--open-form (table &optional id)
  "Open the form of row ID of TABLE, or of a new row, and return its buffer.
As `tabularium-form-open' opens it; from a daily buffer or a recipe, in that
buffer's window, a side window as any other, as `cibus--show-details'
shows a recipe, rather than in a window beside it."
  (let* ((window (selected-window))
         (from (cibus--buffer-p (window-buffer window)))
         (before (window-list nil 'nomini))
         (buffer (tabularium-form-open table id)))
    (when from
      (let ((shown (get-buffer-window buffer)))
        (unless (eq shown window)
          (when (window-live-p shown)
            (if (memq shown before)
                (switch-to-prev-buffer shown)
              (delete-window shown)))
          (when (window-live-p window)
            (cibus--display-in window buffer)))))
    buffer))

(defun cibus--main-window ()
  "Return the window a table of the database is shown in, from the selected one.
The selected window when it is the frame's main window, one beside it
in no other; otherwise, as from a side window, or a window opened
beside another, the window used most recently that is neither."
  (let ((selected (selected-window)))
    (if (eq selected (window-main-window))
        selected
      (let ((best nil))
        (dolist (window (window-list nil 'nomini))
          (unless (or (eq window selected)
                      (window-parameter window 'window-side)
                      (and best (< (window-use-time window) (window-use-time best))))
            (setq best window)))
        (or best selected)))))

(provide 'cibus-intake)

;;; cibus-intake.el ends here
