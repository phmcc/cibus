;;; cibus-form.el --- Forms for Cibus  -*- lexical-binding: t; -*-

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

;; The forms of the tables of Cibus, as `cibus-mode' has Tabularium
;; draw and check them: the form of a food laid out as its label, a
;; form filled from a barcode, and the foreign keys of a form
;; annotated with the rows to which they refer.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cibus-core)
(require 'cibus-schema)
(require 'cibus-source)
(require 'cibus-food)
(require 'cibus-intake)

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-details-width)
(defvar tabularium-form-editing-id)
(defvar tabularium-form-footer-start)
(defvar tabularium-form-header-function)

;;; * 1 Forms

(defun cibus--form-order (style)
  "Return the columns of a food's form, in the order a label of STYLE has them."
  (append '(food_id barcode name brand source label per serving_unit serving_quantity
                    serving_g density)
          (cibus--style-order style)
          '(recipe_id notes)))

(defun cibus--form-by-volume-p ()
  "Return non-nil when this food's form is of a food measured by volume.
Its values per 100 mL, its serving a volume, or a density other than
water's given already."
  (let ((density (cibus--number (tabularium-form-value 'density))))
    (or (equal (tabularium-form-value 'per) "100 mL")
        (cibus--volume-unit-p (tabularium-form-value 'serving_unit))
        (and density (/= density 1)))))

(defun cibus--styled-field (column style)
  "Return COLUMN of a food's form named as a label of STYLE names it."
  (let ((name (plist-get column :name)))
    (if (not (assq name cibus-nutrients))
        column
      (let ((label (format "%s (%s)" (cibus--style-label name style) (cibus--unit name))))
        (if (equal label (plist-get column :label))
            column
          (plist-put (copy-sequence column) :label label))))))

(defun cibus--form-layout ()
  "Lay out a food's form as its label is laid out: its fields ordered, and named.
A column the order does not know of, one added to the schema by hand,
goes at the end.  Its density is shown only for a food measured by
volume, as `cibus--form-by-volume-p' tells, and kept all the same.  Its
serving in grams, worked out from the others, is shown only for a
serving counted, as \"Serving weight (g)\", to be entered as the label
gives it beside the count, or left empty when it gives none."
  (when (eq (cibus--form-role) 'foods)
    (unless cibus-food-form-mode
      (cibus-food-form-mode 1))
    (setq-local tabularium-form-header-function #'cibus--food-header)
    (let* ((style (cibus--form-style))
           (order (cibus--form-order style))
           (fields (tabularium-form-fields))
           (find (lambda (name)
                   (or (cl-find name fields :key (lambda (c) (plist-get c :name)))
                       (tabularium-schema-column name (cibus--table 'foods)))))
           (density (funcall find 'density))
           (weight (funcall find 'serving_g))
           ;; The serving in grams is worked out, as the head shows it,
           ;; unless the serving is counted.
           (fields (append (seq-remove (lambda (c) (memq (plist-get c :name)
                                                         '(density serving_g)))
                                       fields)
                           (and weight
                                (cibus--count-unit-p (tabularium-form-value 'serving_unit))
                                (list (plist-put (copy-sequence weight)
                                                 :label "Serving weight (g)")))
                           (and density (cibus--form-by-volume-p) (list density))))
           (place (let ((i 0))
                    (mapcar (lambda (column)
                              (cl-incf i)
                              (cons (or (cl-position (plist-get column :name) order)
                                        (+ (length order) i))
                                    column))
                            fields))))
      (tabularium-form-set-fields
       (mapcar (lambda (cell) (cibus--styled-field (cdr cell) style))
               (sort place (lambda (a b) (< (car a) (car b)))))))))

(defun cibus--serving-text (quantity unit grams)
  "Return a serving of QUANTITY of UNIT, GRAMS in all, as text, or nil.
As \"30 g\", \"2 tbsp (32 g)\" for one not in grams, \"1 slice (107 g)\"
for one counted, or \"2 slices\" for one counted of unknown weight."
  (let ((quantity (cibus--number quantity)))
    (when (and quantity (> quantity 0))
      (let ((unit (if (cibus--blank-p unit) "g" unit)))
        (concat (if (cibus--count-unit-p unit)
                    (cibus--count-text quantity unit)
                  (concat (cibus--weight quantity) " " unit))
                (if (and grams (not (equal unit "g")))
                    (format " (%s g)" (cibus--weight (cibus--round grams)))
                  ""))))))

(defun cibus--food-header ()
  "Return the head of this food's form: its name, and its serving size."
  (let* ((values (tabularium-form-values))
         (name (alist-get 'name values))
         (serving (cibus--serving-text
                   (alist-get 'serving_quantity values) (alist-get 'serving_unit values)
                   (cibus--serving-grams (alist-get 'serving_quantity values)
                                         (alist-get 'serving_unit values)
                                         (alist-get 'density values)
                                         (alist-get 'serving_g values)))))
    (concat "  "
            (truncate-string-to-width
             (concat (if (cibus--blank-p name)
                         (propertize "(no name)" 'face 'shadow)
                       (cibus--describe-food name (alist-get 'brand values)))
                     (if serving (concat ", " serving) ""))
             (- tabularium-details-width 4) nil nil "…"))))

(defun cibus--form-hints ()
  "Write under a food's form, a line apart, the keys to log it and to relabel it."
  (when (and (eq (cibus--form-role) 'foods) cibus-food-form-mode)
    (save-excursion
      (goto-char (point-max))
      (unless (bolp)
        (insert "\n"))
      (insert "\n"
              (tabularium-hint-line
               cibus-food-form-mode-map
               (list (or cibus--then-label "Log") '(cibus-food-form-log "L"))
               '("US/EU label" (cibus-food-form-toggle-label "C-c C-l")))))))

(defun cibus--field-changed (column old new)
  "Act on COLUMN of a nutrition form having changed from OLD to NEW.
A barcode in a food's form fills the form from Open Food Facts, and its
label lays it out anew; a serving newly counted has its weight
cleared.  A barcode entered as a foreign key to a food names the food,
and the food gives an entry or an ingredient its usual amount."
  (unless cibus--filling
    (let ((cibus--filling t))
      (condition-case err
          (pcase (cibus--form-role)
            ('foods
             (pcase column
               ('barcode (when (cibus--barcode-p new)
                           (cibus--fill-food-form (string-trim new))))
               ('label (cibus--restyle-per old new))
               ;; A serving newly counted has its weight entered, not
               ;; kept from the measure it had.
               ('serving_unit (when (and (cibus--count-unit-p new)
                                         (not (cibus--count-unit-p old)))
                                (tabularium-form-set-value 'serving_g "")))))
            ((and role (or 'intake 'recipe-items))
             (when (eq column 'food_id)
               (when (cibus--barcode-p (format "%s" new))
                 (let ((id (and (cibus--barcode-valid-p (format "%s" new))
                                (cibus--barcode-food (format "%s" new) nil t))))
                   (tabularium-form-set-value column (if (integerp id) (format "%s" id) old))))
               (cibus--default-form-amount role))))
        (error (message "%s" (error-message-string err)))))))

(defvar-local cibus--form-amount nil
  "The amount, (AMOUNT . UNIT), Cibus gave this form, while it stands.")

(defun cibus--default-form-amount (role)
  "Give this form of the table playing ROLE its food's usual amount.
While its amount is none, or the one Cibus gave it: an amount typed is
left as it is."
  (let ((food (cibus--number (tabularium-form-value 'food_id)))
        (now (cons (tabularium-form-value 'amount)
                   (tabularium-form-value 'unit))))
    (when (and food (or (cibus--blank-p (car now)) (equal now cibus--form-amount)))
      (let ((usual (if (eq role 'intake)
                       (cibus--usual-amount food)
                     (cibus--ingredient-amount food))))
        (setq cibus--form-amount (cons (format "%s" (car usual)) (cdr usual)))
        (tabularium-form-set-value 'amount (car cibus--form-amount))
        (tabularium-form-set-value 'unit (cdr cibus--form-amount))))))

(defun cibus--restyle-per (old new)
  "Start a new food per serving or per 100 g as label NEW does, not OLD.
Unless what it is per has been set otherwise, or the food was saved."
  (when (and (null tabularium-form-editing-id)
             (equal (tabularium-form-value 'per)
                    (cibus--style-per (cibus--style-of old))))
    (tabularium-form-set-value 'per (cibus--style-per (cibus--style-of new)))))

(defun cibus--fill-form-online (barcode)
  "Fill this food's form from Open Food Facts BARCODE, all but its barcode."
  (let ((product (cibus--off-lookup barcode)))
    (pcase product
      ('none (message "No product %s in Open Food Facts" barcode))
      (`(failed . ,why) (message "Open Food Facts failed: %s" why))
      (_ (dolist (cell (cibus-off-food product barcode))
           (unless (eq (car cell) 'barcode)
             (tabularium-form-change-value (car cell) (cdr cell))))
         (message "%s" (format-message "Filled from Open Food Facts: `%s'"
                                       (tabularium-form-value 'name)))))))

(defun cibus--fill-form-from-food (id)
  "Fill this food's form from food ID, all but its key, barcode, and source.
Nor the recipe it records, if any."
  (dolist (cell (tabularium-get-row (cibus--table 'foods) id))
    (unless (memq (car cell) '(food_id barcode source recipe_id))
      (tabularium-form-change-value (car cell) (cdr cell))))
  (message "%s" (format-message "Filled from `%s'" (cibus--food-text id))))

(defun cibus--fill-food-form (barcode)
  "Offer to fill this food's form from what BARCODE names.
The foods of the database with BARCODE, other than this one, come
first, the user's own newest version first, as
`cibus--foods-with-barcode' orders them.  Recent fills the form from
that one, Database from one chosen among them, Online from Open Food
Facts, and Keep leaves the form as it is, with the barcode.  Without
another food of BARCODE, a form whose food has no name yet is filled
from Open Food Facts, and any other is left as it is."
  (let ((foods (seq-remove (lambda (f) (equal (car f) tabularium-form-editing-id))
                           (cibus--foods-with-barcode barcode))))
    (cond
     ((not (cibus--barcode-valid-p barcode))
      (message "Invalid barcode: %s" barcode))
     (foods
      (pcase (cibus--choose (format-message "Barcode %s is `%s'%s: " barcode
                                            (cibus--describe-food (nth 1 (car foods))
                                                                  (nth 2 (car foods)))
                                            (if (cdr foods)
                                                (format ", and %d other food%s"
                                                        (length (cdr foods))
                                                        (if (cddr foods) "s" ""))
                                              ""))
                            (append '("Recent") (and (cdr foods) '("Database"))
                                    '("Online" "Keep")))
        ("Recent" (cibus--fill-form-from-food (car (car foods))))
        ("Database"
         (let ((choices (mapcar (lambda (f)
                                  (cons (format "%s #%s" (cibus--describe-food (nth 1 f) (nth 2 f))
                                                (car f))
                                        (car f)))
                                foods)))
           (cibus--fill-form-from-food
            (cdr (assoc (completing-read (cibus--prompt "Food with barcode %s: " barcode)
                                         (mapcar #'car choices) nil t)
                        choices)))))
        ("Online" (cibus--fill-form-online barcode))))
     ((cibus--blank-p (tabularium-form-value 'name))
      (cibus--fill-form-online barcode)))))

(defun cibus--form-saved (_id _added)
  "Work out the serving in grams of the food this form saved.
A member of `tabularium-form-post-submit-functions'."
  (when (eq (cibus--form-role) 'foods)
    (cibus--sync-servings)))

(defun cibus--new-form ()
  "Start a new intake form on the meal the hour suggests."
  (when (and (eq (cibus--form-role) 'intake)
             (cibus--blank-p (tabularium-form-value 'meal)))
    ;; A default, not an edit: canceling the form asks nothing of it.
    (tabularium-form-set-initial-value 'meal (cibus--meal-now))))

(defun cibus--required (column values)
  "Return non-nil when COLUMN of a food's form with VALUES is required.
A food given per serving needs the size of its serving."
  (and (eq column 'serving_quantity)
       (eq (cibus--form-role) 'foods)
       (equal (alist-get 'per values) "serving")))

(defun cibus--check-serving ()
  "Refuse to save an amount of a food in a unit it cannot be logged in.
In servings of a food that gives no serving, and in grams of a food
given per serving whose serving's weight is unknown."
  (when (memq (cibus--form-role) '(intake recipe-items))
    (let ((food (cibus--number (tabularium-form-value 'food_id)))
          (unit (tabularium-form-value 'unit)))
      (when (and food (member unit '("g" "serving")))
        (cibus--check-unit food unit)))))

(defun cibus--annotate-fks ()
  "Write beside each foreign key of a nutrition form the row it refers to."
  (when (cibus--form-role)
    (save-excursion
      (dolist (column (tabularium-form-fields))
        (let* ((name (plist-get column :name))
               (fk (tabularium-column-fk column))
               (overlay (tabularium-form-field-overlay name))
               (text (and fk overlay
                          (tabularium-fk-display-text fk (tabularium-form-value name)))))
          (when text
            (goto-char (overlay-end overlay))
            (let* ((start (point))
                   (room (- 78 (current-column) 2))
                   (note (and (> room 4)
                              (concat "  " (truncate-string-to-width
                                            text room nil nil "…")))))
              (when note
                (insert (propertize note 'face 'shadow))
                ;; The footer has moved down by what was written above it.
                (when (and tabularium-form-footer-start
                           (> tabularium-form-footer-start start))
                  (setq tabularium-form-footer-start
                        (+ tabularium-form-footer-start (length note))))))))))))

(provide 'cibus-form)

;;; cibus-form.el ends here
