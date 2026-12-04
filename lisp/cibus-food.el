;;; cibus-food.el --- Foods for Cibus  -*- lexical-binding: t; -*-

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

;; Foods: their barcodes, their lookup online, the choice of one by
;; name, the amounts in which one is logged, its entry from its label,
;; and its removal.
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

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-fk-display-separator)
(defvar tabularium-form-table)

;; Defined in modules that load after this one.
(declare-function cibus--daily-day "cibus-intake")
(declare-function cibus--log-usual "cibus-intake")
(declare-function cibus--meal "cibus-intake")
(declare-function cibus--meal-at-point "cibus-intake")
(declare-function cibus--open-form "cibus-intake")
(declare-function cibus--recipe-sync "cibus-recipe")
(declare-function cibus--recipe-then "cibus-recipe")

;;; * 1 Foods

;;; ** 1.1 Barcodes

(defun cibus--barcode-p (value)
  "Return non-nil when VALUE is a barcode, of eight to fourteen digits."
  (and (stringp value)
       (string-match-p "\\`[0-9]\\{8,14\\}\\'" (string-trim value))))

(defun cibus--check-digit-p (code)
  "Return non-nil when CODE, a string of digits, ends in its check digit.
That of EAN-8, UPC-A, EAN-13, and GTIN-14 alike: the digits before it
weighed 3 and 1 in turn from the right, and their sum made up to a ten."
  (let ((sum 0)
        (weight 3)
        (last (1- (length code))))
    (dotimes (i last)
      (setq sum (+ sum (* weight (- (aref code (- last 1 i)) ?0)))
            weight (- 4 weight)))
    (= (mod (- 10 (mod sum 10)) 10) (- (aref code last) ?0))))

(defun cibus--upc-e-expand (code)
  "Return the UPC-A that CODE stands for as a UPC-E, or nil when it is none.
A UPC-E is eight digits: the number system, 0 or 1, six that the UPC-A
is written out from, and the UPC-A's check digit."
  (when (string-match-p "\\`[01][0-9]\\{7\\}\\'" code)
    (let* ((d (substring code 1 7))
           (last (aref d 5))
           (upc (concat (substring code 0 1)
                        (cond ((memq last '(?0 ?1 ?2))
                               (concat (substring d 0 2) (string last) "0000"
                                       (substring d 2 5)))
                              ((eq last ?3)
                               (concat (substring d 0 3) "00000" (substring d 3 5)))
                              ((eq last ?4)
                               (concat (substring d 0 4) "00000" (substring d 4 5)))
                              (t (concat (substring d 0 5) "0000" (string last))))
                        (substring code 7))))
      (and (cibus--check-digit-p upc) upc))))

(defun cibus--barcode-valid-p (code)
  "Return non-nil when barcode CODE ends in its check digit.
Always, while `cibus-check-barcodes' is nil."
  (or (not cibus-check-barcodes)
      (cibus--check-digit-p code)
      (and (cibus--upc-e-expand code) t)))

(defun cibus--barcode-forms (code)
  "Return the forms barcode CODE is kept in: itself, and a UPC-E's UPC-A."
  (delete-dups (delq nil (list code (cibus--upc-e-expand code)))))

(defun cibus--foods-with-barcode (barcode)
  "Return the foods with BARCODE, as (KEY NAME BRAND SOURCE) lists.
The user's own come first, those entered from their labels, as a food
made from another as a template is, the newest first; then the rest,
the newest first.  Leading zeros are not compared, so a UPC finds the
EAN it is part of, and a UPC-E finds the UPC-A it stands for."
  (let ((forms (cibus--barcode-forms (string-trim barcode))))
    (apply #'cibus--query 'foods
           (format "SELECT food_id, name, brand, source FROM %s WHERE barcode <> '' \
AND ltrim(barcode, '0') IN (%s) ORDER BY source = 'label' DESC, food_id DESC"
                   (cibus--sql-table 'foods)
                   (mapconcat (lambda (_) "ltrim(?, '0')") forms ", "))
           forms)))

(defun cibus--food-with-barcode (barcode)
  "Return (KEY NAME BRAND SOURCE) of the food BARCODE names, or nil.
The first of `cibus--foods-with-barcode': the user's own newest
version, or else the newest food with it."
  (car (cibus--foods-with-barcode barcode)))

(defun cibus--describe-food (name brand)
  "Return NAME, with BRAND after it when there is one."
  (if (cibus--blank-p brand) name (format "%s (%s)" name brand)))

(defun cibus--identity (values)
  "Return the identity of a food among VALUES: its barcode, name, and serving."
  (seq-filter (lambda (cell)
                (and (memq (car cell) '(barcode name brand serving_unit serving_quantity))
                     (not (cibus--blank-p (cdr cell)))))
              values))

(defun cibus--known-food (values)
  "Return the key of the food VALUES describe, when the diary has it, or nil.
It is found by its barcode, or else by its name, brand, source, and
notes, which name a food of FoodData Central by its number."
  (let ((barcode (alist-get 'barcode values)))
    (or (and (not (cibus--blank-p barcode))
             (car (cibus--food-with-barcode barcode)))
        (caar (cibus--query 'foods
                            (format "SELECT food_id FROM %s WHERE name = ? \
AND coalesce(brand, '') = ? AND source = ? AND coalesce(notes, '') = ? \
ORDER BY food_id DESC LIMIT 1"
                                    (cibus--sql-table 'foods))
                            (alist-get 'name values) (or (alist-get 'brand values) "")
                            (alist-get 'source values) (or (alist-get 'notes values) ""))))))

(defun cibus--add-food (values why then &optional no-form)
  "Add the food VALUES describe, and return its key.
Its brand is asked for first,
unless VALUES give one.  WHY, when non-nil, says what
keeps VALUES from making a food: it is then entered from its label
instead, unless NO-FORM.  Its form is opened on what VALUES know of
it, THEN, as `cibus--form-then' takes it, is called with its key once
the form is saved, and `form' is returned.  Nil is returned when that
is declined."
  (cond
   ((null why)
    (when (cibus--blank-p (alist-get 'brand values))
      (setf (alist-get 'brand values) (cibus--read-brand (alist-get 'name values) nil)))
    (prog1 (cibus--insert 'foods values)
      (message "%s" (format-message "Added `%s' to the database"
                                    (cibus--describe-food (alist-get 'name values)
                                                          (alist-get 'brand values))))))
   (no-form (message "%s" why) nil)
   ((y-or-n-p (cibus--prompt "%s.  Enter it from its label? " why))
    (cibus-new-food cibus-label-standard (cibus--identity values) then)
    'form)))

(defun cibus--brands ()
  "Return the brands of the foods, the most common first."
  (mapcar #'car (cibus--query 'foods (format "SELECT brand FROM %s WHERE brand <> '' \
GROUP BY brand ORDER BY COUNT(*) DESC, brand" (cibus--sql-table 'foods)))))

(defun cibus--read-brand (name brand)
  "Read the brand of the food NAME, BRAND by default, and return it.
The brands of the foods are offered, the most common first.  Nothing
typed keeps BRAND, and - gives none."
  (let ((answer (string-trim
                 (completing-read (cibus--prompt "Brand of `%s'%s: " name
                                                 (if (cibus--blank-p brand)
                                                     ""
                                                   (format " [%s]" brand)))
                                  (cibus--brands) nil nil nil 'cibus--brand-history
                                  (and (not (cibus--blank-p brand)) brand)))))
    (if (equal answer "-") "" answer)))

(defun cibus--barcode-food (barcode &optional then no-form)
  "Return the key of the food BARCODE names, adding it from Open Food Facts if new.
A product Open Food Facts lacks, or gives no name or energy for, can
be entered from its label instead, unless NO-FORM: a form is opened
for it, THEN, as `cibus--form-then' takes it, is called with the
food's key once the form is saved, and `form' is returned.  Nil is
returned when that is declined, as when a product described is not
added."
  (setq barcode (string-trim barcode))
  (or (car (cibus--food-with-barcode barcode))
      (let* ((product (cibus--off-lookup barcode))
             (found (and (consp product) (not (eq (car product) 'failed))))
             (values (if found
                         (cibus-off-food product barcode)
                       (list (cons 'barcode barcode))))
             (why (cond ((eq product 'none)
                         (format "No product %s in Open Food Facts" barcode))
                        ((not found)
                         (format "Open Food Facts failed: %s" (cdr product)))
                        ((not (cibus--off-name product))
                         (format "No name for %s in Open Food Facts" barcode))
                        ((not (cibus--number (alist-get 'kcal values)))
                         (format-message "No energy for `%s' in Open Food Facts"
                                         (alist-get 'name values))))))
        (when (or why
                  (not cibus-confirm-new-foods)
                  (y-or-n-p (cibus--prompt "Add `%s', %s kcal per %s? "
                                           (cibus--describe-food
                                            (alist-get 'name values)
                                            (alist-get 'brand values))
                                           (alist-get 'kcal values)
                                           (alist-get 'per values))))
          (cibus--add-food values why then no-form)))))

;;; ** 1.2 Finding a Food Online

(defun cibus--found-text (values)
  "Return the name and brand of the food VALUES describe, as a candidate."
  (string-join (seq-remove #'cibus--blank-p
                           (list (alist-get 'name values) (alist-get 'brand values)))
               tabularium-fk-display-separator))

(defun cibus--found-note (found values)
  "Return what FOUND, (SOURCE . ITEM), with VALUES, is annotated with.
Where it is from, its energy, the quantity a product is sold in, and
whether the diary has it already."
  (let ((kcal (cibus--number (alist-get 'kcal values)))
        (quantity (and (eq (car found) 'off) (alist-get 'quantity (cdr found)))))
    (string-join
     (delq nil (list (pcase (car found)
                       ('usda (string-trim (format "USDA %s" (or (alist-get 'dataType (cdr found))
                                                                 ""))))
                       (source (cibus--source-name source)))
                     (if kcal
                         (format "%s kcal/%s" (cibus--amount kcal "kcal") (alist-get 'per values))
                       "no energy given")
                     (and (stringp quantity) (not (string-blank-p quantity))
                          (string-trim quantity))
                     (and (cibus--known-food values) "in the diary")))
     " · ")))

(defun cibus--choose-found (found failures)
  "Read one of FOUND, the foods a search found, with completion.
Return it as (ITEM VALUES), ITEM being (SOURCE . ITEM) and VALUES the
foods row values it gives, or nil when none is chosen.  FAILURES,
\(SOURCE . MESSAGE) pairs, are the sources that could not be
searched: named in the prompt."
  (let* ((rows (mapcar (lambda (f)
                         (let ((values (cibus--found-values f)))
                           ;; Annotated once, not each time a candidate is drawn.
                           (list f values (cibus--found-note f values))))
                       found))
         (texts (mapcar (lambda (row) (cibus--found-text (nth 1 row))) rows))
         (table (make-hash-table :test 'equal))
         (candidates (cl-mapcar (lambda (row candidate)
                                  (puthash candidate row table)
                                  candidate)
                                rows
                                (cibus--distinct-texts texts
                                                       (number-sequence 1 (length rows)))))
         (width (min 44 (+ 2 (apply #'max 10 (mapcar #'string-width candidates)))))
         (annotate (lambda (candidate)
                     (when-let* ((row (gethash candidate table)))
                       (concat (propertize " " 'display `(space :align-to ,width))
                               (propertize (nth 2 row) 'face 'completions-annotations)))))
         (choice (completing-read
                  (cibus--prompt "Search result%s: "
                                 (if failures
                                     (format " (%s failed)"
                                             (mapconcat (lambda (f)
                                                          (cibus--source-name (car f)))
                                                        failures ", "))
                                   ""))
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata (category . cibus-found)
                                   (display-sort-function . identity)
                                   (cycle-sort-function . identity)
                                   (annotation-function . ,annotate))
                      (complete-with-action action candidates string pred)))
                  nil t)))
    (seq-take (gethash choice table) 2)))

(defun cibus--search-food (words &optional then)
  "Find a food by WORDS in `cibus-search-sources', and return its key.
The foods found are chosen among with completion, each with where it
is from and its energy; one the diary has already is that food, and
any other is added.  When nothing is found, other words are asked for,
and nothing typed gives up.  One found without its energy may be
entered from its label instead: THEN, as `cibus--form-then' takes it,
is called with its key once its form is saved, and `form' is returned.
Nil is returned when nothing is chosen."
  (unless cibus-search-sources
    (user-error "No sources in `cibus-search-sources'"))
  (catch 'done
    (while t
      (pcase-let ((`(,found . ,failures) (cibus--search words)))
        (if found
            (pcase-let* ((`(,item ,values) (or (cibus--choose-found found failures)
                                               (throw 'done nil)))
                         (source (cibus--source-name (car item))))
              (throw 'done
                     (or (cibus--known-food values)
                         (cibus--add-food values
                                          (unless (cibus--number (alist-get 'kcal values))
                                            (format-message "No energy for `%s' in %s"
                                                            (alist-get 'name values) source))
                                          then))))
          (setq words
                (string-trim
                 (read-string (cibus--prompt "Nothing found.  Search for: ") words)))
          (when (string-empty-p words)
            (throw 'done nil)))))))

(defun cibus--read-words ()
  "Read words to search `cibus-search-sources' for."
  (let ((words (string-trim (read-string (cibus--prompt "Search %s for: "
                                                        (cibus--sources-text))))))
    (when (string-empty-p words)
      (user-error "Nothing to search for"))
    words))

;;; ** 1.3 Choosing a Food

(defconst cibus--done (cibus--sentinel "DONE")
  "The candidate that ends a run of choices.")

(defun cibus--days-ago (date)
  "Return how long ago DATE was, as text."
  (let ((days (- (time-to-days (current-time))
                 (time-to-days (date-to-time (concat date " 12:00:00"))))))
    (cond ((<= days 0) "today")
          ((= days 1) "yesterday")
          ((< days 60) (format "%d days ago" days))
          (t date))))

(defun cibus--kcal-of (info amount unit)
  "Return the energy in AMOUNT of UNIT of the food INFO describes, or nil.
Servings of a food given per serving need no weight, as the intake's
formulas have it."
  (let* ((kcal (cibus--number (plist-get info :kcal)))
         (per-serving (equal (plist-get info :per) "serving"))
         (serving (cibus--number (plist-get info :serving-g)))
         (grams (if (equal unit "serving") (and serving (* amount serving)) amount))
         (basis (if per-serving serving 100)))
    (cond ((null kcal) nil)
          ((and per-serving (equal unit "serving")) (* kcal amount))
          ((and grams basis (> basis 0)) (/ (* kcal grams) (float basis))))))

(defun cibus--recipe-left (recipe-ids)
  "Return the grams of each of RECIPE-IDS not yet logged, as an alist.
Only of those weighed whole, which run out: one never weighed is left
out."
  (when recipe-ids
    (let* ((marks (mapconcat (lambda (_) "?") recipe-ids ", "))
           (weighed (seq-filter (lambda (row) (cibus--number (alist-get 'gross_g row)))
                                (apply #'cibus--select 'recipes '(recipe_id gross_g total_g)
                                       (format "recipe_id IN (%s)" marks) recipe-ids)))
           (foods (apply #'cibus--query 'foods
                         (format "SELECT food_id, recipe_id FROM %s WHERE recipe_id IN (%s)"
                                 (cibus--sql-table 'foods) marks)
                         recipe-ids))
           (eaten (and foods
                       (apply #'cibus--select 'intake '(food_id grams)
                              (format "food_id IN (%s)"
                                      (mapconcat (lambda (_) "?") foods ", "))
                              (mapcar #'car foods)))))
      (mapcar (lambda (row)
                (let* ((recipe (alist-get 'recipe_id row))
                       (food (car (seq-find (lambda (f) (equal (cadr f) recipe)) foods))))
                  (cons recipe
                        (- (or (cibus--number (alist-get 'total_g row)) 0)
                           (apply #'+ (mapcar (lambda (e)
                                                (if (equal (alist-get 'food_id e) food)
                                                    (or (cibus--number (alist-get 'grams e)) 0)
                                                  0))
                                              eaten))))))
              weighed))))

(defun cibus--food-candidates ()
  "Return the foods as completion candidates, and what each stands for.
A cons (CANDIDATES . INFO): CANDIDATES their names and brands, the most
recently eaten first, and INFO a table from each to a plist of its
food's `:id' and what it was last logged as."
  (let* ((kcal (if (memq 'kcal (cibus--nutrients)) "f.kcal" "NULL"))
         (rows (cibus--query
                'foods
                (format "SELECT f.food_id, f.name, f.brand, f.per, f.serving_quantity, %s, \
f.recipe_id, i.amount, i.unit, i.logged, f.serving_unit, f.density, f.serving_g FROM %s AS f \
LEFT JOIN \
(SELECT food_id, amount, unit, logged, MAX(intake_id) AS last FROM %s GROUP BY food_id) \
AS i ON i.food_id = f.food_id ORDER BY i.last IS NULL, i.last DESC, f.name COLLATE NOCASE"
                        kcal (cibus--sql-table 'foods) (cibus--sql-table 'intake))))
         (left (cibus--recipe-left (delq nil (mapcar (lambda (r) (cibus--number (nth 6 r)))
                                                    rows))))
         (texts (mapcar (lambda (r)
                          (string-join (seq-remove #'cibus--blank-p
                                                   (list (nth 1 r) (nth 2 r)))
                                       tabularium-fk-display-separator))
                        rows))
         (info (make-hash-table :test 'equal))
         (candidates
          (cl-mapcar (lambda (r candidate)
                       (let* ((recipe (cibus--number (nth 6 r)))
                                  (quantity (cibus--number (nth 4 r)))
                                  (serving-g (cibus--serving-grams quantity (nth 10 r)
                                                                   (nth 11 r) (nth 12 r))))
                         (puthash candidate
                                  (list :id (car r) :per (nth 3 r)
                                        :serving-g serving-g
                                        :units (cibus--units-of (nth 3 r) quantity serving-g)
                                        :count (and quantity (cibus--count-unit-p (nth 10 r))
                                                    (cons quantity (nth 10 r)))
                                        :kcal (nth 5 r)
                                        :amount (cibus--number (nth 7 r)) :unit (nth 8 r)
                                        :date (nth 9 r)
                                        :left (and recipe (cdr (assoc recipe left))))
                                  info)
                         candidate))
                     rows (cibus--distinct-texts texts (mapcar #'car rows)))))
    (cons candidates info)))

(defun cibus--color-values (color)
  "Return COLOR as (RED GREEN BLUE), each of 0 to 65535, or nil.
COLOR is \"#RRGGBB\", or a name the display knows; nil for anything
else, as for no color at all."
  (and (stringp color)
       (or (color-values-from-color-spec color) (color-values color))))

(defun cibus--blend (from to ratio)
  "Return the color RATIO of the way from color FROM to color TO, or nil.
FROM and TO are \"#RRGGBB\" or names the display knows."
  (let ((a (cibus--color-values from))
        (b (cibus--color-values to)))
    (when (and a b)
      (apply #'format "#%02x%02x%02x"
             (cl-mapcar (lambda (x y) (round (/ (+ x (* ratio (- y x))) 257.0))) a b)))))

(defun cibus--recency-face (date)
  "Return the face of a food last logged on DATE, from warm to cold.
Today is `cibus-recent', and `cibus-recency-days' ago or more, or never,
`cibus-stale'; between, a blend of their foregrounds, by the log of the
days, so that the last week stands apart from the last month."
  (if (null date)
      'cibus-stale
    (let* ((days (max 0 (- (time-to-days (current-time))
                           (time-to-days (date-to-time (concat date " 12:00:00"))))))
           (ratio (min 1.0 (/ (log (1+ days)) (log (1+ (max 1 cibus-recency-days))))))
           (color (cibus--blend (face-foreground 'cibus-recent nil t)
                                (face-foreground 'cibus-stale nil t)
                                ratio)))
      (cond (color (list :foreground color))
            ((< ratio 0.5) 'cibus-recent)
            (t 'cibus-stale)))))

(defun cibus--candidate-note (info)
  "Return what a food candidate with INFO is annotated with, in its faces.
When it was last logged in a color for how long ago, as
`cibus--recency-face' gives it, and the rest as annotations are."
  (let* ((amount (or (plist-get info :amount)
                     (car (cibus--default-amount-for (plist-get info :units)))))
         (unit (if (plist-get info :amount)
                   (plist-get info :unit)
                 (cdr (cibus--default-amount-for (plist-get info :units)))))
         (kcal (cibus--kcal-of info amount unit))
         (left (plist-get info :left)))
    (mapconcat
     #'identity
     (delq nil (list (propertize (cibus--amount-text amount unit (plist-get info :count))
                                 'face 'completions-annotations)
                     (and kcal (propertize (format "%s kcal" (cibus--amount kcal "kcal"))
                                           'face 'completions-annotations))
                     (propertize (if (plist-get info :date)
                                     (cibus--days-ago (plist-get info :date))
                                   "new")
                                 'face (cibus--recency-face (plist-get info :date)))
                     (and left (propertize (if (> left 0)
                                               (format "%s g left" (cibus--weight (round left)))
                                             "none left")
                                           'face 'completions-annotations))))
     (propertize " · " 'face 'completions-annotations))))

(defun cibus--only-match (input candidates)
  "Return the one of CANDIDATES that INPUT matches, as completion matches, or nil."
  (unless (string-empty-p input)
    (let ((all (completion-all-completions input candidates nil (length input))))
      (when (consp all)
        ;; The base size the last cdr holds.
        (setcdr (last all) nil))
      (and (consp all) (null (cdr all)) (car all)))))

(defun cibus--food-collection (choices info)
  "Return a completion table of the food CHOICES, in their order.
Each is annotated from INFO, as `cibus--food-candidates' gives it, as
`cibus--candidate-note' writes it."
  (let* ((width (min 44 (+ 2 (apply #'max 10 (mapcar #'string-width choices)))))
         (annotate (lambda (candidate)
                     (when-let* ((i (gethash candidate info)))
                       (concat (propertize " " 'display `(space :align-to ,width))
                               (cibus--candidate-note i))))))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata (category . cibus-food)
                     (display-sort-function . identity)
                     (cycle-sort-function . identity)
                     (annotation-function . ,annotate))
        (complete-with-action action choices string pred)))))

(defun cibus--read-food (prompt &optional done then)
  "Read a food by its name, or by a barcode, and return its key.
PROMPT is the prompt.  With DONE, the first candidate ends the reading,
as nothing typed does, and nil is returned.  A barcode no food has is
looked up in Open Food Facts, and one that cannot be added from there
may be entered from its label.  A name no food has may be searched
for, as `cibus-search' searches, or entered from its label: Search,
Custom, or Cancel.  For a
food entered from its label, THEN, as `cibus--form-then' takes it, is
called with the food's key once its form is saved, and `form' is
returned."
  (pcase-let* ((`(,candidates . ,info) (cibus--food-candidates))
               (choices (if done (cons cibus--done candidates) candidates))
               (answer (string-trim
                        (completing-read (cibus--prompt prompt)
                                         (cibus--food-collection choices info))))
               (chosen (or (gethash answer info)
                           ;; Text typed and not completed, as without a
                           ;; completion interface, that names one food.
                           (and (not (cibus--barcode-p answer))
                                (gethash (cibus--only-match answer candidates) info)))))
    (cond
     (chosen (plist-get chosen :id))
     ((or (string-empty-p answer) (equal answer cibus--done))
      (if done nil (user-error "No food given")))
     ((cibus--barcode-p answer)
      (unless (cibus--barcode-valid-p answer)
        (user-error "Invalid barcode: %s" answer))
      (or (cibus--barcode-food answer then)
          (user-error "No food for barcode %s" answer)))
     (t
      (pcase (cibus--choose (format "No food named `%s': " answer)
                            (append (and cibus-search-sources '("Search"))
                                    '("Custom" "Cancel")))
        ("Search" (or (cibus--search-food answer then)
                      (user-error "No food chosen")))
        ("Custom" (cibus-new-food cibus-label-standard (list (cons 'name answer)) then)
         'form)
        (_ (user-error "No food chosen")))))))

(defun cibus--food-facts (id)
  "Return (NAME BRAND SERVING-G RECIPE-ID PER QUANTITY UNIT) of food ID, or nil.
SERVING-G is the grams of its serving, or nil when it gives none or its
weight is unknown; PER is what its values are given for; QUANTITY and
UNIT measure its serving."
  (pcase-let ((`(,name ,brand ,quantity ,unit ,density ,recipe ,per ,weight)
               (car (cibus--query 'foods
                                  (format "SELECT name, brand, serving_quantity, serving_unit, \
density, recipe_id, per, serving_g FROM %s WHERE food_id = ?" (cibus--sql-table 'foods))
                                  id))))
    (and name (list name brand (cibus--serving-grams quantity unit density weight) recipe
                    per (cibus--number quantity) unit))))

(defun cibus--food-text (id)
  "Return the name and brand of food ID, for a message."
  (pcase-let ((`(,name ,brand . ,_) (cibus--food-facts id)))
    (if name (cibus--describe-food name brand) (format "food #%s" id))))

(defun cibus--food-serving (id)
  "Return the grams of a serving of food ID, or nil when it gives none."
  (let ((grams (cibus--number (nth 2 (cibus--food-facts id)))))
    (and grams (> grams 0) grams)))

(defun cibus--food-recipe (id)
  "Return the recipe food ID records, or nil when it records none."
  (cibus--number (nth 3 (cibus--food-facts id))))

(defun cibus--units-of (per quantity serving-g)
  "Return the units a food may be logged in, a list of \"g\" and \"serving\".
PER is what its values are given for, QUANTITY the quantity of its
serving, and SERVING-G the grams of its serving, or nil when unknown.
By the serving, a food needs a serving: one of known weight, or, when
its values are given per serving, one of any count.  By weight, a food
given per serving needs the weight of its serving."
  (let ((serving (and serving-g (> serving-g 0))))
    (delq nil (list (and (or serving (not (equal per "serving"))) "g")
                    (and (or serving (and (equal per "serving") quantity (> quantity 0)))
                         "serving")))))

(defun cibus--food-units (id)
  "Return the units food ID may be logged in, as `cibus--units-of' gives them."
  (pcase-let ((`(,_ ,_ ,serving-g ,_ ,per ,quantity ,_) (cibus--food-facts id)))
    (cibus--units-of per quantity serving-g)))

(defun cibus--food-count (id)
  "Return (QUANTITY . UNIT) of the serving of food ID when it is a count, or nil.
As (2 . \"slice\") for a serving of two slices."
  (pcase-let ((`(,_ ,_ ,_ ,_ ,_ ,quantity ,unit) (cibus--food-facts id)))
    (and quantity (> quantity 0) (cibus--count-unit-p unit) (cons quantity unit))))

(defun cibus--food-counts (ids)
  "Return the counted servings of the foods of IDS, in a single query.
An alist from the key of each whose serving is a count to (QUANTITY .
UNIT), as `cibus--food-count' gives it; for the lines of a buffer,
which would otherwise ask once a line."
  (let ((ids (delete-dups (delq nil (copy-sequence ids)))))
    (when ids
      (mapcar (lambda (row)
                (cons (car row) (cons (cibus--number (nth 1 row)) (nth 2 row))))
              (apply #'cibus--query 'foods
                     (format "SELECT food_id, serving_quantity, serving_unit FROM %s \
WHERE food_id IN (%s) AND serving_quantity > 0 AND serving_unit IN (%s)"
                             (cibus--sql-table 'foods)
                             (mapconcat (lambda (_) "?") ids ", ")
                             (mapconcat (lambda (u) (format "'%s'" u)) (cibus--count-units)
                                        ", "))
                     ids)))))

(defun cibus--check-unit (food unit)
  "Signal a `user-error' unless FOOD may be logged in UNIT, \"g\" or \"serving\".
As `cibus--units-of' tells.  Any other unit is left to the intake's
table to refuse."
  (when (and (member unit '("g" "serving"))
             (not (member unit (cibus--food-units food))))
    (user-error (if (equal unit "serving")
                    "No serving size for `%s'"
                  "No weight for a serving of `%s'; log it in servings")
                (cibus--food-text food))))

(defun cibus--edit-row (role id)
  "Open row ID of the table playing ROLE in a form, or a new row for nil.
Saved, the form returns to the Cibus buffer it was opened from."
  (let ((source (and (derived-mode-p 'cibus-daily-mode 'cibus-recipe-mode)
                     (current-buffer))))
    (cibus--ensure-loaded)
    (with-current-buffer (cibus--open-form (cibus--table role) id)
      (when source
        (tabularium-form-set-return-buffer source)))))

;;;###autoload (autoload 'cibus-edit-food "cibus" nil t)
(defun cibus-edit-food (food)
  "Open FOOD, the key of a food, in its form.
The form is laid out as the label from which the food was entered.
Interactively, the food is read by name or by barcode."
  (interactive (list (cibus--read-food "Edit food (name or barcode): ")))
  (when (integerp food)
    (cibus--edit-row 'foods food)))

;;; ** 1.4 Amounts

(defun cibus--amount-text (amount unit &optional count)
  "Return AMOUNT of UNIT as text: \"150 g\", \"1 serving\", \"2.5 servings\".
COUNT, (QUANTITY . UNIT) of a serving that is a count, as
`cibus--food-count' gives it, has servings counted in its unit, as
\"3 slices\" for 1.5 servings of two slices."
  (let* ((amount (or (cibus--number amount) 0))
         (number (cibus--weight amount)))
    (cond ((and count (equal unit "serving"))
           (cibus--count-text (cibus--round (* amount (car count))) (cdr count)))
          ((equal unit "serving")
           (format "%s serving%s" number (if (equal number "1") "" "s")))
          (t (format "%s g" number)))))

(defconst cibus--amount-units
  '((("g" "gram" "grams") "g" 1)
    (("kg" "kilogram" "kilograms") "g" 1000)
    (("oz" "ounce" "ounces") "g" 28.349523125)
    (("lb" "lbs" "pound" "pounds") "g" 453.59237)
    (("s" "serving" "servings") "serving" 1)
    (("ml" "milliliter" "milliliters" "millilitre" "millilitres") "ml" 1)
    (("cl") "ml" 10)
    (("dl") "ml" 100)
    (("l" "liter" "liters" "litre" "litres") "ml" 1000)
    (("tsp" "teaspoon" "teaspoons") "ml" 5)
    (("tbsp" "tablespoon" "tablespoons") "ml" 15)
    (("fl oz" "floz" "fluid ounce" "fluid ounces") "ml" 30)
    (("cup" "cups") "ml" 240)
    (("each" "ea") "each" 1)
    (("piece" "pieces" "pc" "pcs") "piece" 1)
    (("slice" "slices") "slice" 1)
    (("x" "×") "x" 1))
  "Units an amount may be typed in, as (WORDS UNIT FACTOR) lists.
Each of WORDS stands for FACTOR of UNIT: \"g\" for grams, \"ml\"
for a volume, weighed at the food's density, \"serving\" for
servings, \"x\" for so many times another amount, and a unit of count
of `cibus--serving-units' for so many of it, which a food whose
serving is so counted has in servings.  The household measures are
those of `cibus--serving-units'.")

(defun cibus--parse-amount (text unit)
  "Return TEXT read as an amount, (AMOUNT . UNIT), or nil when it is none.
TEXT is a number or a fraction, as 1.5 or 1/2, in UNIT unless a unit
follows it, one of `cibus--amount-units': 150 g, 1.5 kg, 6 oz, 1.5 s
for servings, 250 mL, 2 tbsp, 1 cup, 2 slices, or 2x for twice
another amount.  A mass is returned in \"g\", a volume in \"ml\",
servings in \"serving\", a count in its unit, and a multiple in
\"x\"."
  (when (string-match (concat "\\`[ \t]*\\([0-9]*\\.?[0-9]+\\)\\(?:/\\([0-9]+\\)\\)?"
                              "[ \t]*\\([[:alpha:]×. ]*?\\)[ \t]*\\'")
                      text)
    (let* ((over (and (match-beginning 2) (string-to-number (match-string 2 text))))
           (number (if over
                       (and (> over 0) (/ (string-to-number (match-string 1 text))
                                          (float over)))
                     (string-to-number (match-string 1 text))))
           (word (string-join (split-string (replace-regexp-in-string
                                             "\\." "" (downcase (match-string 3 text))))
                              " "))
           (entry (seq-find (lambda (e) (member word (car e))) cibus--amount-units)))
      (when (and number (> number 0))
        (cond ((string-empty-p word) (cons number unit))
              (entry (cons (* number (nth 2 entry)) (nth 1 entry))))))))

(defun cibus--food-density (food)
  "Return the density of FOOD in grams a milliliter: its own, or 1, as water's."
  (let ((density (cibus--number
                  (caar (cibus--query 'foods
                                      (format "SELECT density FROM %s WHERE food_id = ?"
                                              (cibus--sql-table 'foods))
                                      food)))))
    (if (and density (> density 0)) density 1)))

(defun cibus--resolve-amount (text usual &optional unit food)
  "Return TEXT read as an amount, (AMOUNT . UNIT), or nil when it is none.
USUAL is the amount TEXT stands in for: N x is N times it.  A number
alone is in UNIT, the unit of USUAL unless given.  A volume is had in
grams at the density of FOOD, as `cibus--food-density' gives it, and a
count in servings of FOOD, when its serving is a count of that unit:
nil otherwise."
  (let ((amount (cibus--parse-amount text (or unit (cdr usual)))))
    (pcase (cdr amount)
      ("x" (cons (cibus--round (* (car amount) (car usual))) (cdr usual)))
      ("ml" (cons (cibus--round (* (car amount) (if food (cibus--food-density food) 1)))
                  "g"))
      ((and counted (pred cibus--count-unit-p))
       (let ((count (and food (cibus--food-count food))))
         (and count (equal (cdr count) counted)
              (cons (/ (car amount) (float (car count))) "serving"))))
      (_ amount))))

(defun cibus--default-amount-for (units)
  "Return the default amount of a food that may be logged in UNITS.
UNITS are as `cibus--units-of' gives them.  `cibus-default-amount',
unless the food cannot be logged in its unit: then 100 g, or one
serving of a food that cannot be weighed."
  (cond ((member (cdr cibus-default-amount) units) cibus-default-amount)
        ((member "g" units) '(100 . "g"))
        (t '(1 . "serving"))))

(defun cibus--last-amount (role food)
  "Return the amount FOOD was last given in, in the table playing ROLE, or nil.
As (AMOUNT . UNIT); nil, too, for a unit FOOD can no longer be logged
in, as servings of a food that has none now."
  (pcase-let* ((`(,amount ,unit)
                (car (cibus--query role
                                   (format "SELECT amount, unit FROM %s WHERE food_id = ? \
ORDER BY %s DESC LIMIT 1" (cibus--sql-table role) (cibus--key role))
                                   food)))
               (amount (cibus--number amount)))
    (and amount (> amount 0)
         (member unit (cibus--food-units food))
         (cons (cibus--round amount) unit))))

(defun cibus--usual-amount (food)
  "Return the amount FOOD is logged in when none is given, as (AMOUNT . UNIT).
As much as last time, or `cibus-default-amount' for a food not logged
before."
  (or (cibus--last-amount 'intake food)
      (cibus--default-amount-for (cibus--food-units food))))

(defun cibus--ingredient-amount (food)
  "Return the default amount of FOOD as an ingredient of a recipe.
As much as last time it went into one, or 100 g, or one serving of a
food that cannot be weighed."
  (or (cibus--last-amount 'recipe-items food)
      (if (member "g" (cibus--food-units food)) (cons 100 "g") (cons 1 "serving"))))

(defun cibus--read-amount (food &optional default unit)
  "Read an amount of FOOD, and return it as (AMOUNT . UNIT).
DEFAULT, the usual amount of FOOD unless given, is taken for nothing
typed, and N x is N times it.  A number alone is in UNIT, \"g\" or
\"serving\", the unit of DEFAULT unless given; 150 g is grams, 1.5 s
servings, and 250 mL grams at the density of FOOD."
  (let* ((default (or default (cibus--usual-amount food)))
         (unit (or unit (cdr default)))
         (count (cibus--food-count food))
         (prompt (cibus--prompt "Quantity of `%s'%s [%s]: " (cibus--food-text food)
                                (cond ((equal unit (cdr default)) "")
                                      ((equal unit "g") " in grams")
                                      (t " in servings"))
                                (cibus--amount-text (car default) (cdr default) count))))
    (catch 'done
      (while t
        (let* ((text (string-trim (read-string prompt)))
               (amount (if (string-empty-p text)
                           default
                         (cibus--resolve-amount text default unit food))))
          (cond
           ((null amount)
            (message "Quantity: 150 %s, %s1.5 s, 150 g, 250 mL, 2 tbsp, or 2x"
                     (if (equal unit "serving") "servings" "g")
                     (if count (concat (cibus--count-text 2 (cdr count)) ", ") ""))
            (sit-for 1))
           ((not (member (cdr amount) (cibus--food-units food)))
            (message "%s" (error-message-string
                           (condition-case err (cibus--check-unit food (cdr amount))
                             (user-error err))))
            (sit-for 1))
           (t (throw 'done amount))))))))

;;; ** 1.5 Entering a Food from Its Label

(defvar cibus-food-form-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "L") #'cibus-food-form-log)
    (define-key map (kbd "C-c C-l") #'cibus-food-form-toggle-label)
    map)
  "Keymap for `cibus-food-form-mode'.")

(define-minor-mode cibus-food-form-mode
  "Minor mode of a food's form, with keys to log the food and to relabel it.
\\{cibus-food-form-mode-map}"
  :lighter nil)

(defvar cibus--filling nil
  "Non-nil while Cibus fills a form, so that it does not act on its own changes.")

(defvar-local cibus--then nil
  "Function waiting on the food this form saves, to be called with its key.
Called once the form is saved with \\<cibus-food-form-mode-map>\\[cibus-food-form-log], not when it is saved
otherwise.")

(defvar-local cibus--then-label nil
  "What \\<cibus-food-form-mode-map>\\[cibus-food-form-log] does in this form, for its hint: \"Log\" or \"Add\".")

(defvar-local cibus--log-now nil
  "Non-nil while this form is saved to be logged, by `cibus-food-form-log'.")

(defvar cibus--brand-history nil
  "Brands of the foods, for `read-string' to go back through.")

(defun cibus--form-role ()
  "Return the role of the table the current form enters rows of, or nil."
  (and (derived-mode-p 'tabularium-form-mode)
       (cibus--role-of tabularium-form-table)))

(defun cibus--form-style ()
  "Return the label this food's form is laid out as, `us' or `eu'."
  (cibus--style-of (tabularium-form-value 'label)))

(defun cibus--form-set (column value)
  "Set COLUMN of this form to VALUE, as an edit does, without Cibus acting on it."
  (let ((cibus--filling t))
    (tabularium-form-change-value column value)))

(defun cibus--form-then (then)
  "Make THEN what logs the food of this form once it is saved to be logged.
THEN is a function called with the food's key, or (LABEL . FUNCTION),
LABEL naming in the form's hints what it does, \"Log\" by default.
It is called once the form has closed, so that what it asks is asked
over the buffer the form returns to, and only when the form is saved
with \\<cibus-food-form-mode-map>\\[cibus-food-form-log]: saved otherwise, the food is kept, and no more."
  (if (and (consp then) (not (functionp then)))
      (setq cibus--then (cdr then)
            cibus--then-label (car then))
    (setq cibus--then then
          cibus--then-label nil))
  (add-hook 'tabularium-form-post-submit-functions #'cibus--form-done nil t))

(defun cibus--log-then (day &optional spec)
  "Return what logs a food entered from its label on DAY, for `cibus--form-then'.
As any food is logged: how much is asked for, SPEC or as usual
offered, then the meal, that at point in a daily buffer offered."
  (let ((meal (cibus--meal-at-point)))
    (lambda (id) (cibus--log-usual id t day spec (and meal (cibus--meal meal))))))

(defun cibus--form-done (id _added)
  "Call the function waiting on this form with ID, the key of its food.
Only when the form was saved to be logged, and once it has closed: a
member of `tabularium-form-post-submit-functions', which run before
it does.  \\[keyboard-quit] at what it asks keeps the food, and does no more."
  (when cibus--log-now
    (let ((then (or cibus--then (cibus--log-then nil))))
      (setq cibus--log-now nil)
      (run-at-time 0 nil #'cibus--then-call then id))))

(defun cibus-food-form-log ()
  "Save the food of this form, and log it.
The food is logged as the form was opened to log it: from a daily
buffer, on the day that buffer shows, the quantity and the meal being
asked for; from a recipe's buffer, into the recipe, the quantity being
asked for; and otherwise today.  \\<tabularium-form-mode-map>\\[tabularium-form-submit] saves the food
without logging it."
  (interactive)
  (unless (eq (cibus--form-role) 'foods)
    (user-error "This is not the form of a food"))
  (add-hook 'tabularium-form-post-submit-functions #'cibus--form-done nil t)
  (setq cibus--log-now t)
  (condition-case err
      (tabularium-form-submit)
    ((error quit)
     (when (buffer-live-p (current-buffer))
       (setq cibus--log-now nil))
     (signal (car err) (cdr err)))))

(defun cibus--then-call (then id)
  "Call THEN with ID, as `cibus--form-done' does once the form has closed.
\\[keyboard-quit] at what THEN asks stops it there, quietly, and the food
saved is kept."
  ;; A timer runs with quitting inhibited, and what THEN reads would
  ;; not answer to C-g.
  (let ((inhibit-quit nil))
    (condition-case err
        (funcall then id)
      (quit (message nil))
      (error (message "Cibus: %s" (error-message-string err))))))

(defvar cibus-recipe--id)

(defun cibus--template-values (values)
  "Return VALUES, a food's, made into the start of a food entered from its label.
Without its key and its recipe, and as entered from its label."
  (cons '(source . "label")
        (seq-remove (lambda (cell) (memq (car cell) '(food_id recipe_id source)))
                    values)))

(defun cibus--read-template ()
  "Read a food to start a new one from, by name or barcode; return its values.
A food of the database, found by name, or by a barcode it has, the
user's own newest version first; or a product of Open Food Facts, by a
barcode no food has, which is not added.  The values are those of a
food entered from its label, as `cibus--template-values' gives them."
  (pcase-let* ((`(,candidates . ,info) (cibus--food-candidates))
               (answer (string-trim
                        (completing-read (cibus--prompt "Template (name or barcode): ")
                                         (cibus--food-collection candidates info))))
               (chosen (or (gethash answer info)
                           (and (not (cibus--barcode-p answer))
                                (gethash (cibus--only-match answer candidates) info))))
               (id (cond (chosen (plist-get chosen :id))
                         ((cibus--barcode-p answer)
                          (car (cibus--food-with-barcode answer))))))
    (cond
     (id (cibus--template-values (tabularium-get-row (cibus--table 'foods) id)))
     ((cibus--barcode-p answer)
      (unless (cibus--barcode-valid-p answer)
        (user-error "Invalid barcode: %s" answer))
      (let ((product (cibus--off-lookup answer)))
        (pcase product
          ('none (user-error "No product %s" answer))
          (`(failed . ,why) (user-error "Open Food Facts failed: %s" why)))
        (cibus--template-values (cibus-off-food product answer))))
     ((string-empty-p answer) (user-error "No template given"))
     (t (user-error "No food named `%s'" answer)))))

(defun cibus-new-food (&optional style values then)
  "Enter a new food from its label, in a form laid out as that label.
STYLE is the label, `us' or `eu', by default `cibus-label-standard'.
VALUES, an alist over the columns of the foods table, fill the form
initially.  Interactively, with a prefix argument, they are those of
a template, read by name or barcode: a food of the database, or a
product of Open Food Facts, whose values are then edited by hand.
THEN, as `cibus--form-then' accepts it, is called with the key of the
food once the form is saved with \\<cibus-food-form-mode-map>\\[cibus-food-form-log].

Called from a daily buffer, the food saved is logged on the day that
buffer shows, the quantity and the meal being asked for; called from a
recipe's buffer, it is added to the recipe, the quantity being asked
for.  Quitting either question keeps the food without logging it.  In
the form, \\[cibus-food-form-toggle-label] lays the form out as the other label."
  (interactive (list cibus-label-standard
                     (and current-prefix-arg (cibus--read-template))
                     (cond ((derived-mode-p 'cibus-daily-mode)
                            (cibus--log-then (cibus--daily-day)))
                           ((derived-mode-p 'cibus-recipe-mode)
                            (cibus--recipe-then cibus-recipe--id)))))
  (let ((style (or style cibus-label-standard))
        (source (and (derived-mode-p 'cibus-daily-mode 'cibus-recipe-mode)
                     (current-buffer))))
    (cibus--ensure-loaded)
    (with-current-buffer (cibus--open-form (cibus--table 'foods))
      ;; The label and its basis are defaults, not edits: canceling an
      ;; untouched form asks nothing.
      (dolist (cell (list (cons 'label (symbol-name style))
                          (cons 'per (cibus--style-per style))))
        (cibus--form-set (car cell) (cdr cell))
        (tabularium-form-set-initial-value (car cell) (cdr cell)))
      (dolist (cell values)
        (cibus--form-set (car cell) (cdr cell)))
      (when source
        (tabularium-form-set-return-buffer source))
      (when then
        (cibus--form-then then))
      (tabularium-form-render))))

(defun cibus-food-form-toggle-label ()
  "Lay out the form of this food as the other label.
The labels are those of the United States and of the European Union;
the fields are ordered and named as on the label chosen.  The label
from which a food is entered also determines how its carbohydrate is
counted: with fiber on a label of the United States, without it on a
label of the European Union."
  (interactive)
  (unless (eq (cibus--form-role) 'foods)
    (user-error "This is not the form of a food"))
  (let ((other (cibus--other-style (cibus--form-style))))
    (tabularium-form-change-value 'label (symbol-name other))
    (tabularium-form-render)
    (message "Laid out as a label of %s" (if (eq other 'eu) "the European Union"
                                            "the United States"))))

;;; ** 1.6 Removing Foods

(defun cibus--foods-used-only-by (foods role ids)
  "Return those of FOODS named by no row of intake or ingredients but IDS of ROLE.
ROLE is `intake' or `recipe-items'; a food that records a recipe is
never returned."
  (let ((marks (mapconcat (lambda (_) "?") ids ", ")))
    (seq-filter
     (lambda (food)
       (and (not (cibus--food-recipe food))
            (seq-every-p
             (lambda (r)
               (null (apply #'cibus--query r
                            (format "SELECT 1 FROM %s WHERE food_id = ?%s LIMIT 1"
                                    (cibus--sql-table r)
                                    (if (eq r role)
                                        (format " AND %s NOT IN (%s)"
                                                (if (eq r 'intake) "intake_id" "item_id")
                                                marks)
                                      ""))
                            food (and (eq r role) ids))))
             '(intake recipe-items))))
     foods)))

(defun cibus--ask-delete-foods (foods)
  "Return FOODS if the user agrees to delete them from the database, else nil."
  (and foods
       (yes-or-no-p
        (cibus--prompt "Also delete %s, used nowhere else, from the database? "
                       (if (cdr foods)
                           (format "%d foods" (length foods))
                         (format-message "`%s'" (cibus--food-text (car foods))))))
       foods))

(defun cibus--expunge-food (foods)
  "Delete FOODS from the database, with every entry and ingredient that names one.
FOODS is a food's key, or a list of them.  Asked first, naming how
many of each there are.  A recipe an ingredient was taken from is
brought up to date, and the food that records a recipe is added again
when the recipe is next submitted or logged."
  (cibus--ensure-loaded)
  (let* ((foods (if (listp foods) foods (list foods)))
         (marks (mapconcat (lambda (_) "?") foods ", "))
         (name (if (cdr foods)
                   (format "%d foods" (length foods))
                 (format-message "`%s'" (cibus--food-text (car foods)))))
         (entries (mapcar #'car (apply #'cibus--query 'intake
                                       (format "SELECT intake_id FROM %s WHERE food_id IN (%s)"
                                               (cibus--sql-table 'intake) marks)
                                       foods)))
         (items (apply #'cibus--query 'recipe-items
                       (format "SELECT item_id, recipe_id FROM %s WHERE food_id IN (%s)"
                               (cibus--sql-table 'recipe-items) marks)
                       foods))
         (counts (delq nil (list (and entries (format "%d entr%s" (length entries)
                                                      (if (cdr entries) "ies" "y")))
                                 (and items (format "%d ingredient%s" (length items)
                                                    (if (cdr items) "s" "")))))))
    (unless (yes-or-no-p (cibus--prompt "Expunge %s from the database%s? " name
                                        (if counts
                                            (concat ", with "
                                                    (if (cdr foods) "their " "its ")
                                                    (string-join counts " and "))
                                          "")))
      (user-error "Canceled"))
    (when entries
      (tabularium-delete-rows (cibus--table 'intake) entries))
    (when items
      (tabularium-delete-rows (cibus--table 'recipe-items) (mapcar #'car items))
      (dolist (recipe (delete-dups (mapcar #'cadr items)))
        (cibus--recipe-sync recipe)))
    (tabularium-delete-rows (cibus--table 'foods) foods)
    (cibus--refresh)
    (message "Expunged %s" name)))

(provide 'cibus-food)

;;; cibus-food.el ends here
