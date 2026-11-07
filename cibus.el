;;; cibus.el --- Nutrition tracking on Tabularium  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; Author: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Maintainer: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (tabularium "0.8.0"))
;; Keywords: data, tools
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

;; Cibus keeps a food diary in a Tabularium database.  The name is the
;; Latin cibus, food.
;;
;; `cibus-create-database' writes the schema and creates the database.
;; Its tables are foods, each with its nutrients per serving or per
;; 100 g as its label gives them; batches cooked from foods, with their
;; nutrients per 100 g of the cooked weight; the items of each batch;
;; vessels, by their tare; intake, by the day; and goals.  Every
;; nutrient of `cibus-nutrients' is a column of foods, batches, batch
;; items, and intake, and those of `cibus-shown-nutrients' are the ones
;; shown day to day.  `cibus-label-standard' says whether foods are
;; entered as a label of the United States or of the European Union
;; gives them.
;;
;; The package adds to Tabularium:
;; - Open Food Facts lookups: a barcode entered in a food's form fills
;;   the form, and a barcode entered where a food is linked names the
;;   food, adding it first when it is new
;; - `cibus-batch-finalize', which records a batch as a food, and
;;   `cibus-batch-report', which shows what that food is
;; - `cibus-log' and `cibus-scan', which log food without a form
;; - `cibus-summary', a day's intake against its goals, in bars
;;
;; Setup:
;;
;;   (use-package cibus
;;     :after tabularium
;;     :custom (cibus-database "~/nutrition/nutrition.db")
;;     :config (cibus-mode 1))
;;
;; then `cibus-create-database' once.  Open Food Facts asks each client
;; to identify itself; see `cibus-off-user-agent'.
;;
;; The schema's formulas read computed columns and aggregate them with
;; `children', which Tabularium does from the release after 0.8.0.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabularium)

(defvar tabularium--switch-confirmed)
(defvar tabularium--creating-database)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-user-agent)
(defvar json-object-type)
(defvar json-key-type)
(defvar json-array-type)
(defvar json-null)
(defvar json-false)
(declare-function json-read-from-string "json" (string))
(declare-function org-read-date "org" (&optional with-time to-time from-string
                                                 prompt default-time default-input
                                                 inactive))
(declare-function url-hexify-string "url-util" (string &optional allowed-chars))

(defconst cibus-version "0.1.0"
  "Version of Cibus, as Open Food Facts is told it.")

;;; * 1 Options

(defgroup cibus nil
  "Nutrition tracking on Tabularium."
  :group 'tabularium
  :prefix "cibus-")

(defcustom cibus-database "~/nutrition/nutrition.db"
  "Database file the nutrition tables are kept in.
Its schema file, which Tabularium keeps beside it, is loaded when a
command needs a table and none is loaded."
  :type 'file)

(defcustom cibus-tables
  '((foods . "foods")
    (vessels . "vessels")
    (batches . "batches")
    (batch-items . "batch_items")
    (intake . "intake")
    (goals . "goals")
    (daily . "daily"))
  "Schema names of the tables, as (ROLE . NAME) pairs.
A schema name is shared by every database loaded, so a table another
database already calls `goals', say, is given another name here before
`cibus-create-database' writes the schema."
  :type '(alist :key-type symbol :value-type string))

(defcustom cibus-label-standard 'us
  "The nutrition labels foods are entered from.
`us': a label of the United States, which gives a food per serving,
sodium in milligrams, and carbohydrate with fiber counted in it.
`eu': a label of the European Union, as most of the world's are, which
gives a food per 100 g, salt in grams, and carbohydrate without fiber.

The schema `cibus-create-database' writes orders a food's form as the
label is ordered, starts a food per serving or per 100 g, and stores
sodium or salt, deriving the other.  A new entry of intake starts in
servings where its food has one under `us', and in grams otherwise."
  :type '(choice (const :tag "United States: per serving" us)
                 (const :tag "European Union and most others: per 100 g" eu)))

(defcustom cibus-nutrients
  '(;; As a United States label lists them.
    (kcal :label "Energy" :unit "kcal"
          :off (("energy-kcal" . 1) ("energy-kj" . 0.2390057) ("energy" . 0.2390057)))
    (fat :label "Fat" :unit "g" :off (("fat" . 1)))
    (satfat :label "Saturated fat" :unit "g" :off (("saturated-fat" . 1)))
    (transfat :label "Trans fat" :unit "g" :off (("trans-fat" . 1)))
    (cholesterol :label "Cholesterol" :unit "mg" :decimals 0
                 :off (("cholesterol" . 1000)))
    (sodium :label "Sodium" :unit "mg" :decimals 0
            :off (("sodium" . 1000) ("salt" . 400)))
    (carbs :label "Carbohydrate" :unit "g"
           :off (("carbohydrates" . 1))
           :off-us (("carbohydrates-total" . 1) ("carbohydrates" . 1)))
    (fiber :label "Fiber" :unit "g" :off (("fiber" . 1)))
    (sugars :label "Sugars" :unit "g" :off (("sugars" . 1)))
    (added_sugars :label "Added sugars" :unit "g" :off (("added-sugars" . 1)))
    (protein :label "Protein" :unit "g" :off (("proteins" . 1)))
    (vitamin_d :label "Vitamin D" :unit "µg" :off (("vitamin-d" . 1e6)))
    (calcium :label "Calcium" :unit "mg" :decimals 0 :off (("calcium" . 1000)))
    (iron :label "Iron" :unit "mg" :off (("iron" . 1000)))
    (potassium :label "Potassium" :unit "mg" :decimals 0 :off (("potassium" . 1000)))
    ;; Further fats and carbohydrates, and salt.
    (monofat :label "Monounsaturated fat" :unit "g" :off (("monounsaturated-fat" . 1)))
    (polyfat :label "Polyunsaturated fat" :unit "g" :off (("polyunsaturated-fat" . 1)))
    (omega3 :label "Omega-3 fat" :unit "g" :off (("omega-3-fat" . 1)))
    (omega6 :label "Omega-6 fat" :unit "g" :off (("omega-6-fat" . 1)))
    (starch :label "Starch" :unit "g" :off (("starch" . 1)))
    (polyols :label "Polyols" :unit "g" :off (("polyols" . 1)))
    (salt :label "Salt" :unit "g" :off (("salt" . 1) ("sodium" . 2.5)))
    ;; Vitamins.
    (vitamin_a :label "Vitamin A" :unit "µg" :off (("vitamin-a" . 1e6)))
    (vitamin_c :label "Vitamin C" :unit "mg" :off (("vitamin-c" . 1000)))
    (vitamin_e :label "Vitamin E" :unit "mg" :off (("vitamin-e" . 1000)))
    (vitamin_k :label "Vitamin K" :unit "µg" :off (("vitamin-k" . 1e6)))
    (thiamin :label "Thiamin" :unit "mg" :off (("vitamin-b1" . 1000)))
    (riboflavin :label "Riboflavin" :unit "mg" :off (("vitamin-b2" . 1000)))
    (niacin :label "Niacin" :unit "mg" :off (("vitamin-pp" . 1000)))
    (pantothenic :label "Pantothenic acid" :unit "mg" :off (("pantothenic-acid" . 1000)))
    (vitamin_b6 :label "Vitamin B6" :unit "mg" :off (("vitamin-b6" . 1000)))
    (biotin :label "Biotin" :unit "µg" :off (("biotin" . 1e6)))
    (folate :label "Folate" :unit "µg" :off (("vitamin-b9" . 1e6) ("folates" . 1e6)))
    (vitamin_b12 :label "Vitamin B12" :unit "µg" :off (("vitamin-b12" . 1e6)))
    (choline :label "Choline" :unit "mg" :decimals 0 :off (("choline" . 1000)))
    ;; Minerals.
    (phosphorus :label "Phosphorus" :unit "mg" :decimals 0 :off (("phosphorus" . 1000)))
    (magnesium :label "Magnesium" :unit "mg" :decimals 0 :off (("magnesium" . 1000)))
    (zinc :label "Zinc" :unit "mg" :off (("zinc" . 1000)))
    (copper :label "Copper" :unit "mg" :off (("copper" . 1000)))
    (manganese :label "Manganese" :unit "mg" :off (("manganese" . 1000)))
    (selenium :label "Selenium" :unit "µg" :off (("selenium" . 1e6)))
    (iodine :label "Iodine" :unit "µg" :off (("iodine" . 1e6)))
    (chloride :label "Chloride" :unit "mg" :decimals 0 :off (("chloride" . 1000)))
    (chromium :label "Chromium" :unit "µg" :off (("chromium" . 1e6)))
    (molybdenum :label "Molybdenum" :unit "µg" :off (("molybdenum" . 1e6)))
    (fluoride :label "Fluoride" :unit "mg" :off (("fluoride" . 1000)))
    ;; Others.
    (caffeine :label "Caffeine" :unit "mg" :decimals 0 :off (("caffeine" . 1000)))
    (alcohol :label "Alcohol" :unit "g" :off (("alcohol" . 0.789))))
  "Nutrients tracked, as (COLUMN . PLIST) pairs.
They are in the order a United States label lists them, and then by
kind.

COLUMN names the nutrient's column in foods, batches, batch items, and
intake.  PLIST gives its `:label' and `:unit', and the `:decimals' its
columns show when they are not those of the unit.  `:off' names the
Open Food Facts nutrients it is read from, as (NAME . FACTOR) pairs:
the first the product has, per 100 g, times FACTOR, since Open Food
Facts gives grams, kilojoules, and percent alcohol by volume.  `:off-us'
stands in for `:off' under the `us' standard.

`cibus-create-database' makes a column for each; one added later is
added to the schema file by hand, as any column is."
  :type '(alist :key-type symbol :value-type plist))

(defcustom cibus-shown-nutrients nil
  "Nutrients shown day to day, in the order the summary shows them.
Columns of `cibus-nutrients'.  The summary shows these, and every
nutrient when asked; the views `cibus-create-database' writes show
these, and hide the rest until a view is asked to show them.  Nil
means energy, protein, carbohydrate, fat, fiber, and sodium, or salt
under the `eu' standard."
  :type '(repeat symbol))

(defcustom cibus-meals
  '((4 . "breakfast") (11 . "lunch") (15 . "snack") (17 . "dinner") (21 . "snack"))
  "Meals by the hour each begins, as (HOUR . MEAL) pairs, earliest first.
A new intake form starts on the meal the hour falls in; the last runs
past midnight to the first.  Each MEAL is one of the meal choices of
the intake table."
  :type '(alist :key-type integer :value-type string))

(defcustom cibus-target-margin 0.1
  "Fraction of a goal within which it counts as reached.
A target is met within it to either side, and a maximum is warned of
within it below."
  :type 'number)

(defcustom cibus-bar-width 30
  "Columns a summary bar spans when its goal is reached."
  :type 'integer)

(defcustom cibus-off-url "https://world.openfoodfacts.org/api/v2/product/%s?fields=%s"
  "Address of an Open Food Facts product.
The first `%s' takes the barcode and the second the fields asked for."
  :type 'string)

(defcustom cibus-off-user-agent nil
  "What Cibus calls itself to Open Food Facts, or nil for its name and version.
Open Food Facts asks each client for a user agent of the form
NAME/VERSION (CONTACT), where CONTACT is an address at which the
person running it can be reached, as in \"cibus/0.1.0 (me@example.org)\"."
  :type '(choice (const :tag "Name and version" nil) string))

(defcustom cibus-off-timeout 10
  "Seconds to wait for Open Food Facts to answer."
  :type 'integer)

(defface cibus-bar
  '((t :inherit tabularium-highlight-fg-blue))
  "Face for a bar short of its goal."
  :group 'cibus)

(defface cibus-bar-met
  '((t :inherit tabularium-highlight-fg-green))
  "Face for a bar at its goal, or under a maximum."
  :group 'cibus)

(defface cibus-bar-near
  '((t :inherit tabularium-highlight-fg-amber))
  "Face for a bar nearing its maximum."
  :group 'cibus)

(defface cibus-bar-over
  '((t :inherit tabularium-highlight-fg-red))
  "Face for a bar past its maximum, or well past its target."
  :group 'cibus)

;;; * 2 Nutrients

(defconst cibus--eu-label-order
  '(kcal fat satfat monofat polyfat carbs sugars polyols starch fiber protein salt)
  "Nutrients in the order a European Union label lists them.")

(defun cibus--registry ()
  "Return `cibus-nutrients' in the order the label standard lists them."
  (if (eq cibus-label-standard 'eu)
      (append (delq nil (mapcar (lambda (c) (assq c cibus-nutrients))
                                cibus--eu-label-order))
              (seq-remove (lambda (n) (memq (car n) cibus--eu-label-order))
                          cibus-nutrients))
    cibus-nutrients))

(defun cibus--derived ()
  "Return the nutrients the label standard derives, as (COLUMN . FORMULA).
A label gives sodium or salt, never both; the one it does not give is
computed from the one it does."
  (if (eq cibus-label-standard 'eu)
      '((sodium . (* salt 400)))
    '((salt . (/ (* sodium 2.5) 1000)))))

(defun cibus--nutrient (column)
  "Return the plist `cibus-nutrients' gives nutrient COLUMN."
  (cdr (assq column cibus-nutrients)))

(defun cibus--label (column)
  "Return the label of nutrient COLUMN."
  (or (plist-get (cibus--nutrient column) :label) (symbol-name column)))

(defun cibus--unit (column)
  "Return the unit of nutrient COLUMN."
  (or (plist-get (cibus--nutrient column) :unit) ""))

(defun cibus--decimals (column)
  "Return the decimal places the columns of nutrient COLUMN show."
  (let ((plist (cibus--nutrient column)))
    (or (plist-get plist :decimals)
        (if (equal (plist-get plist :unit) "kcal") 0 1))))

(defun cibus--off-sources (column)
  "Return the Open Food Facts nutrients COLUMN is read from, under the standard."
  (let ((plist (cibus--nutrient column)))
    (or (and (eq cibus-label-standard 'us) (plist-get plist :off-us))
        (plist-get plist :off))))

(defun cibus--shown-columns ()
  "Return the nutrients shown day to day, as `cibus-shown-nutrients' names them."
  (or cibus-shown-nutrients
      (list 'kcal 'protein 'carbs 'fat 'fiber
            (if (eq cibus-label-standard 'eu) 'salt 'sodium))))

(defun cibus--food-columns ()
  "Return the columns of the loaded foods schema, or nil when it is not loaded."
  (plist-get (tabularium--get-schema (cibus--schema 'foods)) :columns))

(defun cibus--nutrients ()
  "Return the nutrients tracked, as columns, in the order the standard lists them.
Those the foods table has, once it is loaded; every one before."
  (let ((columns (mapcar (lambda (c) (plist-get c :name)) (cibus--food-columns))))
    (delq nil (mapcar (lambda (n)
                        (and (or (null columns) (memq (car n) columns)) (car n)))
                      (cibus--registry)))))

(defun cibus--stored-nutrients ()
  "Return the nutrients kept in a food's row rather than derived, as columns."
  (let ((columns (cibus--food-columns)))
    (seq-remove (lambda (n)
                  (if columns
                      (tabularium--computed-column-p
                       (cl-find-if (lambda (c) (eq (plist-get c :name) n)) columns))
                    (assq n (cibus--derived))))
                (cibus--nutrients))))

(defun cibus--shown ()
  "Return the nutrients shown day to day that are tracked, as columns."
  (let ((tracked (cibus--nutrients)))
    (seq-filter (lambda (n) (memq n tracked)) (cibus--shown-columns))))

;;; * 3 Tables

;;; ** 3.1 Where They Are

(defun cibus--schema (role)
  "Return the schema name of the table playing ROLE."
  (or (alist-get role cibus-tables)
      (error "No table plays the role `%s' in `cibus-tables'" role)))

(defun cibus--check-tabularium ()
  "Signal unless Tabularium computes what the nutrition schema asks of it.
Its formulas read computed columns and aggregate them with `children'."
  (unless (and (fboundp 'tabularium-compute--op)
               (tabularium-compute--op 'sum-expr))
    (user-error "Cibus needs a Tabularium whose `children' aggregates computed columns, newer than 0.8.0")))

(defun cibus--ensure-loaded ()
  "Load the schema file of `cibus-database', unless its tables are known."
  (cibus--check-tabularium)
  (unless (tabularium--get-schema (cibus--schema 'intake))
    (let ((db (expand-file-name cibus-database)))
      (unless (file-exists-p (tabularium-registry--schema-file-for-db db))
        (user-error "No schema file beside %s; set `cibus-database', or create one with `cibus-create-database'"
                    (abbreviate-file-name db)))
      (tabularium-registry--ensure-schema-loaded db)
      (unless (tabularium--get-schema (cibus--schema 'intake))
        (user-error "The schema of %s declares no table `%s'"
                    (abbreviate-file-name db) (cibus--schema 'intake))))))

(defmacro cibus--with-table (role &rest body)
  "Run BODY with the table playing ROLE open, as `tabularium--in-schema' does.
The connection open before is restored after, so a database open
elsewhere is left as it was."
  (declare (indent 1) (debug t))
  `(progn
     (cibus--ensure-loaded)
     (let ((tabularium--db tabularium--db))
       (tabularium--in-schema (cibus--schema ,role)
         (tabularium--ensure-db)
         ,@body))))

(defun cibus--role-of (schema-name)
  "Return the role of the table SCHEMA-NAME names, or nil."
  (car (rassoc schema-name cibus-tables)))

(defun cibus--open (role)
  "Make the table playing ROLE the open one, as stepping to it does.
A table of the same database is stepped to without asking; one of
another is opened as `tabularium-open' opens it."
  (cibus--ensure-loaded)
  (let* ((name (cibus--schema role))
         (here tabularium--current-schema-name)
         (sibling (and here
                       (tabularium--same-file-p
                        (plist-get (tabularium--get-schema here) :file)
                        (plist-get (tabularium--get-schema name) :file)))))
    (unless (equal here name)
      (let ((tabularium--switch-confirmed sibling))
        (tabularium-open name)))))

;;; ** 3.2 Reading

(defun cibus--query (role sql &rest params)
  "Return the result of SQL with PARAMS, with the table playing ROLE open."
  (cibus--with-table role
    (tabularium-db-query tabularium--db sql params)))

(defun cibus--table (role)
  "Return the relation of the table playing ROLE."
  (cibus--ensure-loaded)
  (tabularium-schema-table (tabularium--get-schema (cibus--schema role))))

(defun cibus--rows (role where &rest params)
  "Return the rows of the table playing ROLE matching WHERE with PARAMS.
Each is an alist over every column, the computed ones included, in the
order of the table's key."
  (cibus--with-table role
    (let* ((columns (tabularium--schema-columns))
           (key (symbol-name (tabularium--primary-key-name)))
           (sql (format "SELECT %s FROM %s WHERE %s ORDER BY %s"
                        (string-join (tabularium--build-select-with-computed columns)
                                     ", ")
                        (tabularium-schema-table) where key)))
      (mapcar (lambda (row)
                (cl-mapcar (lambda (c v) (cons (plist-get c :name) v)) columns row))
              (tabularium-db-query tabularium--db sql params)))))

(defun cibus--row (role id)
  "Return row ID of the table playing ROLE, computed columns included, or nil."
  (car (cibus--rows role (format "%s = ?" (cibus--key role)) id)))

(defun cibus--key (role)
  "Return the name of the key column of the table playing ROLE, as a string."
  (cibus--with-table role
    (symbol-name (tabularium--primary-key-name))))

(defun cibus--number (value)
  "Return VALUE as a number, or nil when it is empty or not one."
  (cond ((numberp value) value)
        ((and (stringp value)
              (string-match-p "\\`[ \t]*[-+]?[0-9]*\\.?[0-9]+\\(?:[eE][-+]?[0-9]+\\)?[ \t]*\\'"
                              value))
         (string-to-number value))))

(defun cibus--round (value)
  "Return VALUE to two places, or to three figures under one.
An integer when it is whole.  Three figures keep what is weighed in
fractions of a gram, as salt is, from being rounded away."
  (let* ((places (if (and (/= value 0) (< (abs value) 1))
                     (min 6 (- 2 (floor (log (abs value) 10))))
                   2))
         (scale (expt 10.0 places))
         (rounded (/ (round (* value scale)) scale)))
    (if (= rounded (ftruncate rounded)) (truncate rounded) rounded)))

(defun cibus--same-p (a b)
  "Return non-nil when A and B are the same value, numbers by number."
  (if (and (numberp a) (numberp b)) (= a b) (equal a b)))

;;; ** 3.3 Writing

(defun cibus--insert (role values)
  "Add VALUES, an alist, as a row of the table playing ROLE.
Recorded for undo in that table, as a row entered there is.  Return
the new row's key."
  (cibus--with-table role
    (tabularium--ensure-writable "add a row")
    (pcase-let ((`(,id . ,written)
                 (tabularium--reporting-constraints
                   (tabularium--insert-row values))))
      (tabularium--undo-push (list :type 'insert :row id :data written))
      (tabularium--invalidate-cache)
      id)))

(defun cibus--update (role id values)
  "Set the columns VALUES names in row ID of the table playing ROLE.
An empty link is written as a form writes it, as NULL.  Recorded for
undo in that table as one change.  Return the number of columns
changed."
  (cibus--with-table role
    (tabularium--ensure-writable "change a row")
    (let* ((old (tabularium--get-row-by-id id))
           (ops (delq nil
                      (mapcar (lambda (cell)
                                (let ((was (alist-get (car cell) old)))
                                  (unless (cibus--same-p was (cdr cell))
                                    (list :type 'update :row id :column (car cell)
                                          :old was :new (cdr cell)))))
                              (tabularium--write-ready values)))))
      (when ops
        (tabularium--reporting-constraints
          (tabularium-db-update tabularium--db (tabularium-schema-table)
                                (mapcar (lambda (op)
                                          (cons (plist-get op :column)
                                                (plist-get op :new)))
                                        ops)
                                (tabularium--primary-key-name) id))
        (tabularium--undo-push (tabularium--as-one-operation ops))
        (tabularium--invalidate-cache))
      (length ops))))

(defun cibus--refresh ()
  "Bring the views of the nutrition tables, and the Cibus buffers, up to date."
  (let ((file (expand-file-name cibus-database)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (with-demoted-errors "Cibus could not refresh a buffer: %S"
          (cond
           ((derived-mode-p 'tabularium-view-mode)
            (let ((plist (tabularium--get-schema (tabularium--schema-name))))
              (when (and plist (tabularium--same-file-p (plist-get plist :file) file))
                (revert-buffer))))
           ((derived-mode-p 'cibus-summary-mode 'cibus-batch-mode)
            (tabularium-details-refresh))))))))

;;; * 4 The Schema

(defun cibus--nutrient-formula (role column)
  "Return the formula column COLUMN of the table playing ROLE computes, or nil.
Nil for a nutrient a food stores.  An entry and a batch item compute
what their grams of their food hold, and a batch what its items hold,
per 100 g of what it weighs cooked."
  (pcase role
    ('foods
     (when-let* ((form (alist-get column (cibus--derived))))
       (list 'tabularium-compute form)))
    ((or 'batch-items 'intake)
     `(tabularium-compute (/ (* grams (parent food_id ,column))
                             (parent food_id basis_g))))
    ('batches
     `(tabularium-compute (/ (* 100 (children ,(cibus--schema 'batch-items) :sum ,column))
                             cooked_g)))))

(defun cibus--nutrient-column (role column)
  "Return the column nutrient COLUMN is in the table playing ROLE."
  (let ((label (format "%s (%s)" (cibus--label column) (cibus--unit column)))
        (formula (cibus--nutrient-formula role column)))
    (append (list :name column :label label :type 'number
                  :width (max 7 (string-width label))
                  :decimals (cibus--decimals column))
            (unless (memq column (cibus--shown-columns)) (list :hidden t))
            (and formula (list :computed formula)))))

(defun cibus--nutrient-columns (role)
  "Return the columns of every nutrient in the table playing ROLE."
  (mapcar (lambda (n) (cibus--nutrient-column role (car n))) (cibus--registry)))

(defun cibus--food-link (&optional required)
  "Return the columns linking a row to its food, the link REQUIRED or not.
The link itself, and the food's name and brand as a view shows them."
  (list (append (list :name 'food_id :label "Food" :type 'integer)
                (and required (list :required t))
                (list :hidden t :fk (list :schema (cibus--schema 'foods)
                                          :display '(name brand))))
        (list :name 'food :label "Food" :type 'text :width 30
              :computed '(tabularium-compute
                           (if (empty-p (parent food_id brand))
                               (parent food_id name)
                             (concat (parent food_id name) " ("
                                     (parent food_id brand) ")"))))))

(defun cibus--amount-columns (unit)
  "Return the columns of an amount of food, in UNIT by default, and its grams."
  (list (list :name 'amount :label "Amount" :type 'number :required t :width 7)
        (list :name 'unit :label "Unit" :type 'choice :choice '("g" "serving")
              :default unit :width 7)
        (list :name 'grams :label "Grams" :type 'number :decimals 0 :width 7
              :computed '(tabularium-compute
                           (if (= unit "serving")
                               (* amount (parent food_id serving_g))
                             amount)))))

(defun cibus--schemata (file)
  "Return the schemata of a nutrition database at FILE, as (NAME . PLIST) pairs."
  (let* ((us (not (eq cibus-label-standard 'eu)))
         (foods (cibus--schema 'foods))
         (batches (cibus--schema 'batches))
         (batch-items (cibus--schema 'batch-items))
         (intake (cibus--schema 'intake))
         (shown (cibus--shown-columns)))
    (list
     (cons foods
           (list :file file :table "foods" :label "Foods"
                 :columns
                 (append
                  (list '(:name food_id :label "ID" :type integer :pk t :width 5)
                        '(:name barcode :label "Barcode" :type text :width 14
                                :pattern "\\`[0-9]\\{8,14\\}\\'"
                                :pattern-help "A barcode is 8 to 14 digits")
                        '(:name name :label "Name" :type text :required t :width 30)
                        '(:name brand :label "Brand" :type text :width 16
                                :complete historical)
                        '(:name source :label "Source" :type choice
                                :choice ("label" "off" "usda" "batch" "other")
                                :default "label" :width 6)
                        (list :name 'per :label "Per" :type 'choice
                              :choice '("serving" "100 g" "100 ml")
                              :default (if us "serving" "100 g") :width 7)
                        '(:name serving :label "Serving" :type text :width 14)
                        '(:name serving_g :label "Serving (g)" :type number
                                :decimals 0 :width 11)
                        '(:name basis_g :label "Per (g)" :type number :decimals 0
                                :width 7 :hidden t
                                :computed (tabularium-compute
                                            (if (= per "serving") serving_g 100))))
                  (cibus--nutrient-columns 'foods)
                  (list (list :name 'batch_id :label "Batch" :type 'integer :hidden t
                              :fk (list :schema batches :on-delete 'set-null
                                        :display '(name made_on)))
                        '(:name notes :label "Notes" :type text :long t :hidden t)))
                 :default-sort '((name . asc))))
     (cons (cibus--schema 'vessels)
           (list :file file :table "vessels" :label "Vessels"
                 :columns '((:name vessel_id :label "ID" :type integer :pk t :width 5)
                            (:name name :label "Name" :type text :required t :width 28)
                            (:name tare_g :label "Tare (g)" :type number :required t
                                   :decimals 0 :width 8))))
     (cons batches
           (list :file file :table "batches" :label "Batches"
                 :columns
                 (append
                  (list '(:name batch_id :label "ID" :type integer :pk t :width 5)
                        '(:name name :label "Name" :type text :required t :width 24
                                :complete historical)
                        '(:name made_on :label "Made" :type date :required t
                                :default today)
                        (list :name 'vessel_id :label "Vessel" :type 'integer :hidden t
                              :fk (list :schema (cibus--schema 'vessels)
                                        :on-delete 'set-null :display 'name))
                        '(:name vessel :label "Vessel" :type text :width 18
                                :computed (tabularium-compute (parent vessel_id name)))
                        '(:name gross_g :label "Gross (g)" :type number :decimals 0
                                :width 9)
                        '(:name servings :label "Servings" :type number :width 8)
                        (list :name 'raw_g :label "Raw (g)" :type 'number :decimals 0
                              :width 8
                              :computed `(tabularium-compute
                                           (children ,batch-items :sum grams)))
                        '(:name cooked_g :label "Cooked (g)" :type number :decimals 0
                                :width 10
                                :computed (tabularium-compute
                                            (if (empty-p gross_g)
                                                raw_g
                                              (- gross_g
                                                 (coalesce (parent vessel_id tare_g) 0)))))
                        '(:name serving_g :label "Serving (g)" :type number :decimals 0
                                :width 11
                                :computed (tabularium-compute (/ cooked_g servings)))
                        '(:name basis_g :label "Per (g)" :type number :decimals 0
                                :width 7 :computed (tabularium-compute 100)))
                  (cibus--nutrient-columns 'batches)
                  (list '(:name notes :label "Notes" :type text :long t :hidden t)))
                 :default-sort '((made_on . desc))))
     (cons batch-items
           (list :file file :table "batch_items" :label "Batch items"
                 :columns
                 (append
                  (list '(:name item_id :label "ID" :type integer :pk t :width 5)
                        (list :name 'batch_id :label "Batch" :type 'integer :required t
                              :hidden t
                              :fk (list :schema batches :on-delete 'cascade
                                        :display '(name made_on)))
                        '(:name batch :label "Batch" :type text :width 24
                                :computed (tabularium-compute
                                            (concat (parent batch_id name) " "
                                                    (parent batch_id made_on)))))
                  (cibus--food-link t)
                  (cibus--amount-columns "g")
                  (cibus--nutrient-columns 'batch-items))
                 :default-sort '((batch_id . desc) (item_id . asc))))
     (cons intake
           (list :file file :table "intake" :label "Intake"
                 :columns
                 (append
                  (list '(:name intake_id :label "ID" :type integer :pk t :width 5)
                        '(:name eaten_on :label "Date" :type date :required t
                                :default today)
                        '(:name meal :label "Meal" :type choice
                                :choice ("breakfast" "lunch" "dinner" "snack")
                                :width 9))
                  (cibus--food-link t)
                  (cibus--amount-columns (if us "serving" "g"))
                  (cibus--nutrient-columns 'intake))
                 :default-sort '((eaten_on . desc) (intake_id . desc))
                 :quick-entry-columns '(meal food_id amount unit)
                 :views '((:label "Today" :filter "eaten_on = date('now', 'localtime')")
                          (:label "Last 7 days"
                                  :filter "eaten_on > date('now', 'localtime', '-7 days')"))))
     (cons (cibus--schema 'goals)
           (list :file file :table "goals" :label "Goals"
                 :columns
                 (list '(:name goal_id :label "ID" :type integer :pk t :width 5)
                       (list :name 'nutrient :label "Nutrient" :type 'choice :required t
                             :choice (mapcar (lambda (n) (symbol-name (car n)))
                                             (cibus--registry))
                             :width 12)
                       '(:name kind :label "Kind" :type choice :required t
                               :choice ("target" "minimum" "maximum")
                               :default "target" :width 8)
                       '(:name amount :label "Amount" :type number :required t :width 8)
                       '(:name since :label "Since" :type date :required t
                               :default today))
                 :default-sort '((nutrient . asc) (since . desc))))
     (cons (cibus--schema 'daily)
           (list :file file :label "Daily totals"
                 :columns (mapcar (lambda (n)
                                    (list :name (intern (format "sum_%s" n))
                                          :decimals (cibus--decimals n)))
                                  shown)
                 :pivot (list :source intake
                              :rows '((eaten_on :by day))
                              :measures (mapcar (lambda (n) (list :sum n)) shown))
                 :default-sort '((eaten_on_day . desc)))))))

;;;###autoload
(defun cibus-create-database (file)
  "Write the schema of a nutrition database for FILE, and create the database.
The schema follows `cibus-label-standard', `cibus-nutrients', and
`cibus-shown-nutrients' as they are set now, and is written beside
FILE, where Tabularium keeps a database's schema.  From then on it is
an ordinary schema file.  `cibus-database' is set to FILE for the
session."
  (interactive
   (progn
     (cibus--check-tabularium)
     (list (read-file-name (tabularium--prompt "Nutrition database: ")
                           (file-name-directory (expand-file-name cibus-database))
                           nil nil (file-name-nondirectory cibus-database)))))
  (cibus--check-tabularium)
  (let* ((file (expand-file-name file))
         (schema-file (tabularium-registry--schema-file-for-db file))
         (names (mapcar #'cdr cibus-tables))
         (taken (seq-filter #'tabularium--get-schema names))
         (elsewhere (not (equal file (expand-file-name cibus-database)))))
    ;; Refused before anything is written.
    (when (or (file-exists-p file) (file-exists-p schema-file))
      (user-error "%s exists already; open it with `tabularium-open'"
                  (abbreviate-file-name (if (file-exists-p file) file schema-file))))
    (when taken
      (user-error "Tables named %s are loaded already; name them otherwise in `cibus-tables'"
                  (mapconcat (lambda (n) (format-message "`%s'" n)) taken ", ")))
    (condition-case err
        (progn
          ;; With the home directory written as `~', so that the file
          ;; still names the database where the home directory is elsewhere.
          (dolist (schema (cibus--schemata (abbreviate-file-name file)))
            (apply #'tabularium-define-schema (car schema) (cdr schema)))
          (apply #'tabularium-define-table-order
                 (mapcar #'cibus--schema
                         '(intake daily foods batches batch-items vessels goals))))
      ;; A schema refused, from a nutrient misnamed, say: none is kept,
      ;; or the next attempt would find its names taken.
      (error
       (setq tabularium-schemata
             (seq-remove (lambda (s) (member (car s) names)) tabularium-schemata))
       (signal (car err) (cdr err))))
    (make-directory (file-name-directory file) t)
    (tabularium--save-schema-to-file (cibus--schema 'foods))
    (setq cibus-database (abbreviate-file-name file))
    (let ((tabularium--creating-database t))
      (cibus--open 'intake))
    (message "%s" (format-message "Created %s, with its schema in %s%s"
                                  (abbreviate-file-name file)
                                  (file-name-nondirectory schema-file)
                                  (if elsewhere
                                      "; set `cibus-database' to it to keep using it"
                                    "")))))

;;; * 5 Open Food Facts

(defconst cibus--off-fields
  (concat "product_name,product_name_en,generic_name,brands,quantity,"
          "serving_size,serving_quantity,nutriments,nutrition")
  "The fields of a product asked of Open Food Facts.")

(defun cibus--user-agent ()
  "Return what Open Food Facts is told Cibus is."
  (or cibus-off-user-agent
      (format "cibus/%s (GNU Emacs %s)" cibus-version emacs-version)))

(defun cibus--json-read (string)
  "Return the JSON in STRING as alists keyed by symbols, null and false as nil."
  (if (and (fboundp 'json-parse-string)
           (or (not (fboundp 'json-available-p)) (json-available-p)))
      (json-parse-string string :object-type 'alist
                         :null-object nil :false-object nil)
    (require 'json)
    (let ((json-object-type 'alist)
          (json-key-type 'symbol)
          (json-array-type 'vector)
          (json-null nil)
          (json-false nil))
      (json-read-from-string string))))

(defun cibus--off-request (barcode)
  "Ask Open Food Facts for the product BARCODE.
Return (STATUS . JSON), the HTTP status and the parsed answer.  Signals
when no answer comes."
  (require 'url)
  (let* ((url-user-agent (cibus--user-agent))
         (buffer (url-retrieve-synchronously
                  (format cibus-off-url (url-hexify-string barcode) cibus--off-fields)
                  t t cibus-off-timeout)))
    (unless buffer
      (error "Open Food Facts did not answer within %d seconds" cibus-off-timeout))
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (if (and (boundp 'url-http-end-of-headers)
                              (markerp url-http-end-of-headers))
                         url-http-end-of-headers
                       (point-min)))
          (cons (and (boundp 'url-http-response-status) url-http-response-status)
                (let ((body (string-trim
                             (decode-coding-string
                              (buffer-substring-no-properties (point) (point-max))
                              'utf-8))))
                  (and (string-prefix-p "{" body)
                       (cibus--json-read body)))))
      (kill-buffer buffer))))

(defun cibus-off-product (barcode)
  "Return the Open Food Facts product BARCODE names, as an alist, or nil.
Nil when Open Food Facts has no such product.  A barcode shorter than
thirteen digits, as a UPC is, is asked for again padded with zeros, the
form Open Food Facts keeps it in.  Signals when Open Food Facts cannot
be asked or answers with an error."
  (let ((codes (delete-dups
                (list barcode
                      (if (< (length barcode) 13)
                          (concat (make-string (- 13 (length barcode)) ?0) barcode)
                        barcode))))
        (product nil))
    (while (and codes (not product))
      (pcase-let ((`(,status . ,json) (cibus--off-request (pop codes))))
        (pcase status
          (200 (setq product (alist-get 'product json)))
          (404 nil)
          (_ (error "Open Food Facts answered %s" (or status "nothing"))))))
    product))

(defun cibus--off-aggregated (product)
  "Return the nutrients PRODUCT gives per 100 g or 100 ml, in the newer form.
That is the aggregated set of its `nutrition', or nil when it has none
per 100 g or 100 ml."
  (let ((set (alist-get 'aggregated_set (alist-get 'nutrition product))))
    (and (member (alist-get 'per set) '("100g" "100ml"))
         (alist-get 'nutrients set))))

(defun cibus--off-aggregated-value (nutrients name)
  "Return the amount of nutrient NAME among NUTRIENTS, in grams, or nil.
Energy is returned in its own unit."
  (let* ((entry (alist-get (intern name) nutrients))
         (value (cibus--number (alist-get 'value entry))))
    (when value
      (pcase (alist-get 'unit entry)
        ("mg" (/ value 1000.0))
        ((or "µg" "μg" "mcg") (/ value 1e6))
        (_ value)))))

(defun cibus--off-nutrient (product sources)
  "Return what PRODUCT gives per 100 g of the first of SOURCES it has, or nil.
SOURCES are (NAME . FACTOR) pairs, as `cibus-nutrients' gives them."
  (let ((legacy (alist-get 'nutriments product))
        (aggregated (cibus--off-aggregated product)))
    (cl-some (lambda (source)
               (let ((value (or (cibus--number
                                 (alist-get (intern (concat (car source) "_100g")) legacy))
                                (cibus--off-aggregated-value aggregated (car source)))))
                 (and value (* value (cdr source)))))
             sources)))

(defun cibus--off-per-ml-p (product)
  "Return non-nil when PRODUCT is a drink, measured per 100 ml."
  (let ((per (alist-get 'per (alist-get 'aggregated_set (alist-get 'nutrition product))))
        (quantity (alist-get 'quantity product)))
    (or (equal per "100ml")
        (and (stringp quantity)
             (string-match-p "[0-9] *\\(?:ml\\|cl\\|dl\\|l\\|fl\\.? *oz\\)\\b"
                             (downcase quantity))))))

(defun cibus-off-food (product barcode &optional nutrients)
  "Return the food Open Food Facts PRODUCT describes, as foods row values.
BARCODE is the product's barcode, and NUTRIENTS the columns to fill,
those a food stores by default.  The values are per 100 g, or per
100 ml for a drink, and the serving is the product's.  A nutrient the
product lacks is left out, rather than written as zero."
  (let* ((name (seq-find (lambda (s) (and (stringp s) (not (string-blank-p s))))
                         (list (alist-get 'product_name product)
                               (alist-get 'product_name_en product)
                               (alist-get 'generic_name product))))
         (brands (alist-get 'brands product))
         (brand (and (stringp brands)
                     (string-trim (car (split-string brands ",")))))
         (serving (alist-get 'serving_size product))
         (serving-g (cibus--number (alist-get 'serving_quantity product))))
    (append
     (list (cons 'barcode barcode)
           (cons 'name (string-trim (or name (format "Product %s" barcode))))
           (cons 'brand (or brand ""))
           (cons 'source "off")
           (cons 'per (if (cibus--off-per-ml-p product) "100 ml" "100 g"))
           (cons 'serving (if (stringp serving) (string-trim serving) ""))
           (cons 'serving_g (if (and serving-g (> serving-g 0)) (cibus--round serving-g) "")))
     (delq nil (mapcar (lambda (column)
                         (when-let* ((value (cibus--off-nutrient
                                             product (cibus--off-sources column))))
                           (cons column (cibus--round value))))
                       (or nutrients (cibus--stored-nutrients)))))))

;;; * 6 Foods

;;; ** 6.1 Barcodes

(defun cibus--barcode-p (value)
  "Return non-nil when VALUE is a barcode, of eight to fourteen digits."
  (and (stringp value)
       (string-match-p "\\`[0-9]\\{8,14\\}\\'" (string-trim value))))

(defun cibus--food-with-barcode (barcode)
  "Return (KEY NAME BRAND) of the food with BARCODE, or nil.
Leading zeros are not compared, so a UPC finds the EAN it is part of."
  (car (cibus--query 'foods
                     (format "SELECT food_id, name, brand FROM %s WHERE barcode <> '' \
AND ltrim(barcode, '0') = ltrim(?, '0') ORDER BY food_id DESC LIMIT 1"
                             (cibus--table 'foods))
                     (string-trim barcode))))

(defun cibus--describe-food (name brand)
  "Return NAME, with BRAND after it when there is one."
  (if (tabularium--blank-p brand) name (format "%s (%s)" name brand)))

(defun cibus-food-for-barcode (barcode)
  "Return the key of the food with BARCODE, adding it when it is new.
A new food is asked of Open Food Facts and added once confirmed.
Nil when there is none to add or the addition is declined."
  (setq barcode (string-trim barcode))
  (if-let* ((known (cibus--food-with-barcode barcode)))
      (progn
        (message "%s" (format-message "Barcode %s is `%s'" barcode
                                      (cibus--describe-food (nth 1 known) (nth 2 known))))
        (car known))
    (message "Asking Open Food Facts about %s..." barcode)
    (let ((product (cibus-off-product barcode)))
      (if (null product)
          (progn
            (message "Open Food Facts has no product %s; enter it from its label" barcode)
            nil)
        (let* ((values (cibus-off-food product barcode))
               (shown (cibus--describe-food (alist-get 'name values)
                                            (alist-get 'brand values)))
               (energy (alist-get 'kcal values)))
          (when (y-or-n-p
                 (tabularium--prompt "Add `%s'%s to the foods? " shown
                                     (if energy
                                         (format ", %s kcal per %s" energy
                                                 (alist-get 'per values))
                                       "")))
            (prog1 (cibus--insert 'foods values)
              (cibus--refresh))))))))

;;; ** 6.2 Choosing a Food

(defun cibus--food-candidates ()
  "Return the foods as completion candidates, the most recently eaten first.
Each is its name and brand, and carries its key as the property
`tabularium-fk-key', as a link's candidates do."
  (let* ((rows (cibus--query
                'foods
                (format "SELECT f.food_id, f.name, f.brand FROM %s AS f \
LEFT JOIN %s AS i ON i.food_id = f.food_id GROUP BY f.food_id \
ORDER BY MAX(i.intake_id) IS NULL, MAX(i.intake_id) DESC, f.name"
                        (cibus--table 'foods) (cibus--table 'intake))))
         (texts (mapcar (lambda (r)
                          (string-join (seq-remove #'tabularium--blank-p
                                                   (list (nth 1 r) (nth 2 r)))
                                       tabularium-fk-display-separator))
                        rows)))
    (cl-mapcar (lambda (r text)
                 (propertize (if (> (seq-count (apply-partially #'equal text) texts) 1)
                                 (format "%s #%s" text (car r))
                               text)
                             'tabularium-fk-key (format "%s" (car r))))
               rows texts)))

(defun cibus--read-food ()
  "Read a food by its name, or by a barcode, and return its key.
A barcode no food has is asked of Open Food Facts."
  (let* ((candidates (cibus--food-candidates))
         (answer (completing-read
                  (tabularium--prompt "Food or barcode: ")
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action candidates string pred)))))
         (key (tabularium--fk-candidate-value answer candidates)))
    (cond
     ((tabularium--blank-p answer) (user-error "No food given"))
     ;; A candidate chosen, whose key is not its text.
     ((not (equal key answer)) (string-to-number key))
     ((cibus--barcode-p answer)
      (or (cibus-food-for-barcode answer) (user-error "No food logged")))
     ;; A key typed out.
     ((and (string-match-p "\\`[0-9]+\\'" answer)
           (cibus--query 'foods (format "SELECT 1 FROM %s WHERE food_id = ?"
                                        (cibus--table 'foods))
                         (string-to-number answer)))
      (string-to-number answer))
     (t (user-error "No food is `%s'" answer)))))

(defun cibus--food-facts (id)
  "Return (NAME BRAND SERVING-G SERVING) of food ID, or nil."
  (car (cibus--query 'foods
                     (format "SELECT name, brand, serving_g, serving FROM %s WHERE food_id = ?"
                             (cibus--table 'foods))
                     id)))

(defun cibus--food-text (id)
  "Return the name and brand of food ID, for a message."
  (pcase-let ((`(,name ,brand . ,_) (cibus--food-facts id)))
    (if name (cibus--describe-food name brand) (format "food #%s" id))))

(defun cibus--food-serving (id)
  "Return the grams of a serving of food ID, or nil when it gives none."
  (let ((grams (cibus--number (nth 2 (cibus--food-facts id)))))
    (and grams (> grams 0) grams)))

;;; ** 6.3 Amounts

(defun cibus--amount-text (amount unit)
  "Return AMOUNT of UNIT as text: \"150 g\", \"1 serving\", \"2.5 servings\"."
  (let ((number (cibus--weight (or (cibus--number amount) 0))))
    (if (equal unit "serving")
        (format "%s serving%s" number (if (equal number "1") "" "s"))
      (format "%s g" number))))

(defun cibus--parse-amount (text unit)
  "Return TEXT read as an amount, (AMOUNT . UNIT), or nil when it is none.
TEXT is a number or a fraction, as 1.5 or 1/2, in UNIT unless a unit
follows it: \"g\" or \"grams\" for grams, \"s\" or \"servings\" for
servings."
  (when (string-match (concat "\\`[ \t]*\\([0-9]*\\.?[0-9]+\\)\\(?:/\\([0-9]+\\)\\)?"
                              "[ \t]*\\([[:alpha:]]*\\)[ \t]*\\'")
                      text)
    (let* ((over (and (match-beginning 2) (string-to-number (match-string 2 text))))
           (number (if over
                       (and (> over 0) (/ (string-to-number (match-string 1 text))
                                          (float over)))
                     (string-to-number (match-string 1 text))))
           (word (downcase (match-string 3 text))))
      (when (and number (> number 0))
        (cond ((string-empty-p word) (cons number unit))
              ((member word '("g" "gram" "grams")) (cons number "g"))
              ((member word '("s" "serving" "servings")) (cons number "serving")))))))

(defun cibus--default-unit (food)
  "Return the unit an amount of FOOD is read in by default."
  (if (and (eq cibus-label-standard 'us) (cibus--food-serving food)) "serving" "g"))

(defun cibus--read-amount (food)
  "Read an amount of FOOD, and return it as (AMOUNT . UNIT).
A plain number is in servings where FOOD has a serving under the `us'
standard, and in grams otherwise; a unit after it says which."
  (let* ((unit (cibus--default-unit food))
         (prompt (tabularium--prompt
                  (cond ((equal unit "serving") "Servings of `%s' [1, or as 150 g]: ")
                        ((cibus--food-serving food) "Grams of `%s' [or as 1.5 servings]: ")
                        (t "Grams of `%s': "))
                  (cibus--food-text food))))
    (catch 'done
      (while t
        (let* ((text (string-trim (read-string prompt)))
               (amount (if (and (string-empty-p text) (equal unit "serving"))
                           (cons 1 "serving")
                         (cibus--parse-amount text unit))))
          (cond
           ((null amount)
            (message "Give a number, with g or servings after it if need be")
            (sit-for 1))
           ((and (equal (cdr amount) "serving") (not (cibus--food-serving food)))
            (message "%s" (format-message "`%s' has no serving size; give grams"
                                          (cibus--food-text food)))
            (sit-for 1))
           (t (throw 'done amount))))))))

;;; * 7 Intake

(defvar-local cibus-summary--day nil
  "The day the summary shows, as a time at its noon.")

(defun cibus--noon (&optional time)
  "Return noon of the day of TIME, now by default."
  (let ((d (decode-time time)))
    (encode-time (list 0 0 12 (decoded-time-day d) (decoded-time-month d)
                       (decoded-time-year d) nil -1 nil))))

(defun cibus--date (time)
  "Return the day of TIME as Tabularium writes a date."
  (format-time-string tabularium-date-format time))

(defun cibus--meal-choices ()
  "Return the meal choices of the intake table."
  (cibus--with-table 'intake
    (plist-get (tabularium--column-by-name 'meal) :choice)))

(defun cibus--meal-at (hour)
  "Return the meal `cibus-meals' places at HOUR."
  (cdr (or (car (last (seq-filter (lambda (m) (<= (car m) hour)) cibus-meals)))
           (car (last cibus-meals)))))

(defun cibus--read-meal ()
  "Read a meal, the one the hour suggests by default."
  (let ((default (cibus--meal-at (decoded-time-hour (decode-time)))))
    (completing-read (tabularium--prompt "Meal [%s]: " default)
                     (cibus--meal-choices) nil t nil nil default)))

(defun cibus--summary-day ()
  "Return the day of the current summary, or nil outside one."
  (and (derived-mode-p 'cibus-summary-mode) cibus-summary--day))

;;;###autoload
(defun cibus-log (food amount unit meal &optional day)
  "Log AMOUNT of FOOD, in UNIT, eaten at MEAL on DAY, today by default.
FOOD is the key of a food, UNIT is \"g\" or \"serving\", and DAY a time
on the day.  Called from a summary, the day is the one it shows.  A
food may be chosen by a barcode, which Open Food Facts is asked about
when no food has it."
  (interactive
   (progn
     (cibus--with-table 'intake (tabularium--ensure-writable "log food"))
     (let* ((day (cibus--summary-day))
            (food (cibus--read-food))
            (amount (cibus--read-amount food)))
       (list food (car amount) (cdr amount) (cibus--read-meal) day))))
  (when (and (equal unit "serving") (not (cibus--food-serving food)))
    (user-error "`%s' has no serving size; log it in grams" (cibus--food-text food)))
  (cibus--insert 'intake `((eaten_on . ,(cibus--date (or day (current-time))))
                           (meal . ,meal)
                           (food_id . ,food)
                           (amount . ,amount)
                           (unit . ,unit)))
  (cibus--refresh)
  (message "%s" (format-message "Logged %s of `%s'" (cibus--amount-text amount unit)
                                (cibus--food-text food))))

;;;###autoload
(defun cibus-scan (barcode)
  "Log the food with BARCODE, adding it from Open Food Facts when it is new.
The amount and the meal are asked for, as `cibus-log' asks for them."
  (interactive
   (progn
     (cibus--with-table 'intake (tabularium--ensure-writable "log food"))
     (list (read-string (tabularium--prompt "Barcode: ")))))
  (unless (cibus--barcode-p barcode)
    (user-error "`%s' is not a barcode, which is 8 to 14 digits" barcode))
  (let* ((day (cibus--summary-day))
         (food (or (cibus-food-for-barcode barcode) (user-error "No food logged")))
         (amount (cibus--read-amount food)))
    (cibus-log food (car amount) (cdr amount) (cibus--read-meal) day)))

;;; * 8 Batches

;;; ** 8.1 What a Batch Comes To

(defvar-local cibus-batch--id nil
  "The batch a batch report shows.")

(defun cibus--nutrient-values (row &optional nutrients)
  "Return the NUTRIENTS of ROW, an alist, as (COLUMN . AMOUNT) pairs.
NUTRIENTS are columns, every one tracked by default.  An empty
nutrient is left out."
  (delq nil (mapcar (lambda (n)
                      (when-let* ((v (cibus--number (alist-get n row))))
                        (cons n v)))
                    (or nutrients (cibus--nutrients)))))

(defun cibus--batch-name (batch)
  "Return the name the food recording BATCH, an alist, is given."
  (format "%s %s" (alist-get 'name batch) (alist-get 'made_on batch)))

(defun cibus--batch-food (batch-id)
  "Return the foods row that records batch BATCH-ID, as an alist, or nil."
  (car (cibus--rows 'foods "batch_id = ?" batch-id)))

(defun cibus--batch-serving (batch)
  "Return the grams of a serving of BATCH, an alist, or nil when it has none."
  (let ((grams (cibus--number (alist-get 'serving_g batch))))
    (and grams (> grams 0) grams)))

(defun cibus--batch-food-values (batch batch-id)
  "Return the foods row values that record BATCH, an alist, numbered BATCH-ID.
Per 100 g, with the batch's serving when it says how many it makes.  A
nutrient not shown day to day that the batch holds none of is left
empty: none of its items gave it, most likely, rather than each giving
zero."
  (let ((servings (cibus--number (alist-get 'servings batch)))
        (serving (cibus--batch-serving batch))
        (shown (cibus--shown)))
    (append `((name . ,(cibus--batch-name batch))
              (source . "batch")
              (per . "100 g")
              (serving . ,(if (and serving servings)
                              (format "1/%s of the batch" (cibus--weight servings))
                            ""))
              (serving_g . ,(if serving (cibus--round serving) ""))
              (batch_id . ,batch-id))
            (mapcar (lambda (n)
                      (let ((value (cibus--number (alist-get n batch))))
                        (cons n (if (or (null value)
                                        (and (zerop value) (not (memq n shown))))
                                    ""
                                  (cibus--round value)))))
                    (cibus--stored-nutrients)))))

(defun cibus--batch-current-p (food batch)
  "Return non-nil when FOOD records BATCH as it stands, both alists.
That is, when finalizing the batch again would change nothing."
  (and food
       (cl-every (lambda (cell)
                   (let* ((was (alist-get (car cell) food))
                          (a (cibus--number was))
                          (b (cibus--number (cdr cell))))
                     (cond ((and a b) (= a b))
                           ((or a b) nil)
                           ((tabularium--blank-p (cdr cell)) (tabularium--blank-p was))
                           (t (equal was (cdr cell))))))
                 (cibus--batch-food-values batch (alist-get 'batch_id batch)))))

(defun cibus--batch-gaps (batch-id)
  "Return the gaps in the items of batch BATCH-ID, as lines of text.
A gap is a nutrient shown day to day left empty in a food with energy,
which most likely means a value not copied from its label rather than
none.  An empty value counts as zero in what the batch comes to."
  (let ((gaps '()))
    (dolist (item (cibus--rows 'batch-items "batch_id = ?" batch-id))
      (let* ((food (cibus--row 'foods (alist-get 'food_id item)))
             (kcal (cibus--number (alist-get 'kcal food)))
             (missing (seq-filter (lambda (n) (tabularium--blank-p (alist-get n food)))
                                  (remq 'kcal (cibus--shown)))))
        (when (and kcal (> kcal 0) missing)
          (push (format "%s: %s" (alist-get 'food item)
                        (mapconcat (lambda (n) (downcase (cibus--label n)))
                                   missing ", "))
                gaps))))
    (nreverse gaps)))

(defun cibus--amount (value unit &optional fine)
  "Return VALUE in UNIT as text, its thousands set off by commas.
Kilocalories are whole.  Anything else is to two places under one,
without a last zero; to a tenth under ten, or with FINE under a
hundred; and whole above."
  (cibus--group-digits
   (cond ((equal unit "kcal") (format "%.0f" value))
         ((< (abs value) 1)
          (replace-regexp-in-string "\\(\\.[0-9]\\)0\\'" "\\1" (format "%.2f" value)))
         ((< (abs value) (if fine 100 10)) (format "%.1f" value))
         (t (format "%.0f" value)))))

(defun cibus--weight (grams)
  "Return GRAMS, a weight or count entered, as text: whole unless fractional."
  (let ((grams (float grams)))
    (cibus--group-digits
     (if (= grams (ftruncate grams))
         (format "%d" (truncate grams))
       (format "%.1f" grams)))))

(defun cibus--group-digits (text)
  "Return TEXT, a number written out, with its thousands set off by commas."
  (if (string-match "\\`\\(-?\\)\\([0-9]+\\)" text)
      (let ((sign (match-string 1 text))
            (int (match-string 2 text))
            (rest (substring text (match-end 0)))
            (groups '()))
        (while (> (length int) 3)
          (push (substring int -3) groups)
          (setq int (substring int 0 -3)))
        (concat sign (string-join (cons int groups) ",") rest))
    text))

(defun cibus--batch-line (batch)
  "Return BATCH, an alist, as one line of its values per 100 g.
The weight of a serving follows the name when the batch has servings.
Every nutrient the batch holds is given."
  (let ((serving (cibus--batch-serving batch)))
    (format "%s, per 100 g%s: %s" (cibus--batch-name batch)
            (if serving
                (format " (a serving is %s g)" (cibus--weight (cibus--round serving)))
              "")
            (mapconcat (lambda (cell)
                         (let ((unit (cibus--unit (car cell))))
                           (format "%s %s %s" (downcase (cibus--label (car cell)))
                                   (cibus--amount (cdr cell) unit t) unit)))
                       (seq-remove (lambda (cell) (zerop (cdr cell)))
                                   (cibus--nutrient-values batch))
                       ", "))))

(defun cibus--read-batch ()
  "Return the batch of the row at point, or one read by its name and day."
  (or (pcase (and (derived-mode-p 'tabularium-view-mode)
                  (cibus--role-of (tabularium--schema-name)))
        ('batches (tabularium--id-at-point))
        ('batch-items (when-let* ((id (tabularium--id-at-point)))
                        (alist-get 'batch_id (tabularium--get-row-by-id id))))
        ('foods (when-let* ((id (tabularium--id-at-point)))
                  (cibus--number (alist-get 'batch_id (tabularium--get-row-by-id id))))))
      (and (derived-mode-p 'cibus-batch-mode) cibus-batch--id)
      (let* ((rows (cibus--query 'batches
                                 (format "SELECT batch_id, name, made_on FROM %s \
ORDER BY made_on DESC, batch_id DESC" (cibus--table 'batches))))
             (candidates (mapcar (lambda (r)
                                   (propertize (format "%s %s" (nth 1 r) (nth 2 r))
                                               'tabularium-fk-key (format "%s" (car r))))
                                 rows)))
        (unless rows (user-error "No batches yet"))
        (string-to-number
         (tabularium--fk-candidate-value
          (completing-read (tabularium--prompt "Batch: ")
                           (lambda (string pred action)
                             (if (eq action 'metadata)
                                 '(metadata (display-sort-function . identity))
                               (complete-with-action action candidates string pred)))
                           nil t)
          candidates)))))

;;; ** 8.2 Finalizing

;;;###autoload
(defun cibus-batch-finalize (batch-id &optional show)
  "Record batch BATCH-ID as a food, and copy its values.
The food is named for the batch and the day it was made, given per
100 g, with a serving when the batch says how many it makes, so that it
can be logged by weight or by the serving as any food is.  A batch
recorded before has its food brought up to date instead, which is how
a batch corrected after the fact is finalized again.  The values are
also put on the kill ring as one line, for a tracker elsewhere.  With
SHOW, as when called interactively, the batch's report is shown."
  (interactive (list (cibus--read-batch) t))
  (let ((batch (or (cibus--row 'batches batch-id)
                   (user-error "No batch #%s" batch-id))))
    ;; Refused before anything is written.
    (unless (> (or (cibus--number (alist-get 'raw_g batch)) 0) 0)
      (user-error "`%s' has no items" (cibus--batch-name batch)))
    (unless (> (or (cibus--number (alist-get 'cooked_g batch)) 0) 0)
      (user-error "`%s' weighs %s g cooked; check its gross weight and vessel"
                  (cibus--batch-name batch)
                  (cibus--weight (or (cibus--number (alist-get 'cooked_g batch)) 0))))
    (let* ((food (cibus--batch-food batch-id))
           (values (cibus--batch-food-values batch batch-id))
           (id (if food
                   (progn (cibus--update 'foods (alist-get 'food_id food) values)
                          (alist-get 'food_id food))
                 (cibus--insert 'foods values))))
      (kill-new (cibus--batch-line batch))
      (cibus--refresh)
      (when (and show (not (derived-mode-p 'cibus-batch-mode)))
        (cibus-batch-report batch-id))
      (message "%s" (format-message "%s `%s' as food #%s, and copied its values%s"
                                    (if food "Updated" "Recorded")
                                    (cibus--batch-name batch) id
                                    (if (cibus--number (alist-get 'gross_g batch))
                                        ""
                                      "; with no cooked weight, they assume none was lost"))))))

;;; ** 8.3 The Report

(defvar cibus-batch-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabularium-details-mode-map)
    (define-key map (kbd "F") #'cibus-batch-finalize)
    (define-key map (kbd "w") #'cibus-batch-copy)
    map)
  "Keymap for `cibus-batch-mode'.")

(define-derived-mode cibus-batch-mode tabularium-details-mode "Cibus-Batch"
  "Mode for the report of a batch: its weights, its values, and its items.
\\{cibus-batch-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-details-refresh))))

;;;###autoload
(defun cibus-batch-report (batch-id)
  "Show what batch BATCH-ID comes to, and what it was made of."
  (interactive (list (cibus--read-batch)))
  (let ((buffer (get-buffer-create "*Cibus Batch*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'cibus-batch-mode)
        (cibus-batch-mode))
      (setq cibus-batch--id batch-id)
      (setq tabularium-details--render #'cibus-batch--render)
      (let ((inhibit-read-only t))
        (cibus-batch--render))
      (goto-char (point-min)))
    (select-window (tabularium--fit-popup-width (display-buffer buffer)))
    buffer))

(defun cibus-batch-copy ()
  "Put the values of this report's batch on the kill ring, as one line."
  (interactive)
  (let ((batch (or (and cibus-batch--id (cibus--row 'batches cibus-batch--id))
                   (user-error "This buffer shows no batch"))))
    (kill-new (cibus--batch-line batch))
    (message "Copied the values of %s" (cibus--batch-name batch))))

(defun cibus-batch--render ()
  "Draw the batch report of `cibus-batch--id' here."
  (let* ((id cibus-batch--id)
         (batch (or (cibus--row 'batches id) (user-error "No batch #%s" id)))
         (items (cibus--rows 'batch-items "batch_id = ?" id))
         (food (cibus--batch-food id))
         (raw (cibus--number (alist-get 'raw_g batch)))
         (gross (cibus--number (alist-get 'gross_g batch)))
         (cooked (cibus--number (alist-get 'cooked_g batch)))
         (servings (cibus--number (alist-get 'servings batch)))
         (serving (cibus--batch-serving batch))
         (shown (cibus--shown))
         (values (seq-filter (lambda (cell)
                               (or (memq (car cell) shown) (not (zerop (cdr cell)))))
                             (cibus--nutrient-values batch)))
         (gaps (cibus--batch-gaps id)))
    (tabularium--details-begin (format "Batch: %s" (cibus--batch-name batch)))
    (tabularium--details-section "General")
    (unless (tabularium--blank-p (alist-get 'vessel batch))
      (tabularium--details-field "Vessel" (alist-get 'vessel batch)))
    (tabularium--details-field
     "Weight"
     (cond ((not (and raw (> raw 0))) "no items")
           ((null gross) (format "%s g raw, not weighed cooked" (cibus--weight raw)))
           (t (let ((ratio (/ (or cooked 0) (float raw))))
                (format "%s g raw, %s g cooked (%d%%)%s" (cibus--weight raw)
                        (cibus--weight (or cooked 0)) (round (* 100 ratio))
                        ;; Cooking adds no weight: more out than in is a
                        ;; tare or an item missing.
                        (if (> ratio 1.02) ", more than went in" ""))))))
    (when serving
      (tabularium--details-field
       "Servings" (format "%s, of %s g each" (cibus--weight servings)
                          (cibus--weight (cibus--round serving)))))
    (tabularium--details-field
     "Food"
     (cond ((null food) "not finalized")
           ((cibus--batch-current-p food batch)
            (format "#%s, up to date" (alist-get 'food_id food)))
           (t (format "#%s, out of date; finalize again" (alist-get 'food_id food)))))
    (tabularium--details-section "Values")
    (insert (propertize (format "  %-24s %12s%s\n" "" "per 100 g"
                                (if serving
                                    (format " %12s" (format "per %s g"
                                                            (cibus--weight (cibus--round serving))))
                                  ""))
                        'face 'shadow))
    (dolist (cell values)
      (let ((unit (cibus--unit (car cell))))
        (insert (tabularium--details-fit
                 (format "  %-24s %12s%s"
                         (truncate-string-to-width
                          (format "%s (%s)" (cibus--label (car cell)) unit) 24 nil nil "…")
                         (cibus--amount (cdr cell) unit t)
                         (if serving
                             (format " %12s" (cibus--amount (* (cdr cell) (/ serving 100.0))
                                                            unit t))
                           "")))
                "\n")))
    (tabularium--details-section (format "Items (%d)" (length items)))
    (dolist (item items)
      (insert (tabularium--details-fit
               (format "  %-40s %14s %9s kcal"
                       (truncate-string-to-width (or (alist-get 'food item) "") 40 nil nil "…")
                       (cibus--amount-text (alist-get 'amount item) (alist-get 'unit item))
                       (cibus--amount (or (cibus--number (alist-get 'kcal item)) 0) "kcal")))
              "\n"))
    (when gaps
      (tabularium--details-section "Empty values")
      (dolist (gap gaps)
        (dolist (line (tabularium--details-wrap gap 2))
          (insert line "\n"))))
    (tabularium--details-end (current-local-map)
                             '("Finalize" (cibus-batch-finalize "F"))
                             '("Copy" (cibus-batch-copy "w")))))

;;; * 9 The Day's Summary

(defvar-local cibus-summary--all nil
  "Non-nil when the summary shows every nutrient, not only those shown day to day.")

(defvar cibus-summary-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabularium-details-mode-map)
    (define-key map (kbd "n") #'cibus-summary-next-day)
    (define-key map (kbd "p") #'cibus-summary-previous-day)
    (define-key map (kbd "t") #'cibus-summary-today)
    (define-key map (kbd "j") #'cibus-summary-goto-day)
    (define-key map (kbd "a") #'cibus-summary-toggle-all)
    (define-key map (kbd "N") #'cibus-log)
    (define-key map (kbd "S") #'cibus-scan)
    (define-key map (kbd "RET") #'cibus-summary-edit-entry)
    (define-key map (kbd "v") #'cibus-summary-view-intake)
    map)
  "Keymap for `cibus-summary-mode'.")

(define-derived-mode cibus-summary-mode tabularium-details-mode "Cibus"
  "Mode for the summary of a day's intake against its goals.
\\{cibus-summary-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-details-refresh))))

;;;###autoload
(defun cibus-summary (&optional day)
  "Show the intake of DAY against its goals, today by default.
DAY is a time on the day.  Interactively, with a prefix argument, the
day is read."
  (interactive
   (list (when current-prefix-arg
           (cibus--noon (org-read-date nil t nil "Day: ")))))
  (cibus--ensure-loaded)
  (let ((buffer (get-buffer-create "*Cibus Summary*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'cibus-summary-mode)
        (cibus-summary-mode))
      (setq cibus-summary--day (cibus--noon day))
      (setq tabularium-details--render #'cibus-summary--render)
      (let ((inhibit-read-only t))
        (cibus-summary--render))
      (goto-char (point-min)))
    (select-window (tabularium--fit-popup-width (display-buffer buffer)))
    buffer))

(defun cibus-summary--move (days)
  "Show the day DAYS after the one shown."
  (unless cibus-summary--day
    (user-error "This buffer shows no day"))
  (setq cibus-summary--day (cibus--noon (time-add cibus-summary--day (* days 86400))))
  (tabularium-details-refresh))

(defun cibus-summary-next-day (n)
  "Show the day N days after the one shown."
  (interactive "p")
  (cibus-summary--move n))

(defun cibus-summary-previous-day (n)
  "Show the day N days before the one shown."
  (interactive "p")
  (cibus-summary--move (- n)))

(defun cibus-summary-today ()
  "Show today."
  (interactive)
  (setq cibus-summary--day (cibus--noon))
  (tabularium-details-refresh))

(defun cibus-summary-goto-day ()
  "Show a day read from the calendar."
  (interactive)
  (setq cibus-summary--day
        (cibus--noon (org-read-date nil t nil "Day: " cibus-summary--day)))
  (tabularium-details-refresh))

(defun cibus-summary-toggle-all ()
  "Show every nutrient eaten or with a goal, or again those shown day to day."
  (interactive)
  (setq cibus-summary--all (not cibus-summary--all))
  (tabularium-details-refresh))

(defun cibus-summary-edit-entry ()
  "Open the intake entry at point in a form."
  (interactive)
  (let ((id (get-text-property (point) 'cibus-intake))
        (summary (current-buffer)))
    (unless id
      (user-error "No entry at point"))
    (cibus--open 'intake)
    (tabularium-new-row id)
    ;; Submitting returns to the summary, which a form returns to as to
    ;; the view it was opened from.
    (with-current-buffer tabularium--form-buffer-name
      (setq tabularium-entry--source-buffer summary))))

(defun cibus-summary-view-intake ()
  "Open the view of the intake table."
  (interactive)
  (cibus--open 'intake)
  (tabularium-view))

;;; ** 9.1 Goals

(defun cibus--goals (date)
  "Return the goals in force on DATE, as (NUTRIENT KIND AMOUNT) lists.
A nutrient's goal is the one set most recently on or before DATE."
  (let ((seen '())
        (out '()))
    (dolist (row (cibus--query
                  'goals
                  (format "SELECT nutrient, kind, amount FROM %s WHERE since <= ? \
ORDER BY since DESC, goal_id DESC" (cibus--table 'goals))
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

(defun cibus--bar (ratio face)
  "Return a bar RATIO of `cibus-bar-width' long, in FACE, over its track.
Drawn in eighths of a column where the frame can show block elements,
and in ASCII where it cannot.  A bar past its goal is drawn full."
  (let* ((width cibus-bar-width)
         (blocks (cl-every #'char-displayable-p '(?█ ?▏ ?░)))
         (eighths (round (* (min (max ratio 0) 1) width 8)))
         (full (/ eighths 8))
         (part (if blocks (% eighths 8) 0))
         (used (+ full (if (> part 0) 1 0))))
    (concat (propertize (concat (make-string full (if blocks ?█ ?#))
                                (if (> part 0) (string (aref "▏▎▍▌▋▊▉" (1- part))) ""))
                        'face face)
            (propertize (make-string (- width used) (if blocks ?░ ?.))
                        'face 'shadow))))

;;; ** 9.2 Drawing

(defun cibus--totals (entries nutrients)
  "Return the NUTRIENTS of ENTRIES summed, as (COLUMN . AMOUNT) pairs."
  (mapcar (lambda (n)
            (cons n (apply #'+ (delq nil (mapcar (lambda (e) (cibus--number (alist-get n e)))
                                                 entries)))))
          nutrients))

(defun cibus--nutrient-line (nutrient total goal width)
  "Return the summary line of NUTRIENT, TOTAL eaten, against GOAL.
GOAL is (NUTRIENT KIND AMOUNT), or nil for a nutrient without one.
WIDTH is the width of the labels."
  (let* ((unit (cibus--unit nutrient))
         (label (format (format "%%-%ds" width) (cibus--label nutrient)))
         (eaten (cibus--amount total unit)))
    (if (null goal)
        (format "  %s %20s" label (concat eaten " " unit))
      (pcase-let* ((`(,_ ,kind ,amount) goal)
                   (ratio (if (> amount 0) (/ total (float amount)) 0.0))
                   (mark (pcase kind
                           ("minimum" (if (char-displayable-p ?≥) "≥" ">="))
                           ("maximum" (if (char-displayable-p ?≤) "≤" "<="))
                           (_ ""))))
        (format "  %s %20s  %s %4d%%" label
                (format "%s / %s%s %s" eaten mark (cibus--amount amount unit) unit)
                (cibus--bar ratio (cibus--bar-face kind ratio))
                (round (* 100 ratio)))))))

(defun cibus--entry-lines (entries)
  "Insert ENTRIES grouped by meal, each a line that names its row."
  (let ((choices (cibus--meal-choices)))
    (dolist (meal (append choices '(nil)))
      (let ((group (seq-filter (lambda (e)
                                 (let ((m (alist-get 'meal e)))
                                   (if meal (equal m meal) (not (member m choices)))))
                               entries))
            (first t))
        (dolist (e group)
          (insert
           (propertize
            (format "  %-10s %-36s %13s %7s kcal"
                    (if first (capitalize (or meal "other")) "")
                    (truncate-string-to-width (or (alist-get 'food e) "") 36 nil nil "…")
                    (cibus--amount-text (alist-get 'amount e) (alist-get 'unit e))
                    (cibus--amount (or (cibus--number (alist-get 'kcal e)) 0) "kcal"))
            'cibus-intake (alist-get 'intake_id e))
           "\n")
          (setq first nil))))))

(defun cibus-summary--render ()
  "Draw the summary of `cibus-summary--day' here."
  (let* ((date (cibus--date cibus-summary--day))
         (entries (cibus--rows 'intake "date(eaten_on) = date(?)" date))
         (goals (cibus--goals date))
         (tracked (cibus--nutrients))
         (totals (cibus--totals entries tracked))
         (nutrients (if cibus-summary--all
                        ;; Every nutrient the day holds, and every one with a goal.
                        (seq-filter (lambda (n)
                                      (or (assoc (symbol-name n) goals)
                                          (not (zerop (alist-get n totals)))))
                                    tracked)
                      (cibus--shown)))
         (width (min 20 (apply #'max 6 (mapcar (lambda (n) (string-width (cibus--label n)))
                                               nutrients))))
         ;; Shortened, if need be, to keep a line with long labels in the box.
         (cibus-bar-width (max 10 (min cibus-bar-width
                                       (- tabularium-details-width 33 width))))
         (map (current-local-map)))
    (tabularium--details-begin
     (concat (format-time-string "%A, %B %-d, %Y" cibus-summary--day)
             (if (equal date (cibus--date (current-time))) ", today" "")))
    (tabularium--details-section (if cibus-summary--all "All nutrients" "Nutrients"))
    (dolist (n nutrients)
      (insert (cibus--nutrient-line n (alist-get n totals)
                                    (assoc (symbol-name n) goals) width)
              "\n"))
    (tabularium--details-section (format "Entries (%d)" (length entries)))
    (if entries
        (cibus--entry-lines entries)
      (insert (propertize "  Nothing logged\n" 'face 'shadow)))
    (insert "\n" (tabularium--make-box-footer tabularium-details-width 'double) "\n"
            (tabularium--hint-line map
                                   '("Day ←/→" (cibus-summary-previous-day "p")
                                     (cibus-summary-next-day "n"))
                                   '("Today" (cibus-summary-today "t"))
                                   '("Date" (cibus-summary-goto-day "j"))
                                   '("All" (cibus-summary-toggle-all "a"))
                                   '("View" (cibus-summary-view-intake "v")))
            (tabularium--hint-line map
                                   '("Log" (cibus-log "N"))
                                   '("Scan" (cibus-scan "S"))
                                   '("Edit" (cibus-summary-edit-entry "RET"))
                                   '("Refresh" (tabularium-details-refresh "g")
                                     (tabularium-details-refresh "="))
                                   '("Quit" (quit-window "q"))))))

;;; * 10 Forms

(defvar cibus--filling nil
  "Non-nil while Cibus fills a form, so that it does not act on its own changes.")

(defun cibus--form-role ()
  "Return the role of the table the current form enters rows of, or nil."
  (and (derived-mode-p 'tabularium-entry-mode)
       (cibus--role-of tabularium-entry-schema-name)))

(defun cibus--field-changed (column old new)
  "Act on COLUMN of a nutrition form having changed from OLD to NEW.
A barcode in a food's form fills the form from Open Food Facts, and a
barcode where a food is linked names the food.  A new entry of intake
takes the unit its food is read in."
  (unless cibus--filling
    (let ((cibus--filling t))
      (condition-case err
          (pcase (cibus--form-role)
            ('foods
             (when (and (eq column 'barcode) (cibus--barcode-p new))
               (cibus--fill-food-form (string-trim new))))
            ((and role (or 'intake 'batch-items))
             (when (eq column 'food_id)
               (when (cibus--barcode-p (format "%s" new))
                 (let ((id (cibus-food-for-barcode (format "%s" new))))
                   (setf (alist-get column tabularium-entry--values)
                         (if id (format "%s" id) old))))
               (when (eq role 'intake)
                 (cibus--default-form-unit)))))
        (error (message "%s" (error-message-string err)))))))

(defun cibus--default-form-unit ()
  "Set the unit of this intake form to its food's, while no amount is given."
  (let ((food (cibus--number (alist-get 'food_id tabularium-entry--values))))
    (when (and food (tabularium--blank-p (alist-get 'amount tabularium-entry--values)))
      (setf (alist-get 'unit tabularium-entry--values) (cibus--default-unit food)))))

(defun cibus--fill-food-form (barcode)
  "Fill the empty columns of this food's form from Open Food Facts BARCODE.
A barcode another food has is reported instead, and a form whose food
has a name already is left as it is."
  (let ((known (cibus--food-with-barcode barcode)))
    (cond
     ((and known (not (equal (car known) tabularium-entry-editing-id)))
      (message "%s" (format-message "Barcode %s is food #%s already, `%s'" barcode (car known)
                                    (cibus--describe-food (nth 1 known) (nth 2 known)))))
     ((not (tabularium--blank-p (alist-get 'name tabularium-entry--values))))
     (t
      (message "Asking Open Food Facts about %s..." barcode)
      (let ((product (cibus-off-product barcode)))
        (if (null product)
            (message "Open Food Facts has no product %s; enter it from its label" barcode)
          (dolist (cell (cibus-off-food product barcode))
            (unless (eq (car cell) 'barcode)
              (tabularium-entry--set-field-value (car cell) (cdr cell))))
          (message "%s" (format-message "Filled from Open Food Facts: `%s'"
                                        (alist-get 'name tabularium-entry--values)))))))))

(defun cibus--new-form ()
  "Start a new intake form on the meal the hour suggests."
  (when (and (eq (cibus--form-role) 'intake)
             (tabularium--blank-p (alist-get 'meal tabularium-entry--values)))
    (let ((meal (cibus--meal-at (decoded-time-hour (decode-time)))))
      (setf (alist-get 'meal tabularium-entry--values) meal)
      ;; A default, not an edit: canceling the form asks nothing of it.
      (setf (alist-get 'meal tabularium-entry--original-values) meal))))

(defun cibus--required (column values)
  "Return non-nil when COLUMN of a food's form with VALUES is required.
A food given per serving needs the grams a serving weighs."
  (and (eq column 'serving_g)
       (eq (cibus--form-role) 'foods)
       (equal (alist-get 'per values) "serving")))

(defun cibus--check-serving ()
  "Refuse to save an amount in servings of a food that gives no serving."
  (when (and (memq (cibus--form-role) '(intake batch-items))
             (equal (alist-get 'unit tabularium-entry--values) "serving"))
    (let ((food (cibus--number (alist-get 'food_id tabularium-entry--values))))
      (when (and food (not (cibus--food-serving food)))
        (user-error "`%s' has no serving size; give its amount in grams"
                    (cibus--food-text food))))))

(defun cibus--link-text (fk value)
  "Return what the row a link FK holding VALUE names is shown by, or nil."
  (let* ((parent (tabularium--fk-parent fk))
         (target (and parent (tabularium--fk-target fk)))
         (display (plist-get fk :display))
         (shown (if (listp display) display (list display))))
    (when (and parent target shown)
      (let ((row (car (ignore-errors
                        (tabularium-db-query
                         tabularium--db
                         (format "SELECT %s FROM %s WHERE %s = ?"
                                 (mapconcat #'symbol-name shown ", ")
                                 (tabularium-schema-table parent) target)
                         (list value))))))
        (when row
          (string-join (seq-remove #'tabularium--blank-p
                                   (mapcar (lambda (v) (format "%s" (or v ""))) row))
                       tabularium-fk-display-separator))))))

(defun cibus--annotate-links ()
  "Write beside each link of a nutrition form what the row it names is."
  (when-let* ((role (cibus--form-role)))
    (cibus--with-table role
      (save-excursion
        (dolist (column tabularium-entry--fields)
          (let* ((name (plist-get column :name))
                 (fk (tabularium-column-fk column))
                 (value (alist-get name tabularium-entry--values))
                 (overlay (alist-get name tabularium-entry--field-overlays)))
            (when (and fk overlay (not (tabularium--blank-p value)))
              (when-let* ((text (cibus--link-text fk value)))
                (goto-char (overlay-end overlay))
                (let* ((start (point))
                       (room (- 78 (current-column) 2))
                       (note (and (> room 4)
                                  (concat "  " (truncate-string-to-width
                                                text room nil nil "…")))))
                  (when note
                    (insert (propertize note 'face 'shadow))
                    ;; The footer has moved down by what was written above it.
                    (when (and tabularium-entry-footer-start
                               (> tabularium-entry-footer-start start))
                      (setq tabularium-entry-footer-start
                            (+ tabularium-entry-footer-start (length note))))))))))))))

;;; * 11 Mode

;;;###autoload
(define-minor-mode cibus-mode
  "Toggle Cibus in the forms of the nutrition tables.
When on, a barcode entered in a food's form fills it from Open Food
Facts; a barcode entered where a food is linked names that food,
adding it first when it is new; a food given per serving needs the
grams of its serving, and an amount in servings of a food without one
is refused; a new intake form starts on the meal the hour suggests, in
the unit its food is read in; and each link of a form shows the row it
names."
  :global t
  :group 'cibus
  (let ((hook (if cibus-mode #'add-hook #'remove-hook)))
    (funcall hook 'tabularium-entry-field-changed-functions #'cibus--field-changed)
    (funcall hook 'tabularium-entry-new-hook #'cibus--new-form)
    (funcall hook 'tabularium-entry-render-hook #'cibus--annotate-links)
    (funcall hook 'tabularium-entry-required-field-functions #'cibus--required)
    (funcall hook 'tabularium-entry-pre-submit-hook #'cibus--check-serving)))

(provide 'cibus)

;;; cibus.el ends here
