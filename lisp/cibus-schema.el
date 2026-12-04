;;; cibus-schema.el --- The tables of Cibus  -*- lexical-binding: t; -*-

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

;; The schema of the database of Cibus: its tables, the columns of
;; their nutrients and the formulas that compute them, and the units of
;; a serving; the creation of the database, and the display of its
;; tables.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites

(require 'seq)
(require 'cibus-core)

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-schemata)

;; Defined in modules that load after this one.
(declare-function cibus--buffer-p "cibus-intake")
(declare-function cibus--main-window "cibus-intake")

;;; * 1 The Schema

(defun cibus--food-value (column)
  "Return the formula of nutrient COLUMN in an item's food.
Per the food's basis, a serving or 100 g.  A label gives sodium or salt,
and each stands in for the other.  Carbohydrate is counted as
`cibus-label-standard' counts it: a label of the United States counts
fiber in it and one of the European Union does not, and each food says
which label it was entered from."
  (let ((tracked (mapcar #'car cibus-nutrients))
        (of (lambda (c) (list 'parent 'food_id c))))
    (cond
     ((and (memq column '(sodium salt)) (memq 'sodium tracked) (memq 'salt tracked))
      (if (eq column 'sodium)
          `(if (empty-p ,(funcall of 'sodium))
               (* ,(funcall of 'salt) 400)
             ,(funcall of 'sodium))
        `(if (empty-p ,(funcall of 'salt))
             (/ ,(funcall of 'sodium) 400)
           ,(funcall of 'salt))))
     ((and (eq column 'carbs) (memq 'fiber tracked))
      (if (eq cibus-label-standard 'eu)
          `(if (= ,(funcall of 'label) "us")
               (max (- ,(funcall of 'carbs) (coalesce ,(funcall of 'fiber) 0)) 0)
             ,(funcall of 'carbs))
        `(if (= ,(funcall of 'label) "eu")
             (+ ,(funcall of 'carbs) (coalesce ,(funcall of 'fiber) 0))
           ,(funcall of 'carbs))))
     (t (funcall of column)))))

(defun cibus--nutrient-formula (role column)
  "Return the formula column COLUMN of the table playing ROLE computes, or nil.
Nil for foods, which keep what their labels give.  An entry and a recipe
item compute what their grams of their food hold, and a recipe what its
items hold, per 100 g of what it weighs whole.  Servings of a food
given per serving hold so many times what its label gives, which needs
no weight, so that a serving counted, as a slice, may have none."
  (pcase role
    ((or 'recipe-items 'intake)
     ;; The value written once: it may read several of the food's
     ;; columns, and each reading is a lookup in the foods table.
     `(tabularium-compute (* ,(cibus--food-value column)
                             (if (and (= unit "serving") (= (parent food_id per) "serving"))
                                 amount
                               (/ grams (parent food_id basis_g))))))
    ('recipes
     `(tabularium-compute (/ (* 100 (children ,(cibus--table 'recipe-items) :sum ,column))
                             total_g)))))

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

(defun cibus--food-fk (&optional required)
  "Return the columns referring a row to its food, REQUIRED or not.
The foreign key itself, and the food's name and brand as a view shows them."
  (list (append (list :name 'food_id :label "Food" :type 'integer)
                (and required (list :required t))
                (list :hidden t :fk (list :schema (cibus--table 'foods)
                                          :display '(name brand))))
        (list :name 'food :label "Food" :type 'text :width 30
              :computed '(tabularium-compute
                           (if (empty-p (parent food_id brand))
                               (parent food_id name)
                             (concat (parent food_id name) " ("
                                     (parent food_id brand) ")"))))))

(defun cibus--amount-columns (unit)
  "Return the columns of an amount of food, in UNIT by default, and its grams."
  (list (list :name 'amount :label "Quantity" :type 'number :required t :width 8)
        (list :name 'unit :label "Unit" :type 'choice :choice '("g" "serving")
              :default unit :width 7)
        (list :name 'grams :label "Grams" :type 'number :decimals 0 :width 7
              :computed '(tabularium-compute
                           (if (= unit "serving")
                               (* amount (parent food_id serving_g))
                             amount)))))

(defconst cibus--per-choices '("serving" "100 g" "100 mL")
  "What a food's values may be given for: its serving, 100 g, or 100 mL.")

(defconst cibus--serving-units
  '(("g" 1 mass) ("kg" 1000 mass) ("oz" 28.349523125 mass) ("lb" 453.59237 mass)
    ("mL" 1 volume) ("L" 1000 volume) ("tsp" 5 volume) ("tbsp" 15 volume)
    ("fl oz" 30 volume) ("cup" 240 volume)
    ("each" nil count "each") ("piece" nil count "pieces") ("slice" nil count "slices"))
  "Units a serving is measured in, as (NAME FACTOR KIND PLURAL) lists.
KIND is `mass', `volume', or `count'.  FACTOR is the grams a unit of
mass stands for, or the milliliters a unit of volume stands for,
weighed at the food's density.  The household measures are those of a
label of the United States: a teaspoon is 5 mL, a tablespoon 15 mL, a
fluid ounce 30 mL, and a cup 240 mL.

A unit of count, as a slice of pizza, has no factor: the weight of a
serving so measured is the one its label gives beside the count, as
\"1 slice (107 g)\", entered by hand, or unknown.  PLURAL is its name
for more than one.")

(defun cibus--unit-kind (unit)
  "Return the kind of UNIT: `mass', `volume', or `count'.
UNIT is one of `cibus--serving-units'; `mass', as grams, when it is
none of them."
  (or (nth 2 (assoc unit cibus--serving-units)) 'mass))

(defun cibus--volume-unit-p (unit)
  "Return non-nil when UNIT, one of `cibus--serving-units', measures volume."
  (eq (cibus--unit-kind unit) 'volume))

(defun cibus--count-unit-p (unit)
  "Return non-nil when UNIT, one of `cibus--serving-units', counts pieces."
  (eq (cibus--unit-kind unit) 'count))

(defun cibus--count-units ()
  "Return the names of the units of count of `cibus--serving-units'."
  (mapcar #'car (seq-filter (lambda (u) (eq (nth 2 u) 'count)) cibus--serving-units)))

(defun cibus--count-text (number unit)
  "Return NUMBER of UNIT, a unit of count, as text: \"1 slice\", \"2 slices\"."
  (let ((text (cibus--weight number)))
    (format "%s %s" text (if (equal text "1") unit
                           (or (nth 3 (assoc unit cibus--serving-units)) unit)))))

(defun cibus--serving-grams (quantity unit density &optional weight)
  "Return the grams QUANTITY of UNIT weighs at DENSITY, or nil.
UNIT is one of `cibus--serving-units', grams when empty; DENSITY, in
grams a milliliter, is taken as 1, as water's, when it is none.  For a
unit of count, the grams are WEIGHT, the weight of the serving as
entered, or nil when it is none.  Nil, too, when QUANTITY is none, or
not more than zero."
  (let ((quantity (cibus--number quantity))
        (density (cibus--number density))
        (weight (cibus--number weight))
        (entry (or (assoc unit cibus--serving-units) (assoc "g" cibus--serving-units))))
    (and quantity (> quantity 0)
         (pcase (nth 2 entry)
           ('count (and weight (> weight 0) weight))
           ('volume (* quantity (nth 1 entry) (if (and density (> density 0)) density 1)))
           (_ (* quantity (nth 1 entry)))))))

(defun cibus--serving-grams-sql ()
  "Return SQL for a food's serving in grams, from its quantity, unit, and density.
As `cibus--serving-grams' works it out, to two places: NULL without a
quantity.  Not for a serving in a unit of count, whose grams are
entered rather than worked out."
  (let ((density "(CASE WHEN typeof(density) IN ('integer', 'real') AND density > 0 \
THEN density ELSE 1 END)"))
    (format "(CASE WHEN typeof(serving_quantity) IN ('integer', 'real') \
AND serving_quantity > 0 THEN round(serving_quantity * (CASE serving_unit %s ELSE 1 END), 2) END)"
            (mapconcat (lambda (unit)
                         (format "WHEN '%s' THEN %s" (car unit)
                                 (if (nth 2 unit)
                                     (format "%s * %s" (nth 1 unit) density)
                                   (nth 1 unit))))
                       (seq-remove (lambda (unit) (eq (nth 2 unit) 'count))
                                   cibus--serving-units)
                       " "))))

(defun cibus--sync-servings ()
  "Work out each food's serving in grams, from its quantity, unit, and density.
The grams are kept in the food's row, where the formulas of the intake
and of recipes read them cheaply, and written here, as a food is
saved by Cibus or in its form, and before a Cibus buffer is drawn, so
that a change made in a view is caught up with too.  A serving in a
unit of count keeps the grams entered for it, or none."
  (let* ((expr (cibus--serving-grams-sql))
         (table (cibus--sql-table 'foods))
         ;; The grams compared first: the few rows out of step are the
         ;; only ones whose unit is then looked at.
         (where (format "serving_g IS NOT %s \
AND (serving_unit IS NULL OR serving_unit NOT IN (%s))"
                        expr
                        (mapconcat (lambda (u) (format "'%s'" u)) (cibus--count-units) ", "))))
    ;; Written only when one is out of step, so that a database open
    ;; read-only is still drawn.
    (when (cibus--query 'foods (format "SELECT 1 FROM %s WHERE %s LIMIT 1" table where))
      (cibus--with-table 'foods
        (tabularium-db-execute (tabularium-connection)
                               (format "UPDATE %s SET serving_g = %s WHERE %s"
                                       table expr where)))
      (tabularium-invalidate-caches))))

(defconst cibus--density-column
  '(:name density :label "Density (g/mL)" :type number :decimals 2 :width 14
          :default 1 :hidden t)
  "The column of a food's density, in grams a milliliter.
By it, a food whose label gives its values by volume, or whose serving
is a volume, is weighed, and an amount in milliliters is had in grams.
Empty, it is taken as 1, the density of water.")

(defconst cibus--basis-column
  '(:name basis_g :label "Per (g)" :type number :decimals 0 :width 7 :hidden t
          :computed (tabularium-compute
                      (if (= per "serving")
                          serving_g
                        (if (and (= per "100 mL") (not (empty-p density)) (> density 0))
                            (* 100 density)
                          100))))
  "The column of the grams a food's values are given for.
Its serving's, or 100 g, or 100 mL at its density, or as water
without one.  A form saves an empty number as empty text, not as
nothing, so that `coalesce' would not see it as empty.")

(defun cibus--schemata (file)
  "Return the schemata of a nutrition database at FILE, as (NAME . PLIST) pairs."
  (let* ((us (not (eq cibus-label-standard 'eu)))
         (foods (cibus--table 'foods))
         (recipes (cibus--table 'recipes))
         (recipe-items (cibus--table 'recipe-items))
         (intake (cibus--table 'intake))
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
                                :choice ("label" "off" "usda" "recipe" "other")
                                :default "label" :width 6)
                        (list :name 'label :label "Label" :type 'choice
                              :choice '("us" "eu")
                              :default (symbol-name cibus-label-standard) :width 5)
                        (list :name 'per :label "Per" :type 'choice
                              :choice cibus--per-choices
                              :default (if us "serving" "100 g") :width 7)
                        (list :name 'serving_unit :label "Serving unit" :type 'choice
                              :choice (mapcar #'car cibus--serving-units)
                              :default "g" :width 7)
                        '(:name serving_quantity :label "Serving quantity" :type number
                                :width 8)
                        cibus--density-column
                        '(:name serving_g :label "Serving (g)" :type number
                                :decimals 0 :width 11)
                        cibus--basis-column)
                  (cibus--nutrient-columns 'foods)
                  (list (list :name 'recipe_id :label "Recipe" :type 'integer :hidden t
                              :fk (list :schema recipes :on-delete 'set-null
                                        :display 'name))
                        '(:name notes :label "Notes" :type text :long t :hidden t)))
                 :default-sort '((name . asc))))
     (cons (cibus--table 'vessels)
           (list :file file :table "vessels" :label "Vessels"
                 :columns '((:name vessel_id :label "ID" :type integer :pk t :width 5)
                            (:name name :label "Name" :type text :required t :width 28)
                            (:name tare_g :label "Tare (g)" :type number :required t
                                   :decimals 0 :width 8))))
     (cons recipes
           (list :file file :table "recipes" :label "Recipes"
                 :columns
                 (append
                  (list '(:name recipe_id :label "ID" :type integer :pk t :width 5)
                        '(:name name :label "Name" :type text :required t :width 24
                                :complete historical)
                        '(:name created_on :label "Created" :type date :default today)
                        (list :name 'vessel_id :label "Vessel" :type 'integer :hidden t
                              :fk (list :schema (cibus--table 'vessels)
                                        :on-delete 'set-null :display 'name))
                        '(:name vessel :label "Vessel" :type text :width 18
                                :computed (tabularium-compute (parent vessel_id name)))
                        '(:name gross_g :label "Gross (g)" :type number :decimals 0
                                :width 9)
                        '(:name servings :label "Servings" :type number :width 8)
                        (list :name 'raw_g :label "Ingredients (g)" :type 'number :decimals 0
                              :width 15
                              :computed `(tabularium-compute
                                           (children ,recipe-items :sum grams)))
                        '(:name total_g :label "Total (g)" :type number :decimals 0
                                :width 9
                                :computed (tabularium-compute
                                            (if (empty-p gross_g)
                                                raw_g
                                              (- gross_g
                                                 (coalesce (parent vessel_id tare_g) 0)))))
                        '(:name serving_g :label "Serving (g)" :type number :decimals 0
                                :width 11
                                :computed (tabularium-compute (/ total_g servings)))
                        '(:name basis_g :label "Per (g)" :type number :decimals 0
                                :width 7 :computed (tabularium-compute 100)))
                  (cibus--nutrient-columns 'recipes)
                  (list '(:name notes :label "Notes" :type text :long t :hidden t)))
                 :default-sort '((recipe_id . desc))))
     (cons recipe-items
           (list :file file :table "recipe_items" :label "Recipe items"
                 :columns
                 (append
                  (list '(:name item_id :label "ID" :type integer :pk t :width 5)
                        (list :name 'recipe_id :label "Recipe" :type 'integer :required t
                              :hidden t
                              :fk (list :schema recipes :on-delete 'cascade
                                        :display 'name))
                        '(:name recipe :label "Recipe" :type text :width 24
                                :computed (tabularium-compute (parent recipe_id name))))
                  (cibus--food-fk t)
                  (cibus--amount-columns "g")
                  (cibus--nutrient-columns 'recipe-items))
                 :default-sort '((recipe_id . desc) (item_id . asc))))
     (cons intake
           (list :file file :table "intake" :label "Intake"
                 :columns
                 (append
                  (list '(:name intake_id :label "ID" :type integer :pk t :width 5)
                        '(:name logged :label "Date" :type date :required t
                                :default today :index t)
                        '(:name meal :label "Meal" :type choice
                                :choice ("breakfast" "lunch" "dinner" "snack(s)")
                                :width 9))
                  (cibus--food-fk t)
                  (cibus--amount-columns (if us "serving" "g"))
                  (cibus--nutrient-columns 'intake))
                 :default-sort '((logged . desc) (intake_id . desc))
                 :quick-entry-columns '(meal food_id amount unit)
                 :views '((:label "Today" :filter "logged = date('now', 'localtime')")
                          (:label "Last 7 days"
                                  :filter "logged > date('now', 'localtime', '-7 days')"))))
     (cons (cibus--table 'goals)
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
     (cons (cibus--table 'weights)
           (list :file file :table "weights" :label "Weights"
                 :columns '((:name weight_id :label "ID" :type integer :pk t :width 5)
                            (:name weighed_on :label "Date" :type date :required t
                                   :unique t :default today)
                            (:name weight_kg :label "Weight (kg)" :type number :required t
                                   :decimals 1 :width 11))
                 :default-sort '((weighed_on . desc))))
     (cons (cibus--table 'daily)
           (list :file file :label "Daily totals"
                 :columns (mapcar (lambda (n)
                                    (list :name (intern (format "sum_%s" n))
                                          :decimals (cibus--decimals n)))
                                  shown)
                 :pivot (list :source intake
                              :rows '((logged :by day))
                              :measures (mapcar (lambda (n) (list :sum n)) shown))
                 :default-sort '((logged_day . desc)))))))

;;;###autoload (autoload 'cibus-database-create "cibus" nil t)
(defun cibus-database-create (file)
  "Write the schema of a nutrition database for FILE, and create the database.
The schema follows `cibus-label-standard', `cibus-nutrients', and
`cibus-shown-nutrients' as they are set at the time of the call, and
is written beside FILE, where Tabularium keeps the schema of a
database; thereafter it is an ordinary schema file, which may be
edited as any other.  The database is listed in Tabularium's registry
under the label \"Cibus\", and `cibus-database' is set to FILE for the
remainder of the session.

Neither FILE nor its schema file may exist already.  When tables of
another loaded database bear the names of `cibus-tables', that
database is closed, with the user's consent."
  (interactive
   (progn
     (cibus--check-tabularium)
     (list (read-file-name (cibus--prompt "Nutrition database: ")
                           (file-name-directory (expand-file-name cibus-database))
                           nil nil (file-name-nondirectory cibus-database)))))
  (cibus--check-tabularium)
  (let* ((file (expand-file-name file))
         (schema-file (tabularium-schema-file file))
         (names (mapcar #'cdr cibus-tables))
         (taken (seq-filter #'tabularium-get-schema names))
         (elsewhere (not (equal file (expand-file-name cibus-database)))))
    ;; Refused before anything is written.
    (when (or (file-exists-p file) (file-exists-p schema-file))
      (user-error "%s exists already"
                  (abbreviate-file-name (if (file-exists-p file) file schema-file))))
    (when taken
      (let ((others (delete-dups (delq nil (mapcar #'tabularium-schema-database taken))))
            (names (mapconcat (lambda (n) (format-message "`%s'" n)) taken ", ")))
        ;; Tables are known by their names across every database loaded:
        ;; two databases cannot both be loaded with these.
        (unless (and others
                     (y-or-n-p (cibus--prompt "Close %s, whose tables share these names? "
                                              (mapconcat #'abbreviate-file-name others ", "))))
          (user-error "Tables named %s are loaded already (see `cibus-tables')" names))
        (mapc #'tabularium-close-database others)))
    (condition-case err
        (progn
          ;; With the home directory written as `~', so that the file
          ;; still names the database where the home directory is elsewhere.
          (dolist (schema (cibus--schemata (abbreviate-file-name file)))
            (apply #'tabularium-define-schema (car schema) (cdr schema)))
          (apply #'tabularium-define-table-order
                 (mapcar #'cibus--table
                         '(intake daily foods recipes recipe-items vessels goals weights))))
      ;; A schema refused, from a nutrient misnamed, say: none is kept,
      ;; or the next attempt would find its names taken.
      (error
       (setq tabularium-schemata
             (seq-remove (lambda (s) (member (car s) names)) tabularium-schemata))
       (signal (car err) (cdr err))))
    (tabularium-save-schema-file (cibus--table 'foods))
    (setq cibus-database (abbreviate-file-name file))
    ;; The database and its tables are made as each is readied, and the
    ;; database listed in the registry, before a view is opened: opening
    ;; finds a table by name, which a database listed before may share.
    (dolist (cell cibus-tables)
      (tabularium-call-with-table (cdr cell) #'ignore))
    (tabularium-registry-add-database file (cibus--table 'intake))
    (tabularium-set-database-label file "Cibus")
    (let ((refused (condition-case err
                       (progn (cibus--open 'intake) nil)
                     (user-error (error-message-string err)))))
      (message "%s" (format-message "Created %s%s%s"
                                    (abbreviate-file-name file)
                                    (if elsewhere " (`cibus-database' for this session)" "")
                                    (if refused (concat ".  " refused) ""))))))

;;;###autoload (autoload 'cibus-database-view "cibus" nil t)
(defun cibus-database-view (&optional role)
  "Show a table of the nutrition database in Tabularium's view.
ROLE names the table, as a role of `cibus-tables': the intake by
default, and, interactively with a prefix argument, a role read with
completion.  Another database open in Tabularium is closed first.
Called from a daily buffer or a recipe's buffer, the view is shown in
the main window of the frame, where its columns have room."
  (interactive
   (list (if current-prefix-arg
             (intern (completing-read (cibus--prompt "Table [intake]: ")
                                      (mapcar (lambda (cell) (symbol-name (car cell)))
                                              cibus-tables)
                                      nil t nil nil "intake"))
           'intake)))
  (let ((open (let ((table (tabularium-current-table)))
                (and table (tabularium-schema-database table))))
        (db (cibus--database)))
    (when (and open (not (cibus--same-file-p open db)))
      (tabularium-close-database open)
      (message "Closed %s" (abbreviate-file-name open)))
    (cibus--open (or role 'intake))
    ;; From a daily buffer or a recipe in a side window, or beside another,
    ;; the view takes the main window, where its columns have room.
    (when (cibus--buffer-p)
      (select-window (cibus--main-window)))
    (tabularium-view)))

(provide 'cibus-schema)

;;; cibus-schema.el ends here
