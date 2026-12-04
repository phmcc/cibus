;;; cibus-recipe.el --- Recipes for Cibus  -*- lexical-binding: t; -*-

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

;; Recipes: foods made of other foods, recorded per 100 g of their
;; weight.  What a recipe comes to, the choice and the making of one,
;; its weighing in a vessel, and its buffer.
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

;; The variables of Tabularium that this file reads, for a compilation
;; without it.
(defvar tabularium-details-mode-map)

;; Defined in modules that load after this one.
(declare-function cibus--entry-at-point "cibus-daily")

;;; * 1 Recipes

;;; ** 1.1 What a Recipe Comes To

(defvar-local cibus-recipe--id nil
  "The recipe a recipe's buffer shows.")

(defvar-local cibus-recipe--day nil
  "The day this buffer's recipe is logged on: a daily buffer's, or nil for today.
That of the daily buffer the recipe was opened from.")

(defun cibus--recipe-name (recipe-id)
  "Return the name of recipe RECIPE-ID, for a message."
  (or (caar (cibus--query 'recipes (format "SELECT name FROM %s WHERE recipe_id = ?"
                                           (cibus--sql-table 'recipes))
                          recipe-id))
      (format "recipe #%s" recipe-id)))

(defun cibus--recipe-food (recipe-id)
  "Return the foods row that records recipe RECIPE-ID, as an alist, or nil."
  (car (cibus--rows 'foods "recipe_id = ?" recipe-id)))

(defun cibus--recipe-serving (recipe)
  "Return the grams of a serving of RECIPE, an alist, or nil when it has none."
  (let ((grams (cibus--number (alist-get 'serving_g recipe))))
    (and grams (> grams 0) grams)))

(defun cibus--recipe-weighed-p (recipe)
  "Return non-nil when RECIPE, an alist, has been weighed whole.
A recipe weighed is an amount that runs out, as a pot of stew does, and
what is left of it is kept track of; one never weighed, as a sandwich
made again and again is not, weighs what its ingredients do."
  (and (cibus--number (alist-get 'gross_g recipe)) t))

(defun cibus--recipe-food-values (recipe recipe-id)
  "Return the foods row values that record RECIPE, an alist, numbered RECIPE-ID.
Per 100 g, with the recipe's serving when it says how many it makes.
A nutrient not shown day to day that the recipe holds none of is left
empty: none of its ingredients gave it, most likely, rather than each
giving zero."
  (let ((serving (cibus--recipe-serving recipe))
        (shown (cibus--shown)))
    (append `((name . ,(alist-get 'name recipe))
              (source . "recipe")
              (label . ,(symbol-name cibus-label-standard))
              (per . "100 g")
              (serving_unit . "g")
              (serving_quantity . ,(if serving (cibus--round serving) ""))
              (recipe_id . ,recipe-id))
            (mapcar (lambda (n)
                      (let ((value (cibus--number (alist-get n recipe))))
                        (cons n (if (or (null value)
                                        (and (zerop value) (not (memq n shown))))
                                    ""
                                  (cibus--round value)))))
                    (cibus--stored-nutrients)))))

(defun cibus--recipe-current-p (food recipe)
  "Return non-nil when FOOD records RECIPE as it stands, both alists.
That is, when bringing the food up to date would change nothing."
  (and food
       (cl-every (lambda (cell)
                   (let* ((was (alist-get (car cell) food))
                          (a (cibus--number was))
                          (b (cibus--number (cdr cell))))
                     (cond ((and a b) (= a b))
                           ((or a b) nil)
                           ((cibus--blank-p (cdr cell)) (cibus--blank-p was))
                           (t (equal was (cdr cell))))))
                 (cibus--recipe-food-values recipe (alist-get 'recipe_id recipe)))))

(defun cibus--recipe-sync (recipe-id &optional create)
  "Bring the food that records recipe RECIPE-ID up to date, and return its key.
With CREATE, the food is made when the recipe has none yet, as
submitting or logging the recipe makes it; without, a recipe not yet
submitted is left without one, and nil returned.  Nothing is done
while the recipe has no ingredients, or weighs nothing."
  (let ((recipe (cibus--row 'recipes recipe-id)))
    (when (and recipe
               (> (or (cibus--number (alist-get 'raw_g recipe)) 0) 0)
               (> (or (cibus--number (alist-get 'total_g recipe)) 0) 0))
      (let ((food (cibus--recipe-food recipe-id)))
        (cond ((null food)
               (and create
                    (cibus--insert 'foods (cibus--recipe-food-values recipe recipe-id))))
              ((cibus--recipe-current-p food recipe)
               (alist-get 'food_id food))
              (t (cibus--update 'foods (alist-get 'food_id food)
                                (cibus--recipe-food-values recipe recipe-id))
                 (alist-get 'food_id food)))))))

(defun cibus--recipe-gaps (recipe-id)
  "Return the gaps in the ingredients of recipe RECIPE-ID, as lines of text.
A gap is a nutrient shown day to day left empty in a food with energy,
which most likely means a value not copied from its label rather than
none.  An empty value counts as zero in what the recipe comes to.
Sodium and salt each stand in for the other."
  (let ((gaps '()))
    (dolist (item (cibus--rows 'recipe-items "recipe_id = ?" recipe-id))
      (let* ((food (cibus--row 'foods (alist-get 'food_id item)))
             (kcal (cibus--number (alist-get 'kcal food)))
             (empty (lambda (n) (cibus--blank-p (alist-get n food))))
             (missing (seq-filter (lambda (n)
                                    (and (funcall empty n)
                                         (pcase n
                                           ('sodium (funcall empty 'salt))
                                           ('salt (funcall empty 'sodium))
                                           (_ t))))
                                  (remq 'kcal (cibus--shown)))))
        (when (and kcal (> kcal 0) missing)
          (push (format "%s: %s" (alist-get 'food item)
                        (mapconcat (lambda (n) (downcase (cibus--label n)))
                                   missing ", "))
                gaps))))
    (nreverse gaps)))

(defun cibus--recipe-eaten (food)
  "Return (GRAMS . ENTRIES): how much of FOOD has been logged, and how often."
  (let ((rows (cibus--select 'intake '(grams) "food_id = ?" food)))
    (cons (apply #'+ (mapcar (lambda (r) (or (cibus--number (alist-get 'grams r)) 0)) rows))
          (length rows))))

(defun cibus--recipe-line (recipe)
  "Return RECIPE, an alist, as one line of its nutrients per 100 g.
The weight of a serving follows the name when the recipe has servings.
Every nutrient the recipe holds is given."
  (let ((serving (cibus--recipe-serving recipe)))
    (format "%s, per 100 g%s: %s" (alist-get 'name recipe)
            (if serving
                (format " (a serving is %s g)" (cibus--weight (cibus--round serving)))
              "")
            (mapconcat (lambda (cell)
                         (let ((unit (cibus--unit (car cell))))
                           (format "%s %s %s" (downcase (cibus--label (car cell)))
                                   (cibus--amount (cdr cell) unit t) unit)))
                       (seq-remove (lambda (cell) (zerop (cdr cell)))
                                   (cibus--nutrient-values recipe))
                       ", "))))

;;; ** 1.2 Choosing a Recipe

(defconst cibus--new-recipe (cibus--sentinel "NEW")
  "The candidate that starts a new recipe.")

(defun cibus--choose-recipe (prompt &optional new)
  "Read a recipe by name with PROMPT, the newest first, and return its key.
With NEW, `new' is returned for a new recipe, the first choice.  A name
two recipes share is told apart by their keys."
  (let* ((rows (cibus--query 'recipes (format "SELECT recipe_id, name FROM %s \
ORDER BY recipe_id DESC" (cibus--sql-table 'recipes))))
         (choices (append (and new (list (cons cibus--new-recipe 'new)))
                          (cl-mapcar #'cons
                                     (cibus--distinct-texts (mapcar #'cadr rows)
                                                            (mapcar #'car rows))
                                     (mapcar #'car rows)))))
    (unless choices
      (user-error "No recipes yet"))
    (cdr (assoc (completing-read (cibus--prompt prompt)
                                 (lambda (string pred action)
                                   (if (eq action 'metadata)
                                       '(metadata (display-sort-function . identity)
                                                  (cycle-sort-function . identity))
                                     (complete-with-action action (mapcar #'car choices)
                                                           string pred)))
                                 nil t)
                choices))))

(defun cibus--read-recipe (&optional new)
  "Return the recipe of this buffer or of the row at point, or one read.
Read by name, the newest first; with NEW, `new' is returned for a new
recipe."
  (or (pcase (and (derived-mode-p 'tabularium-view-mode)
                  (cibus--role-of (tabularium-current-table)))
        ('recipes (tabularium-row-id-at-point))
        ('recipe-items (when-let* ((id (tabularium-row-id-at-point)))
                         (alist-get 'recipe_id
                                    (tabularium-get-row (cibus--table 'recipe-items) id))))
        ('foods (when-let* ((id (tabularium-row-id-at-point)))
                  (cibus--number
                   (alist-get 'recipe_id (tabularium-get-row (cibus--table 'foods) id))))))
      (and (derived-mode-p 'cibus-recipe-mode) cibus-recipe--id)
      (cibus--choose-recipe "Recipe: " new)))

(defvar cibus--recipe-name-history nil
  "Names of the recipes, for `read-string' to go back through.")

(defun cibus--read-recipe-name (&optional current)
  "Read a recipe's name, CURRENT by default; earlier names are its history."
  (let ((cibus--recipe-name-history
         (mapcar #'car (cibus--query 'recipes (format "SELECT name FROM %s GROUP BY name \
ORDER BY MAX(recipe_id) DESC" (cibus--sql-table 'recipes))))))
    (catch 'done
      (while t
        (let ((name (string-trim (read-string (cibus--prompt "Recipe name%s: "
                                                             (if current
                                                                 (format " [%s]" current)
                                                               ""))
                                              nil 'cibus--recipe-name-history))))
          (cond ((not (string-empty-p name)) (throw 'done name))
                (current (throw 'done current))
                (t (message "A recipe needs a name") (sit-for 1))))))))

;;; ** 1.3 Making a Recipe

;;;###autoload (autoload 'cibus-recipe "cibus" nil t)
(defun cibus-recipe (recipe-id &optional template)
  "Show recipe RECIPE-ID, in whose buffer its ingredients and weight are entered.
Interactively, the recipe is chosen by name, the newest first, or a
new one is started.  RECIPE-ID `new' starts a new recipe, whose name
is asked for.  With TEMPLATE, the key of another recipe, the new
recipe begins with copies of its ingredients and servings, to be
changed and added to; interactively, a prefix argument reads TEMPLATE
by name.  For example, a sandwich of bacon, egg, and cheese may begin
from one of egg and cheese."
  (interactive
   (if current-prefix-arg
       (list 'new (cibus--choose-recipe "Template: "))
     (list (cibus--read-recipe t))))
  (if (eq recipe-id 'new)
      (cibus-recipe-new (cibus--read-recipe-name) template (cibus--daily-day) t)
    (cibus-recipe-show recipe-id)))

;;;###autoload (autoload 'cibus-recipe-new "cibus" nil t)
(defun cibus-recipe-new (name &optional template day add)
  "Start a recipe NAME, created on DAY or today; show it and return its key.
With TEMPLATE, the key of another recipe, its ingredients and servings
are copied.  With ADD, as interactively, ingredients are then asked
for, as `cibus-recipe-add' asks for them; interactively, DAY is that
of the daily buffer when called from one.

\\<cibus-recipe-mode-map>Once submitted with \\[cibus-recipe-submit], or once some of it is logged, the
recipe is recorded as a food of the same name, per 100 g of its
weight: its weight whole once \\[cibus-recipe-weigh] has recorded it, and the
weight of its ingredients until then."
  (interactive (list (cibus--read-recipe-name) nil (cibus--daily-day) t))
  (let ((id (cibus--insert 'recipes `((name . ,name)
                                      (created_on . ,(cibus--date (or day (current-time))))))))
    (when template
      (let ((servings (cibus--number (alist-get 'servings (cibus--row 'recipes template)))))
        (when servings
          (cibus--update 'recipes id `((servings . ,servings)))))
      (dolist (item (cibus--select 'recipe-items '(food_id amount unit)
                                   "recipe_id = ?" template))
        (cibus--insert 'recipe-items `((recipe_id . ,id)
                                       (food_id . ,(alist-get 'food_id item))
                                       (amount . ,(alist-get 'amount item))
                                       (unit . ,(alist-get 'unit item))))))
    (cibus--refresh)
    (cibus-recipe-show id)
    (when add
      (cibus-recipe-add id))
    id))

(defun cibus--recipe-add-item (recipe-id food amount)
  "Add AMOUNT, (AMOUNT . UNIT), of FOOD to recipe RECIPE-ID.
The recipe's food is brought up to date.  Return the item's key."
  (cibus--check-unit food (cdr amount))
  (prog1 (cibus--insert 'recipe-items `((recipe_id . ,recipe-id) (food_id . ,food)
                                        (amount . ,(car amount)) (unit . ,(cdr amount))))
    (cibus--recipe-sync recipe-id)
    (cibus--refresh)))

(defun cibus--recipe-then (recipe-id)
  "Return the action to add a food entered from its label to recipe RECIPE-ID.
How much went in is asked for, as for any ingredient, the quantity it
went into a recipe in last, or 100 g, offered; as `cibus--form-then'
takes it, its hint \"Add\"."
  (cons "Add"
        (lambda (id)
          (let ((amount (cibus--read-amount id (cibus--ingredient-amount id))))
            (cibus--recipe-add-item recipe-id id amount)
            (message "%s" (format-message "Added `%s' (%s) to `%s'"
                                          (cibus--food-text id)
                                          (cibus--amount-text (car amount) (cdr amount)
                                                              (cibus--food-count id))
                                          (cibus--recipe-name recipe-id)))))))

(defun cibus-recipe-add (recipe-id)
  "Add ingredients to recipe RECIPE-ID, one after another, by name or barcode.
The quantity of each is asked for, the quantity in which the food last
went into a recipe being offered.  Choosing <<DONE>>, or entering
nothing, ends the sequence, as \\[keyboard-quit] does."
  (interactive (list (cibus--read-recipe)))
  (let ((added 0))
    (condition-case nil
        (catch 'done
          (while t
            (condition-case err
                (let ((food (cibus--read-food (if (zerop added)
                                                  "Ingredient: "
                                                "Next ingredient: ")
                                              t (cibus--recipe-then recipe-id))))
                  (if (not (integerp food))
                      (throw 'done nil)
                    (cibus--recipe-add-item recipe-id food
                                            (cibus--read-amount
                                             food (cibus--ingredient-amount food)))
                    (cl-incf added)))
              ;; A barcode misread, say: said, and the next asked for.
              (user-error (message "%s" (error-message-string err))
                          (sit-for 1.5)))))
      (quit nil))
    (message "Added %d ingredient%s" added (if (= added 1) "" "s"))))

(defun cibus-recipe-scan (recipe-id barcode)
  "Add the food with BARCODE to recipe RECIPE-ID, asking for its quantity.
A product new to the database is looked up in Open Food Facts.  A
digit typed in the recipe's buffer begins the barcode, so that a
barcode scanner may be used there directly."
  (interactive (list (cibus--read-recipe)
                     (read-string (cibus--prompt "Ingredient's barcode: ")
                                  (cibus--typed-digit))))
  (let ((barcode (string-trim barcode)))
    (unless (cibus--barcode-p barcode)
      (user-error "Not a barcode: %s" barcode))
    (unless (cibus--barcode-valid-p barcode)
      (user-error "Invalid barcode: %s" barcode))
    (let ((food (cibus--barcode-food barcode (cibus--recipe-then recipe-id))))
      (when (integerp food)
        (cibus--recipe-add-item recipe-id food
                                (cibus--read-amount food (cibus--ingredient-amount food)))))))

(defun cibus-recipe-search (recipe-id words)
  "Search for a food by WORDS and add it to recipe RECIPE-ID.
The search is that of `cibus-search'.  The quantity is asked for, the
quantity in which the food last went into a recipe, or 100 g, being
offered."
  (interactive (list (cibus--read-recipe) (cibus--read-words)))
  (let ((food (cibus--search-food words (cibus--recipe-then recipe-id))))
    (cond ((integerp food)
           (cibus--recipe-add-item recipe-id food
                                   (cibus--read-amount food (cibus--ingredient-amount food))))
          ((null food) (user-error "No food chosen")))))

(defun cibus-recipe-set-amount ()
  "Change the quantity of the ingredient at point, or of each marked ingredient."
  (interactive)
  (let ((recipes '()))
    (dolist (id (cibus--targets))
      (let* ((item (car (cibus--select 'recipe-items '(recipe_id food_id amount unit)
                                       "item_id = ?" id)))
             (food (alist-get 'food_id item))
             (amount (cibus--read-amount food
                                         (cons (cibus--round (cibus--number (alist-get 'amount item)))
                                               (alist-get 'unit item)))))
        (cibus--check-unit food (cdr amount))
        (cibus--update 'recipe-items id `((amount . ,(car amount)) (unit . ,(cdr amount))))
        (cl-pushnew (alist-get 'recipe_id item) recipes)))
    (mapc #'cibus--recipe-sync recipes)
    (setq cibus--marks nil)
    (cibus--refresh)))

(defun cibus--recipe-take-out (ids &optional foods)
  "Take the ingredients IDS out of their recipes, and delete FOODS.
Return the ingredients, as rows of their recipe and food."
  (let ((items (mapcar (lambda (id) (car (cibus--select 'recipe-items '(recipe_id food food_id)
                                                        "item_id = ?" id)))
                       ids)))
    (tabularium-delete-rows (cibus--table 'recipe-items) ids)
    (when foods
      (tabularium-delete-rows (cibus--table 'foods) foods))
    (mapc #'cibus--recipe-sync
          (delete-dups (mapcar (lambda (i) (alist-get 'recipe_id i)) items)))
    (setq cibus--marks nil)
    (cibus--refresh)
    items))

(defun cibus-recipe-remove ()
  "Remove the ingredient at point, or the marked ingredients, from the recipe.
Their foods remain in the database."
  (interactive)
  (let* ((ids (cibus--targets))
         (items (cibus--recipe-take-out ids)))
    (message "%s" (if (cdr ids)
                      (format "Removed %d ingredients" (length ids))
                    (format-message "Removed `%s'" (alist-get 'food (car items)))))))

(defun cibus-recipe-delete ()
  "Remove the ingredient at point, or the marked ones, and their unused foods.
This lies between \\<cibus-recipe-mode-map>\\[cibus-recipe-remove], which keeps the foods, and \\[cibus-recipe-expunge],
which deletes them with everything that refers to them.  A food is
deleted, with the user's consent, when no entry and no other
ingredient refers to it and it records no recipe."
  (interactive)
  (let* ((ids (cibus--targets))
         (foods (delete-dups
                 (mapcar (lambda (id)
                           (alist-get 'food_id (car (cibus--select 'recipe-items '(food_id)
                                                                   "item_id = ?" id))))
                         ids)))
         (unused (cibus--ask-delete-foods (cibus--foods-used-only-by foods 'recipe-items ids))))
    (cibus--recipe-take-out ids unused)
    (message "Removed %d ingredient%s%s" (length ids) (if (cdr ids) "s" "")
             (if unused (format " and deleted %d food%s" (length unused)
                                (if (cdr unused) "s" ""))
               ""))))

(defun cibus-recipe-duplicate ()
  "Add the ingredient at point, or each marked one, again in the same quantity."
  (interactive)
  (dolist (id (cibus--targets))
    (let ((item (car (cibus--select 'recipe-items '(recipe_id food_id amount unit)
                                    "item_id = ?" id))))
      (cibus--recipe-add-item (alist-get 'recipe_id item) (alist-get 'food_id item)
                              (cons (cibus--number (alist-get 'amount item))
                                    (alist-get 'unit item)))))
  (setq cibus--marks nil)
  (cibus--refresh))

(defun cibus-recipe-expunge ()
  "Delete the food of the ingredient at point, or of each marked ingredient.
Every ingredient of any recipe and every entry of the intake that
refers to such a food is deleted with it, once the user has agreed;
the prompt gives their numbers."
  (interactive)
  (cibus--expunge-food
   (delete-dups (mapcar (lambda (id)
                          (alist-get 'food_id
                                     (car (cibus--select 'recipe-items '(food_id)
                                                         "item_id = ?" id))))
                        (cibus--targets))))
  (setq cibus--marks nil))

(defun cibus-recipe-undo ()
  "Undo the last change to the ingredients of recipes."
  (interactive)
  (cibus--with-table 'recipe-items (tabularium-undo))
  (when cibus-recipe--id
    (cibus--recipe-sync cibus-recipe--id))
  (cibus--refresh))

(defun cibus-recipe-redo ()
  "Redo the last change to the ingredients of recipes that was undone."
  (interactive)
  (cibus--with-table 'recipe-items (tabularium-redo))
  (when cibus-recipe--id
    (cibus--recipe-sync cibus-recipe--id))
  (cibus--refresh))

(defun cibus-recipe-edit-item ()
  "Open the ingredient at point in its form."
  (interactive)
  (cibus--edit-row 'recipe-items (cibus--entry-at-point)))

(defun cibus--vessel-text (row)
  "Return vessel ROW, (KEY NAME TARE), as a choice names it."
  (format "%s (%s g)" (nth 1 row) (cibus--weight (or (cibus--number (nth 2 row)) 0))))

(defun cibus--read-vessel (recipe-id)
  "Read the vessel recipe RECIPE-ID is weighed in, adding one new if need be.
Return its key, or nil for none."
  (let* ((rows (cibus--query 'vessels (format "SELECT vessel_id, name, tare_g FROM %s \
ORDER BY name COLLATE NOCASE" (cibus--sql-table 'vessels))))
         (current (or (cibus--number
                       (caar (cibus--query 'recipes (format "SELECT vessel_id FROM %s \
WHERE recipe_id = ?" (cibus--sql-table 'recipes)) recipe-id)))
                      (cibus--number
                       (caar (cibus--query 'recipes (format "SELECT vessel_id FROM %s \
WHERE vessel_id IS NOT NULL ORDER BY recipe_id DESC LIMIT 1" (cibus--sql-table 'recipes)))))))
         ;; None: weighed alone, the scale set to zero under it.
         (none (cibus--sentinel "NONE"))
         (new (cibus--sentinel "NEW"))
         (choices (append (mapcar (lambda (r) (cons (cibus--vessel-text r) (car r))) rows)
                          (list (cons none nil) (cons new 'new))))
         (default (or (car (seq-find (lambda (c) (equal (cdr c) current)) choices)) none))
         (choice (cdr (assoc (completing-read (cibus--prompt "Weighed in [%s]: " default)
                                              (mapcar #'car choices) nil t nil nil default)
                             choices))))
    (if (eq choice 'new)
        (let ((name (string-trim (read-string (cibus--prompt "New vessel's name: ")))))
          (when (string-empty-p name)
            (user-error "A vessel needs a name"))
          (cibus--insert 'vessels
                         `((name . ,name)
                           (tare_g . ,(cibus--read-mass (format-message "`%s' empty" name))))))
      choice)))

(defun cibus--read-mass (prompt &optional optional)
  "Read a mass with PROMPT and return it in grams.
A number alone is in grams, and one followed by kg, oz, or lb in that
unit.  With OPTIONAL, nothing typed returns nil."
  (catch 'done
    (while t
      (let* ((text (string-trim (read-string (cibus--prompt "%s (g%s): " prompt
                                                            (if optional ", RET for none" "")))))
             (amount (cibus--parse-amount text "g")))
        (cond ((and optional (string-empty-p text)) (throw 'done nil))
              ((equal (cdr amount) "g") (throw 'done (cibus--round (car amount))))
              (t (message "Weight: 1400, 1.4 kg, or 3 lb") (sit-for 1)))))))

(defun cibus-recipe-weigh (recipe-id vessel weight)
  "Record that recipe RECIPE-ID weighs WEIGHT grams whole, in VESSEL.
VESSEL is the key of a vessel, whose tare is subtracted from WEIGHT,
or nil when the recipe is weighed alone, the scale having been set to
zero under it.  WEIGHT nil clears the weight, so that the recipe again
weighs what its ingredients weigh.  Interactively, the vessel is
chosen, or a new one is named and weighed empty.

The food that records the recipe is brought up to date: its nutrients
are given per 100 g of the recipe whole, whatever water cooking
removed from the ingredients or added to them.  A recipe that has been
weighed is one that is used up over time, as a pot of stew is, and
what remains of it is shown."
  (interactive (let* ((id (cibus--read-recipe))
                      (vessel (cibus--read-vessel id)))
                 (list id vessel
                       (cibus--read-mass (if vessel "Weight with the vessel" "Weight") t))))
  (let ((tare (if vessel
                  (or (cibus--number (caar (cibus--query 'vessels (format "SELECT tare_g FROM %s \
WHERE vessel_id = ?" (cibus--sql-table 'vessels)) vessel)))
                      0)
                0)))
    (when (and weight (<= weight tare))
      (user-error "Weight must exceed the vessel's %s g" (cibus--weight tare)))
    (cibus--update 'recipes recipe-id `((vessel_id . ,(or (and weight vessel) ""))
                                        (gross_g . ,(or weight ""))))
    (cibus--recipe-sync recipe-id)
    (cibus--refresh)
    (let ((recipe (cibus--row 'recipes recipe-id)))
      (message "%s" (format-message
                     (if weight "`%s' weighs %s g" "`%s' weighs %s g, that of its ingredients")
                     (alist-get 'name recipe)
                     (cibus--weight (cibus--round (or (cibus--number (alist-get 'total_g recipe))
                                                      0))))))))

(defun cibus-recipe-servings (recipe-id servings)
  "Record the number of SERVINGS of recipe RECIPE-ID, or none when nil.
The food that records the recipe then has a serving of that fraction
of the recipe's weight, by which it may be logged."
  (interactive
   (list (cibus--read-recipe)
         (let ((text (string-trim (read-string (cibus--prompt
                                                "Servings it makes (RET for none): ")))))
           (cond ((string-empty-p text) nil)
                 ((and (cibus--number text) (> (cibus--number text) 0)) (cibus--number text))
                 (t (user-error "Invalid servings: %s" text))))))
  (cibus--update 'recipes recipe-id `((servings . ,(or servings ""))))
  (cibus--recipe-sync recipe-id)
  (cibus--refresh))

(defun cibus-recipe-rename (recipe-id name)
  "Rename recipe RECIPE-ID to NAME, and the food that records it likewise."
  (interactive (let ((id (cibus--read-recipe)))
                 (list id (cibus--read-recipe-name (cibus--recipe-name id)))))
  (cibus--update 'recipes recipe-id `((name . ,name)))
  (cibus--recipe-sync recipe-id)
  (cibus--refresh))

(defun cibus-recipe-log (recipe-id)
  "Log some of recipe RECIPE-ID, asking for the quantity.
Return the key of the entry.  The food that records the recipe is
added first if it does not exist yet.  The entry is made on the day of
the daily buffer from which the recipe's buffer was opened, or today.
A number alone is in grams; a quantity in servings, such as 1.5 s, is
accepted once the recipe records how many servings it makes.  The
quantity last logged, or `cibus-default-amount', is offered.  The meal
is asked for, or taken from the hour, as `cibus-meal-by-hour'
specifies."
  (interactive (list (cibus--read-recipe)))
  (let ((food (or (cibus--recipe-sync recipe-id t)
                  (user-error "No ingredients yet"))))
    (cibus--log-usual food t
                      (and (derived-mode-p 'cibus-recipe-mode) cibus-recipe--day))))

;;;###autoload (autoload 'cibus-recipe-submit "cibus" nil t)
(defun cibus-recipe-submit (recipe-id &optional show)
  "Add the food that records recipe RECIPE-ID to the database, or update it.
The food bears the name of the recipe and is given per 100 g, with a
serving when the recipe records how many servings it makes, so that it
may be logged by weight or by the serving as any other food; it is not
logged.  Once the food exists, the commands of the recipe's buffer
keep it up to date; this command does so after a change made
elsewhere, such as in a view of the recipes table.  With SHOW, as
interactively, the recipe is then shown."
  (interactive (list (cibus--read-recipe) t))
  (let ((recipe (or (cibus--row 'recipes recipe-id)
                    (user-error "No recipe #%s" recipe-id))))
    ;; Refused before anything is written.
    (unless (> (or (cibus--number (alist-get 'raw_g recipe)) 0) 0)
      (user-error "No ingredients in `%s'" (alist-get 'name recipe)))
    (unless (> (or (cibus--number (alist-get 'total_g recipe)) 0) 0)
      (user-error "Invalid weight for `%s'" (alist-get 'name recipe)))
    (let ((was (cibus--recipe-food recipe-id)))
      (cibus--recipe-sync recipe-id t)
      (cibus--refresh)
      (when (and show (not (derived-mode-p 'cibus-recipe-mode)))
        (cibus-recipe-show recipe-id))
      (message "%s" (format-message (if was "Updated `%s'" "Added `%s' to the database")
                                    (alist-get 'name recipe))))))

;;; ** 1.4 The Recipe's Buffer

(defvar cibus-recipe-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabularium-details-mode-map)
    ;; Its ingredients, with the keys the daily buffer has for its entries.
    (define-key map (kbd "L") #'cibus-recipe-log)
    (define-key map (kbd "A") #'cibus-recipe-add)
    (define-key map (kbd "N") #'cibus-new-food)
    (define-key map (kbd "S") #'cibus-recipe-scan)
    (dotimes (i 10)
      (define-key map (kbd (number-to-string i)) #'cibus-recipe-scan))
    (define-key map (kbd "/") #'cibus-recipe-search)
    (define-key map (kbd "RET") #'cibus-recipe-edit-item)
    (define-key map (kbd "Q") #'cibus-recipe-set-amount)
    (define-key map (kbd "+") #'cibus-recipe-duplicate)
    (define-key map (kbd "x") #'cibus-recipe-remove)
    (define-key map (kbd "D") #'cibus-recipe-delete)
    (define-key map (kbd "X") #'cibus-recipe-expunge)
    (define-key map (kbd "C-/") #'cibus-recipe-undo)
    (define-key map (kbd "C-_") #'cibus-recipe-undo)
    (define-key map (kbd "C-x u") #'cibus-recipe-undo)
    (define-key map (kbd "C-?") #'cibus-recipe-redo)
    (define-key map (kbd "C-S-/") #'cibus-recipe-redo)
    (define-key map (kbd "M-_") #'cibus-recipe-redo)
    (define-key map (kbd "n") #'cibus-next-entry)
    (define-key map (kbd "p") #'cibus-previous-entry)
    (define-key map (kbd "TAB") #'cibus-next-entry)
    (define-key map (kbd "<backtab>") #'cibus-previous-entry)
    (define-key map [remap next-line] #'cibus-next-entry)
    (define-key map [remap previous-line] #'cibus-previous-entry)
    (define-key map (kbd "m") #'cibus-mark)
    (define-key map (kbd "U") #'cibus-unmark-all)
    ;; The recipe itself.
    (define-key map (kbd "W") #'cibus-recipe-weigh)
    (define-key map (kbd "#") #'cibus-recipe-servings)
    (define-key map (kbd "$") #'cibus-recipe-rename)
    (define-key map (kbd "C") #'cibus-recipe-copy)
    (define-key map (kbd ".") #'cibus-recipe-submit)
    (define-key map (kbd "g") #'cibus-refresh-buffer)
    (define-key map (kbd "=") #'cibus-refresh-buffer)
    map)
  "Keymap for `cibus-recipe-mode'.")

(define-derived-mode cibus-recipe-mode tabularium-details-mode "Cibus-Recipe"
  "Major mode of a recipe's buffer: its ingredients, weight, and nutrients.
\\{cibus-recipe-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-details-refresh))))

;;;###autoload (autoload 'cibus-recipe-show "cibus" nil t)
(defun cibus-recipe-show (recipe-id)
  "Show recipe RECIPE-ID: its ingredients, its weight, and its nutrients.
Called from a daily buffer, the recipe's buffer takes the window of
the daily buffer, quitting it shows the daily buffer again, and any of
the recipe logged from it is logged on the day the daily buffer shows."
  (interactive (list (cibus--read-recipe)))
  (let ((buffer (get-buffer-create "*Cibus Recipe*"))
        (day (or (cibus--daily-day)
                 (and (derived-mode-p 'cibus-recipe-mode) cibus-recipe--day))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'cibus-recipe-mode)
        (cibus-recipe-mode))
      (unless (equal cibus-recipe--id recipe-id)
        (setq cibus--marks nil))
      (setq cibus-recipe--id recipe-id
            cibus-recipe--day day)
      (tabularium-details-set-renderer #'cibus-recipe--render)
      (let ((inhibit-read-only t))
        (cibus-recipe--render))
      (goto-char (point-min))
      (cibus--goto-line))
    (cibus--show-details buffer)
    (cibus--settle-point buffer)
    buffer))

(defun cibus-recipe-copy ()
  "Copy the nutrients of this buffer's recipe to the kill ring, as one line."
  (interactive)
  (let ((recipe (or (and cibus-recipe--id (cibus--row 'recipes cibus-recipe--id))
                    (user-error "This buffer shows no recipe"))))
    (kill-new (cibus--recipe-line recipe))
    (message "%s" (format-message "Copied the nutrients of `%s'" (alist-get 'name recipe)))))

(defun cibus-recipe--render ()
  "Draw the recipe of `cibus-recipe--id' here."
  (let ((id cibus-recipe--id))
    (cibus--sync-servings)
    ;; Changed in a view or a form since, it is brought up to date here.
    (with-demoted-errors "Cibus could not bring the recipe's food up to date: %S"
      (cibus--recipe-sync id))
    (let* ((recipe (or (cibus--row 'recipes id) (user-error "No recipe #%s" id)))
           (items (cibus--rows 'recipe-items "recipe_id = ?" id))
           (food (cibus--recipe-food id))
           (raw (cibus--number (alist-get 'raw_g recipe)))
           (total (cibus--number (alist-get 'total_g recipe)))
           (weighed (cibus--recipe-weighed-p recipe))
           (servings (cibus--number (alist-get 'servings recipe)))
           (serving (cibus--recipe-serving recipe))
           (shown (cibus--shown))
           (values (seq-filter (lambda (cell)
                                 (or (memq (car cell) shown) (not (zerop (cdr cell)))))
                               (cibus--nutrient-values recipe)))
           (gaps (cibus--recipe-gaps id))
           (map (current-local-map)))
      (tabularium-details-begin (format "Recipe: %s" (alist-get 'name recipe)))
      (tabularium-details-section "General")
      (tabularium-details-field
       "Weight"
       (cond ((not (and raw (> raw 0))) "")
             ((not weighed) (format "%s g, that of its ingredients"
                                    (cibus--weight (cibus--round raw))))
             (t (format "%s g (%d%% of the %s g of its ingredients)"
                        (cibus--weight (cibus--round (or total 0)))
                        (round (* 100 (/ (or total 0) (float raw))))
                        (cibus--weight (cibus--round raw))))))
      (unless (or (not weighed) (cibus--blank-p (alist-get 'vessel recipe)))
        (tabularium-details-field "Vessel" (alist-get 'vessel recipe)))
      (tabularium-details-field
       "Servings" (if serving
                      (format "%s, of %s g each" (cibus--weight servings)
                              (cibus--weight (cibus--round serving)))
                    ""))
      (tabularium-details-field
       "Food"
       (if (null food)
           ""
         (format-message "`%s'%s" (alist-get 'name food)
                         (if (cibus--recipe-current-p food recipe) "" ", out of date"))))
      (when food
        (let ((eaten (cibus--recipe-eaten (alist-get 'food_id food))))
          (unless (zerop (cdr eaten))
            (tabularium-details-field
             "Logged" (format "%s g in %d entr%s" (cibus--weight (round (car eaten)))
                              (cdr eaten) (if (= (cdr eaten) 1) "y" "ies"))))
          (when weighed
            (tabularium-details-field
             "Remaining" (format "%s g of %s g"
                                 (cibus--weight (max 0 (round (- (or total 0) (car eaten)))))
                                 (cibus--weight (round (or total 0))))))))
      (tabularium-details-section "Nutrients")
      (insert (propertize (format "  %-24s %12s%s\n" "" "per 100 g"
                                  (if serving
                                      (format " %12s"
                                              (format "per %s g"
                                                      (cibus--weight (cibus--round serving))))
                                    ""))
                          'face 'shadow))
      (dolist (cell values)
        (let ((unit (cibus--unit (car cell))))
          (insert (tabularium-details-fit
                   (format "  %-24s %12s%s"
                           (truncate-string-to-width
                            (format "%s (%s)" (cibus--label (car cell)) unit) 24 nil nil "…")
                           (cibus--amount (cdr cell) unit t)
                           (if serving
                               (format " %12s" (cibus--amount (* (cdr cell) (/ serving 100.0))
                                                              unit t))
                             "")))
                  "\n")))
      (tabularium-details-section (format "Ingredients (%d)" (length items)))
      (let ((counts (cibus--food-counts (mapcar (lambda (item) (alist-get 'food_id item))
                                                items))))
        (dolist (item items)
          (insert (propertize
                   (tabularium-details-fit
                    (format "  %-40s %14s %9s kcal"
                            (truncate-string-to-width (or (alist-get 'food item) "")
                                                      40 nil nil "…")
                            (cibus--amount-text (alist-get 'amount item) (alist-get 'unit item)
                                                (alist-get (alist-get 'food_id item) counts
                                                           nil nil #'equal))
                            (cibus--amount (or (cibus--number (alist-get 'kcal item)) 0) "kcal")))
                   'cibus-line (alist-get 'item_id item))
                  "\n")))
      (when gaps
        (tabularium-details-section "Empty values")
        (dolist (gap gaps)
          (dolist (line (tabularium-details-wrap gap 2))
            (insert line "\n"))))
      ;; An ingredient counted without a weight adds its nutrients but
      ;; not its grams, so the weight of a recipe never weighed falls
      ;; short of what it is, and its values per 100 g are too high.
      (let ((unknown (and (not weighed)
                          (seq-filter (lambda (item) (cibus--blank-p (alist-get 'grams item)))
                                      items))))
        (when unknown
          (tabularium-details-section "Unknown weights")
          (dolist (line (tabularium-details-wrap
                         (format "%s: weigh the recipe whole (%s), since its weight \
leaves these out"
                                 (mapconcat (lambda (item) (alist-get 'food item)) unknown ", ")
                                 (substitute-command-keys
                                  "\\<cibus-recipe-mode-map>\\[cibus-recipe-weigh]"))
                         2))
            (insert line "\n"))))
      (insert "\n" (tabularium-details-footer) "\n"
              (tabularium-hint-line map
                                    '("Log" (cibus-recipe-log "L"))
                                    '("Add" (cibus-recipe-add "A"))
                                    '("New" (cibus-new-food "N"))
                                    '("Scan" (cibus-recipe-scan "S") (cibus-recipe-scan "0" "0-9"))
                                    '("Search" (cibus-recipe-search "/")))
              (tabularium-hint-line map
                                    '("Total weight" (cibus-recipe-weigh "W"))
                                    '("Servings" (cibus-recipe-servings "#")))
              (tabularium-hint-line map
                                    '("Item ↓/↑" (cibus-next-entry "TAB")
                                      (cibus-previous-entry "<backtab>" "S-TAB"))
                                    '("Edit" (cibus-recipe-edit-item "RET"))
                                    '("Quantity" (cibus-recipe-set-amount "Q")))
              (tabularium-hint-line map
                                    '("Mark" (cibus-mark "m"))
                                    '("Duplicate" (cibus-recipe-duplicate "+"))
                                    '("Remove" (cibus-recipe-remove "x"))
                                    '("Delete" (cibus-recipe-delete "D"))
                                    '("Expunge" (cibus-recipe-expunge "X")))
              (tabularium-hint-line map
                                    '("Rename" (cibus-recipe-rename "$"))
                                    '("Copy" (cibus-recipe-copy "C"))
                                    '("Submit" (cibus-recipe-submit ".")))
              (tabularium-hint-line map
                                    '("Quit" (quit-window "q"))
                                    '("Refresh" (cibus-refresh-buffer "g")
                                      (cibus-refresh-buffer "="))))
      (cibus--paint-marks))))

(provide 'cibus-recipe)

;;; cibus-recipe.el ends here
