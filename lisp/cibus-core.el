;;; cibus-core.el --- Options and tables of Cibus  -*- lexical-binding: t; -*-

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

;; The options of Cibus, the nutrients it records, and the means by
;; which it finds, reads, and writes its tables in the database of
;; `cibus-database', with the numbers it reads and writes there.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites


(require 'cl-lib)
(require 'seq)
(require 'subr-x)
;; Needed to load Cibus, but not to compile it: Cibus names no macro
;; or `setf' place of Tabularium, so that a build that does not put
;; Tabularium on the load path, as a package manager unaware of the
;; dependency may not, compiles it all the same.
(require 'tabularium nil (bound-and-true-p byte-compile-current-file))

(unless (or (featurep 'tabularium-api) (bound-and-true-p byte-compile-current-file))
  (error "Cibus needs Tabularium 0.8.0 or later, with its public interface"))

(defconst cibus-version "0.2.0"
  "Version of Cibus, as Open Food Facts is told it.")

(defun cibus--blank-p (value)
  "Return non-nil when VALUE is empty: nil, or a string of blanks."
  (or (null value)
      (and (stringp value) (string-empty-p (string-trim value)))))

(defun cibus--prompt (format-string &rest args)
  "Return a prompt from FORMAT-STRING and ARGS, written as a message is.
Its quotes and keys are substituted, as `message' substitutes them and
the functions that read from the minibuffer do not."
  (apply #'format (substitute-command-keys format-string) args))

(defun cibus--choose (prompt choices)
  "Read one of CHOICES with PROMPT, the first by default, as in Tabularium.
CHOICES are single words in sentence case, as \"Search\" and
\"Custom\" are, and one of them must be chosen."
  (completing-read (cibus--prompt prompt) choices nil t nil nil (car choices)))

(defun cibus--sentinel (name)
  "Return the sentinel NAME, as <<DONE>> is, in Tabularium's face for one.
A sentinel stands among the candidates of a choice for something other
than a candidate: the end of a list, a new row, none."
  (propertize (format "<<%s>>" name) 'face 'tabularium-sentinel))

(defun cibus--distinct-texts (texts keys)
  "Return TEXTS made distinct by KEYS, two lists of equal length.
A text that occurs more than once is followed by its key, as in
\"Oats #12\"; one that occurs once is returned as it is.  The work is
linear in the length of TEXTS."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (text texts)
      (puthash text (1+ (gethash text counts 0)) counts))
    (cl-mapcar (lambda (text key)
                 (if (> (gethash text counts) 1) (format "%s #%s" text key) text))
               texts keys)))

;; Defined in modules that load after this one.
(declare-function cibus--buffer-p "cibus-intake")
(declare-function cibus--redraw "cibus-intake")
(declare-function cibus--sync-servings "cibus-schema")

;;; * 1 Options

(defgroup cibus nil
  "Nutrition tracking on Tabularium."
  :group 'tabularium
  :prefix "cibus-")

(defcustom cibus-database "~/cibus/cibus.db"
  "Database file in which the nutrition tables are kept.
Every command works on this database alone.  Its schema file, which
Tabularium keeps beside it, is loaded whenever a command needs a table
and the tables of `cibus-tables' are not those of this database: when
it has not been loaded yet, or when another database loaded since has
taken the names of its tables.  Such another database is then closed."
  :type 'file)

(defcustom cibus-tables
  '((foods . "cibus_foods")
    (vessels . "cibus_vessels")
    (recipes . "cibus_recipes")
    (recipe-items . "cibus_recipe_items")
    (intake . "cibus_intake")
    (goals . "cibus_goals")
    (weights . "cibus_weights")
    (daily . "cibus_daily"))
  "Internal names of the tables, as (ROLE . NAME) pairs.
Tabularium identifies a table by its internal name across every
loaded database, so these names begin with `cibus_', which no other
package needs to use.  A name that another database uses nonetheless
should be changed here before `cibus-database-create' writes the
schema; otherwise, whenever a command needs the tables of
`cibus-database', the other database is closed."
  :type '(alist :key-type symbol :value-type string))

(defcustom cibus-label-standard 'us
  "The nutrition labels foods are entered from, and the diary counts by.
`us': a label of the United States, which gives a food per serving,
sodium in milligrams, and carbohydrate with fiber counted in it.
`eu': a label of the European Union, as most of the world's are, which
gives a food per 100 g, salt in grams, and carbohydrate without fiber.

A food's form is laid out as this label is, unless it is switched to
the other; the food remembers which label it was entered from, and its
carbohydrate is counted as this standard counts it.  The views
`cibus-database-create' writes show sodium or salt as this standard
does.  Sodium and salt each stand in for the other when a food gives
only one."
  :type '(choice (const :tag "United States: per serving" us)
                 (const :tag "European Union and most others: per 100 g" eu)))

(defcustom cibus-nutrients
  '(;; As a United States label lists them.
    (kcal :label "Energy" :us-label "Calories" :unit "kcal"
          :off (("energy-kcal" . 1) ("energy-kj" . 0.2390057) ("energy" . 0.2390057))
          :usda (("208" . 1) ("958" . 1) ("957" . 1)))
    (fat :label "Fat" :us-label "Total fat" :unit "g" :off (("fat" . 1))
         :usda (("204" . 1) ("298" . 1)))
    (satfat :label "Saturated fat" :eu-label "of which saturates" :unit "g"
            :off (("saturated-fat" . 1)) :usda (("606" . 1)))
    (transfat :label "Trans fat" :unit "g" :off (("trans-fat" . 1)) :usda (("605" . 1)))
    (cholesterol :label "Cholesterol" :unit "mg" :decimals 0
                 :off (("cholesterol" . 1000)) :usda (("601" . 1)))
    (sodium :label "Sodium" :unit "mg" :decimals 0
            :off (("sodium" . 1000) ("salt" . 400)) :usda (("307" . 1)))
    (carbs :label "Carbohydrate" :us-label "Total carbohydrate" :unit "g"
           :off (("carbohydrates" . 1))
           :off-us (("carbohydrates-total" . 1) ("carbohydrates" . 1))
           :usda (("205" . 1) ("205.2" . 1)))
    (fiber :label "Fiber" :us-label "Dietary fiber" :eu-label "Fibre" :unit "g"
           :off (("fiber" . 1)) :usda (("291" . 1)))
    (sugars :label "Sugars" :us-label "Total sugars" :eu-label "of which sugars" :unit "g"
            :off (("sugars" . 1)) :usda (("269" . 1) ("269.3" . 1)))
    (added_sugars :label "Added sugars" :us-label "Incl. added sugars" :unit "g"
                  :off (("added-sugars" . 1)) :usda (("539" . 1)))
    (protein :label "Protein" :unit "g" :off (("proteins" . 1)) :usda (("203" . 1)))
    (vitamin_d :label "Vitamin D" :unit "μg" :off (("vitamin-d" . 1e6)) :usda (("328" . 1)))
    (calcium :label "Calcium" :unit "mg" :decimals 0 :off (("calcium" . 1000))
             :usda (("301" . 1)))
    (iron :label "Iron" :unit "mg" :off (("iron" . 1000)) :usda (("303" . 1)))
    (potassium :label "Potassium" :unit "mg" :decimals 0 :off (("potassium" . 1000))
               :usda (("306" . 1)))
    ;; Further fats and carbohydrates, and salt.
    (monofat :label "Monounsaturated fat" :eu-label "of which monounsaturates" :unit "g"
             :off (("monounsaturated-fat" . 1)) :usda (("645" . 1)))
    (polyfat :label "Polyunsaturated fat" :eu-label "of which polyunsaturates" :unit "g"
             :off (("polyunsaturated-fat" . 1)) :usda (("646" . 1)))
    (omega3 :label "Omega-3 fat" :unit "g" :off (("omega-3-fat" . 1)))
    (omega6 :label "Omega-6 fat" :unit "g" :off (("omega-6-fat" . 1)))
    (starch :label "Starch" :eu-label "of which starch" :unit "g" :off (("starch" . 1))
            :usda (("209" . 1)))
    (polyols :label "Polyols" :eu-label "of which polyols" :unit "g" :off (("polyols" . 1)))
    (salt :label "Salt" :unit "g" :decimals 2 :off (("salt" . 1) ("sodium" . 2.5))
          :usda (("307" . 2.5)))
    ;; Vitamins.
    (vitamin_a :label "Vitamin A" :unit "μg" :off (("vitamin-a" . 1e6)) :usda (("320" . 1)))
    (vitamin_c :label "Vitamin C" :unit "mg" :off (("vitamin-c" . 1000)) :usda (("401" . 1)))
    (vitamin_e :label "Vitamin E" :unit "mg" :off (("vitamin-e" . 1000)) :usda (("323" . 1)))
    (vitamin_k :label "Vitamin K" :unit "μg" :off (("vitamin-k" . 1e6)) :usda (("430" . 1)))
    (thiamin :label "Thiamin" :unit "mg" :off (("vitamin-b1" . 1000)) :usda (("404" . 1)))
    (riboflavin :label "Riboflavin" :unit "mg" :off (("vitamin-b2" . 1000))
                :usda (("405" . 1)))
    (niacin :label "Niacin" :unit "mg" :off (("vitamin-pp" . 1000)) :usda (("406" . 1)))
    (pantothenic :label "Pantothenic acid" :unit "mg" :off (("pantothenic-acid" . 1000))
                 :usda (("410" . 1)))
    (vitamin_b6 :label "Vitamin B6" :unit "mg" :off (("vitamin-b6" . 1000))
                :usda (("415" . 1)))
    (biotin :label "Biotin" :unit "μg" :off (("biotin" . 1e6)) :usda (("416" . 1)))
    (folate :label "Folate" :unit "μg" :off (("vitamin-b9" . 1e6) ("folates" . 1e6))
            :usda (("435" . 1) ("417" . 1)))
    (vitamin_b12 :label "Vitamin B12" :unit "μg" :off (("vitamin-b12" . 1e6))
                 :usda (("418" . 1)))
    (choline :label "Choline" :unit "mg" :decimals 0 :off (("choline" . 1000))
             :usda (("421" . 1)))
    ;; Minerals.
    (phosphorus :label "Phosphorus" :unit "mg" :decimals 0 :off (("phosphorus" . 1000))
                :usda (("305" . 1)))
    (magnesium :label "Magnesium" :unit "mg" :decimals 0 :off (("magnesium" . 1000))
               :usda (("304" . 1)))
    (zinc :label "Zinc" :unit "mg" :off (("zinc" . 1000)) :usda (("309" . 1)))
    (copper :label "Copper" :unit "mg" :off (("copper" . 1000)) :usda (("312" . 1)))
    (manganese :label "Manganese" :unit "mg" :off (("manganese" . 1000)) :usda (("315" . 1)))
    (selenium :label "Selenium" :unit "μg" :off (("selenium" . 1e6)) :usda (("317" . 1)))
    (iodine :label "Iodine" :unit "μg" :off (("iodine" . 1e6)))
    (chloride :label "Chloride" :unit "mg" :decimals 0 :off (("chloride" . 1000)))
    (chromium :label "Chromium" :unit "μg" :off (("chromium" . 1e6)))
    (molybdenum :label "Molybdenum" :unit "μg" :off (("molybdenum" . 1e6)))
    (fluoride :label "Fluoride" :unit "mg" :off (("fluoride" . 1000)) :usda (("313" . 1)))
    ;; Others.
    (caffeine :label "Caffeine" :unit "mg" :decimals 0 :off (("caffeine" . 1000))
              :usda (("262" . 1)))
    (alcohol :label "Alcohol" :unit "g" :off (("alcohol" . 0.789)) :usda (("221" . 1))))
  "Nutrients tracked, as (COLUMN . PLIST) pairs.
They are in the order a United States label lists them, and then by
kind.

COLUMN names the nutrient's column in foods, recipes, recipe items, and
intake.  PLIST gives its `:label' and `:unit', and the `:decimals' its
columns show when they are not those of the unit.  Each unit is the
one labels give the nutrient in, micrograms written μg.  `:us-label' and
`:eu-label' name it as a label of the United States, or of the
European Union, does, where that differs from `:label'.  `:off' names
the Open Food Facts nutrients it is read from, as (NAME . FACTOR)
pairs: the first the product has, per 100 g, times FACTOR, since Open
Food Facts gives grams, kilojoules, and percent alcohol by volume.
`:off-us' stands in for `:off' under the `us' standard.  `:usda'
names the nutrients of FoodData Central it is read from, by their
numbers, as (NUMBER . FACTOR) pairs: the first the food has, per
100 g, in the nutrient's unit, times FACTOR.

`cibus-database-create' makes a column for each; one added later is
added to the schema file by hand, as any column is."
  :type '(alist :key-type symbol :value-type plist))

(defcustom cibus-shown-nutrients nil
  "Nutrients shown from day to day, in the order in which they are shown.
Each is a column of `cibus-nutrients'.  The daily buffer shows these
nutrients, and every nutrient on request; the views that
`cibus-database-create' writes show these columns and hide the others.
Nil means energy, protein, carbohydrate, fat, fiber, and sodium, or
salt under the `eu' standard."
  :type '(repeat symbol))

(defcustom cibus-default-amount '(100 . "g")
  "Quantity in which a food never logged before is offered, as (AMOUNT . UNIT).
UNIT is \"g\" or \"serving\".  A food without a serving size is offered
in 100 g whatever this says.  A food logged before is offered in the
quantity last logged."
  :type '(cons number (choice (const "g") (const "serving"))))

(defcustom cibus-meal-by-hour nil
  "Non-nil means food is logged at the meal of the hour, without asking.
Nil, the default, asks for the meal of each food logged, offering the
meal of the hour, since food is often logged after it is eaten; foods
scanned one after another have their meal asked for once, after the
last.  The meals of the hours are those of `cibus-meals'."
  :type '(choice (const :tag "Ask" nil) (const :tag "By the hour" t)))

(defcustom cibus-ask-amount 'always
  "When the quantity of a food logged by name or by barcode is asked for.
`always': the quantity is always asked for, the quantity last logged,
or `cibus-default-amount' for a food never logged before, being
offered.  `new-and-recipes': only for a food never logged before and
for a recipe, whose portions vary from day to day; any other food is
logged in the quantity last logged.  `never': each food is logged in
the quantity last logged, or in `cibus-default-amount'.

A quantity typed before a barcode is logged whatever this says, and a
prefix argument asks for the quantity whatever this says.  A food
found by a search, or entered from its label, always has its quantity
asked for."
  :type '(choice (const :tag "Never: as last time" never)
                 (const :tag "Foods not logged before, and recipes" new-and-recipes)
                 (const :tag "Always" always)))

(defcustom cibus-meals
  '((4 . "breakfast") (11 . "lunch") (15 . "snack(s)") (17 . "dinner") (21 . "snack(s)"))
  "Meals by the hour at which each begins, as (HOUR . MEAL) pairs, earliest first.
The meal of an hour is that of the latest pair whose HOUR is not
after it; the last meal extends past midnight to the first.  Each MEAL
is a meal choice of the intake table, or a word with which one begins,
as \"snack\" for \"snack(s)\"."
  :type '(alist :key-type integer :value-type string))

(defcustom cibus-track-weight t
  "Non-nil means the daily buffer records body weight, entered with W.
The weight of the day is shown above its entries, with the change
since the last weight before it."
  :type 'boolean)

(defcustom cibus-weight-unit nil
  "Unit in which body weight is shown, and in which a bare number is read.
\"lb\" or \"kg\"; nil means that of `cibus-label-standard', pounds under
`us' and kilograms under `eu'.  Either unit may be written after a
number, as 180 lb or 81.6 kg.  Weights are stored in kilograms."
  :type '(choice (const :tag "As the label standard" nil)
                 (const :tag "Pounds" "lb")
                 (const :tag "Kilograms" "kg")))

(defcustom cibus-check-barcodes t
  "Non-nil means a barcode must end in its correct check digit to be used.
A barcode mistyped, or misread by a scanner, is then refused at once
rather than finding another product or none."
  :type 'boolean)

(defcustom cibus-confirm-new-foods nil
  "Non-nil means asking before adding a food that Open Food Facts describes.
Nil adds the food, and logs it, as soon as its barcode is scanned."
  :type 'boolean)

(defcustom cibus-target-margin 0.1
  "Fraction of a goal within which the goal counts as reached.
A target is met within this fraction of it on either side, and a
maximum is shown as near within this fraction of it below."
  :type 'number)

(defcustom cibus-off-url "https://world.openfoodfacts.org/api/v2/product/%s?fields=%s"
  "Address of a product of Open Food Facts.
The first `%s' is replaced by the barcode, and the second by the
fields requested."
  :type 'string)

(defcustom cibus-off-user-agent nil
  "User agent by which Cibus identifies itself to Open Food Facts.
Open Food Facts asks every client for a user agent of the form
NAME/VERSION (CONTACT), where CONTACT is an address at which the
person running it can be reached, as \"cibus/0.2.0 (me@example.org)\".
Nil means Cibus's name and version, and Emacs's."
  :type '(choice (const :tag "Name and version" nil) string))

(defcustom cibus-off-timeout 10
  "Seconds to wait for Open Food Facts to answer about a barcode."
  :type 'integer)

(defcustom cibus-off-search-url
  (concat "https://world.openfoodfacts.org/cgi/search.pl?search_terms=%s"
          "&search_simple=1&action=process&json=1&page_size=%d&fields=%s")
  "Address of a search of Open Food Facts.
The first `%s' is replaced by the words searched for, `%d' by the
number of products requested, and the second `%s' by the fields
requested."
  :type 'string)

(defcustom cibus-usda-api-key "DEMO_KEY"
  "Key with which FoodData Central, the USDA's food database, is queried.
DEMO_KEY requires no registration and allows 30 searches an hour and
50 a day from one address.  A key of one's own, free from
https://fdc.nal.usda.gov/api-key-signup, allows 1,000 an hour."
  :type 'string)

(defcustom cibus-usda-url "https://api.nal.usda.gov/fdc/v1/foods/search?api_key=%s"
  "Address of a search of FoodData Central; `%s' is replaced by the key.
The key is that of `cibus-usda-api-key'."
  :type 'string)

(defcustom cibus-usda-data-types '("Foundation" "SR Legacy")
  "Data types of FoodData Central that a search covers.
\"Foundation\" and \"SR Legacy\" describe generic foods per 100 g:
produce, meat, fish, grains, nuts, and dairy, raw and cooked.
\"Survey (FNDDS)\" adds dishes as eaten in the United States, and
\"Branded\" adds packaged products, which Open Food Facts also has."
  :type '(repeat (choice (const "Foundation") (const "SR Legacy")
                         (const "Survey (FNDDS)") (const "Branded"))))

(defcustom cibus-search-sources '(off usda)
  "Sources that `cibus-search' queries, in the order in which results are listed.
`off' is Open Food Facts, a database of packaged products by their
labels, and `usda' is FoodData Central, a database of generic foods,
as `cibus-usda-data-types' specifies.  A food found is added with its
source recorded."
  :type '(repeat (choice (const :tag "Open Food Facts" off)
                         (const :tag "USDA FoodData Central" usda))))

(defcustom cibus-search-results 20
  "Number of foods a search requests from each source."
  :type 'integer)

(defcustom cibus-search-timeout 30
  "Seconds to wait for a source to answer a search."
  :type 'integer)

(defcustom cibus-recency-days 90
  "Days after which a food last logged counts as cold in completion.
The annotation of a food names when it was last logged, in a color
between `cibus-recent', for today, and `cibus-stale', for this many
days ago or more."
  :type 'integer)

(defface cibus-recent
  '((((class color) (background dark)) :foreground "#ff9248")
    (((class color) (background light)) :foreground "#c4420a")
    (t :weight bold))
  "Face of a food logged today, in the annotations of completion.
Its foreground is the warm end of the range of colors through which
an annotation passes as the food's last entry grows older; see
`cibus-recency-days'."
  :group 'cibus)

(defface cibus-stale
  '((((class color) (background dark)) :foreground "#6c7a8f")
    (((class color) (background light)) :foreground "#8995a6")
    (t :inherit shadow))
  "Face of a food last logged long ago, or never, in the annotations of completion.
Its foreground is the cold end of the range of colors through which an
annotation passes; see `cibus-recency-days'."
  :group 'cibus)

(defface cibus-bar
  '((t :inherit tabularium-highlight-fg-blue))
  "Face of a bar short of its goal."
  :group 'cibus)

(defface cibus-bar-met
  '((t :inherit tabularium-highlight-fg-green))
  "Face of a bar that has met its goal, or is below its maximum."
  :group 'cibus)

(defface cibus-bar-near
  '((t :inherit tabularium-highlight-fg-amber))
  "Face of a bar near its maximum."
  :group 'cibus)

(defface cibus-bar-over
  '((t :inherit tabularium-highlight-fg-red))
  "Face of a bar past its maximum, or well past its target."
  :group 'cibus)

(defface cibus-meal-percentage
  '((t :inherit cibus-bar))
  "Face of a meal's share of the energy goal, as [62%], on the meal's line.
By default it is the color of a bar short of its goal, `cibus-bar'."
  :group 'cibus)

(defface cibus-status-wait
  '((t :inherit warning))
  "Face of [ WAIT ], for a source of foods that has not yet answered."
  :group 'cibus)

(defface cibus-status-ok
  '((t :inherit success))
  "Face of [  OK  ], for a source of foods that answered with results."
  :group 'cibus)

(defface cibus-status-none
  '((t :inherit shadow))
  "Face of [ NONE ], for a source of foods that answered without results."
  :group 'cibus)

(defface cibus-status-fail
  '((t :inherit error))
  "Face of [ FAIL ], for a source of foods that could not be queried."
  :group 'cibus)

;;; * 2 Nutrients

(defconst cibus--us-label-order
  '(kcal fat satfat transfat cholesterol sodium carbs fiber sugars added_sugars
         protein vitamin_d calcium iron potassium)
  "Nutrients in the order a label of the United States lists them.")

(defconst cibus--eu-label-order
  '(kcal fat satfat monofat polyfat carbs sugars polyols starch fiber protein salt)
  "Nutrients in the order a label of the European Union lists them.")

(defun cibus--style-of (value)
  "Return the label VALUE, \"us\" or \"eu\", as a symbol; the standard's for others."
  (pcase value
    ("us" 'us)
    ("eu" 'eu)
    (_ cibus-label-standard)))

(defun cibus--other-style (style)
  "Return the label that is not STYLE."
  (if (eq style 'eu) 'us 'eu))

(defun cibus--style-per (style)
  "Return what a label of STYLE gives its values per."
  (if (eq style 'eu) "100 g" "serving"))

(defun cibus--panel (style)
  "Return the nutrients tracked that a label of STYLE lists, in its order."
  (let ((tracked (mapcar #'car cibus-nutrients)))
    (seq-filter (lambda (n) (memq n tracked))
                (if (eq style 'eu) cibus--eu-label-order cibus--us-label-order))))

(defun cibus--style-order (style)
  "Return every nutrient tracked, those a label of STYLE lists first, in its order."
  (let ((panel (cibus--panel style)))
    (append panel (seq-remove (lambda (n) (memq n panel)) (mapcar #'car cibus-nutrients)))))

(defun cibus--registry ()
  "Return `cibus-nutrients' in the order the label standard lists them."
  (mapcar (lambda (n) (assq n cibus-nutrients)) (cibus--style-order cibus-label-standard)))

(defun cibus--nutrient (column)
  "Return the plist `cibus-nutrients' gives nutrient COLUMN."
  (cdr (assq column cibus-nutrients)))

(defun cibus--label (column)
  "Return the label of nutrient COLUMN."
  (or (plist-get (cibus--nutrient column) :label) (symbol-name column)))

(defun cibus--style-label (column style)
  "Return the name of nutrient COLUMN on a label of STYLE."
  (or (plist-get (cibus--nutrient column) (if (eq style 'eu) :eu-label :us-label))
      (cibus--label column)))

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
  (plist-get (tabularium-get-schema (cibus--table 'foods)) :columns))

(defun cibus--nutrients ()
  "Return the nutrients tracked, as columns, in the order the standard lists them.
Those the foods table has, once it is loaded; every one before."
  (let ((columns (mapcar (lambda (c) (plist-get c :name)) (cibus--food-columns))))
    (delq nil (mapcar (lambda (n)
                        (and (or (null columns) (memq (car n) columns)) (car n)))
                      (cibus--registry)))))

(defun cibus--stored-nutrients ()
  "Return the nutrients kept in a food's row rather than computed, as columns."
  (let ((columns (cibus--food-columns)))
    (seq-remove (lambda (n)
                  (tabularium-column-computed-p
                   (cl-find-if (lambda (c) (eq (plist-get c :name) n)) columns)))
                (cibus--nutrients))))

(defun cibus--shown ()
  "Return the nutrients shown day to day that are tracked, as columns."
  (let ((tracked (cibus--nutrients)))
    (seq-filter (lambda (n) (memq n tracked)) (cibus--shown-columns))))

(defun cibus--nutrient-values (row &optional nutrients)
  "Return the NUTRIENTS of ROW, an alist, as (COLUMN . AMOUNT) pairs.
NUTRIENTS are columns, every one tracked by default.  An empty
nutrient is left out."
  (delq nil (mapcar (lambda (n)
                      (when-let* ((v (cibus--number (alist-get n row))))
                        (cons n v)))
                    (or nutrients (cibus--nutrients)))))

;;; * 3 Tables

;;; ** 3.1 Where They Are

(defun cibus--table (role)
  "Return the internal name of the table playing ROLE."
  (or (alist-get role cibus-tables)
      (error "No table plays the role `%s' in `cibus-tables'" role)))

(defun cibus--check-tabularium ()
  "Signal unless Tabularium computes what the nutrition schema asks of it.
Its formulas read computed columns and aggregate them with `children'."
  (unless (tabularium-compute-operator-p 'sum-expr)
    (user-error "Cibus needs Tabularium 0.8.0 or later")))

(defun cibus--database ()
  "Return the file of `cibus-database', expanded."
  (expand-file-name cibus-database))

(defun cibus--same-file-p (a b)
  "Return non-nil when A and B name the same file."
  (and a b (or (string= a b) (file-equal-p a b))))

(defun cibus--of-database-p (name)
  "Return non-nil when table NAME is loaded, and from `cibus-database'."
  (and (tabularium-get-schema name)
       (cibus--same-file-p (tabularium-schema-database name) (cibus--database))))

(defun cibus--tables-loaded-p ()
  "Return non-nil when the tables of `cibus-tables' are those of `cibus-database'."
  (cl-every (lambda (cell) (cibus--of-database-p (cdr cell))) cibus-tables))

(defun cibus--other-databases ()
  "Return the other databases that the names of `cibus-tables' are loaded from."
  (let ((db (cibus--database)))
    (delete-dups
     (delq nil (mapcar (lambda (cell)
                         (when (tabularium-get-schema (cdr cell))
                           (let ((other (tabularium-schema-database (cdr cell))))
                             (unless (cibus--same-file-p other db)
                               other))))
                       cibus-tables)))))

(defun cibus--ensure-loaded ()
  "Make the tables of `cibus-database' those the names of `cibus-tables' stand for.
A table is known by its name across every database loaded, so that a
database naming its tables as `cibus-tables' does, as one made to try
Cibus out does, takes the names when it is loaded.  Such a database
is closed, and the schema file of `cibus-database' read again."
  (cibus--check-tabularium)
  (unless (cibus--tables-loaded-p)
    (let* ((db (cibus--database))
           (file (tabularium-schema-file db)))
      (unless (file-exists-p file)
        (user-error "No database at %s (see `cibus-database-create')"
                    (abbreviate-file-name db)))
      (dolist (other (cibus--other-databases))
        (tabularium-close-database other)
        (message "Closed %s, whose tables share Cibus's names" (abbreviate-file-name other)))
      (condition-case err
          (tabularium-load-schema-file file)
        (tabularium-schema-error
         (user-error "Unreadable schema of %s: %s"
                     (abbreviate-file-name db) (nth 2 err))))
      (unless (cibus--tables-loaded-p)
        (user-error "No table %2$s in the schema of %1$s"
                    (abbreviate-file-name db)
                    (mapconcat (lambda (cell) (format-message "`%s'" (cdr cell)))
                               (seq-remove (lambda (cell) (cibus--of-database-p (cdr cell)))
                                           cibus-tables)
                               ", "))))))

(defmacro cibus--with-table (role &rest body)
  "Run BODY with the table playing ROLE as the table worked on.
As `tabularium-call-with-table' runs it: the table open elsewhere, and the
connection held before, are left as they were."
  (declare (indent 1) (debug t))
  `(progn
     (cibus--ensure-loaded)
     (tabularium-call-with-table (cibus--table ,role)
                                 (lambda () ,@body))))

(defun cibus--role-of (table)
  "Return the role of TABLE, an internal name, or nil.
Nil for a table of another database than `cibus-database', whatever
it is called."
  (let ((role (car (rassoc table cibus-tables))))
    (and role (cibus--of-database-p table) role)))

(defun cibus--open (role &optional create)
  "Make the table playing ROLE the open one, as stepping to it does.
A table of the same database is stepped to without asking; one of
another is opened as `tabularium-open' opens it.  With CREATE, a
database whose file does not exist yet is created without asking."
  (cibus--ensure-loaded)
  (tabularium-open-table (cibus--table role) create))

;;; ** 3.2 Reading

(defun cibus--query (role sql &rest params)
  "Return the result of SQL with PARAMS, with the table playing ROLE open."
  (cibus--with-table role
    (tabularium-db-query (tabularium-connection) sql params)))

(defun cibus--sql-table (role)
  "Return the SQL name of the table playing ROLE, for hand-written queries."
  (cibus--ensure-loaded)
  (tabularium-schema-table (cibus--table role)))

(defun cibus--key (role)
  "Return the name of the key column of the table playing ROLE, as a string."
  (cibus--ensure-loaded)
  (symbol-name (tabularium-schema-key (cibus--table role))))

(defun cibus--select (role names where &rest params)
  "Return columns NAMES of the rows of the table playing ROLE matching WHERE.
NAMES nil means every column, the computed ones included; a name the
table lacks is passed over.  PARAMS fill the placeholders of WHERE.
Each row is an alist, in the order of the table's key."
  (cibus--ensure-loaded)
  (let ((schema (cibus--table role)))
    (tabularium-select-rows
     schema
     :columns (seq-filter (lambda (n) (tabularium-schema-column n schema)) names)
     :where where
     :params params)))

(defun cibus--rows (role where &rest params)
  "Return the rows of the table playing ROLE matching WHERE with PARAMS.
Each is an alist over every column, the computed ones included, in the
order of the table's key."
  (apply #'cibus--select role nil where params))

(defun cibus--row (role id)
  "Return row ID of the table playing ROLE, computed columns included, or nil."
  (car (cibus--rows role (format "%s = ?" (cibus--key role)) id)))

;;; ** 3.3 Writing

(defun cibus--ensure-writable (role what)
  "Signal unless rows may be written to the table playing ROLE.
WHAT names, for the message, what is refused."
  (cibus--ensure-loaded)
  (tabularium-ensure-writable (cibus--table role) what))

(defun cibus--terse (function)
  "Call FUNCTION, reporting a value that a table refuses in a few words.
Tabularium explains a refused value at length, as a form needs; Cibus,
whose values are asked for one at a time, names the column and the
value, as \"Invalid unit: cup\", or the column left empty."
  (condition-case err
      (funcall function)
    (tabularium-invalid-value
     (let* ((table (tabularium-error-get err :table))
            (name (tabularium-error-get err :column))
            (value (tabularium-error-get err :value))
            (column (and table name (symbolp name)
                         (tabularium-schema-column name table)))
            (label (and column (downcase (or (plist-get column :label)
                                             (symbol-name name))))))
       (cond ((not label) (user-error "Invalid input"))
             ((eq (tabularium-error-condition err) 'tabularium-missing-value)
              (user-error "No %s given" label))
             ((cibus--blank-p value) (user-error "Invalid %s" label))
             (t (user-error "Invalid %s: %s" label value)))))))

(defun cibus--insert (role values)
  "Add VALUES, an alist, as a row of the table playing ROLE.
Recorded for undo in that table, as a row entered there is.  A food's
serving in grams is worked out.  Return the new row's key."
  (cibus--ensure-loaded)
  (prog1 (cibus--terse (lambda () (tabularium-insert-row (cibus--table role) values)))
    (when (eq role 'foods)
      (cibus--sync-servings))))

(defun cibus--update (role id values)
  "Set the columns VALUES names in row ID of the table playing ROLE.
They are written as a form writes them, an empty foreign key as NULL, and
recorded for undo in that table as one change.  A food's serving in
grams is worked out again.  Return the number of columns changed."
  (cibus--ensure-loaded)
  (prog1 (cibus--terse (lambda () (tabularium-update-row (cibus--table role) id values)))
    (when (eq role 'foods)
      (cibus--sync-servings))))

(defvar cibus--deferring nil
  "Non-nil while a command's questions are not all answered.
The Cibus buffers are then drawn once, as it ends, rather than as each
change is made, so that their bars move last; `pending' once a change
has asked for them to be drawn.")

(defun cibus--refresh ()
  "Bring the views of the nutrition tables, and the Cibus buffers, up to date.
While `cibus--deferring', only once the command deferring it is done."
  (if cibus--deferring
      (setq cibus--deferring 'pending)
    (let ((tables (tabularium-database-tables (cibus--database))))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (with-demoted-errors "Cibus could not refresh a buffer: %S"
            (cond
             ((derived-mode-p 'tabularium-view-mode)
              (when (member (tabularium-current-table) tables)
                (revert-buffer)))
             ((cibus--buffer-p)
              (cibus--redraw)))))))))

(defun cibus--call-deferring (function)
  "Call FUNCTION, drawing the Cibus buffers once, after it, if it changed them.
However FUNCTION ends; a call within another draws them after that."
  (if cibus--deferring
      (funcall function)
    (let ((cibus--deferring t))
      (unwind-protect
          (funcall function)
        (let ((pending (eq cibus--deferring 'pending)))
          (setq cibus--deferring nil)
          (when pending
            (cibus--refresh)))))))

;;; ** 3.4 Numbers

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

(defun cibus--amount (value unit &optional fine)
  "Return VALUE in UNIT as text, its thousands set off by commas.
Kilocalories are whole.  Anything else is to two places under one,
without the zeros that end them; to a tenth under ten, or with FINE
under a hundred; and whole above."
  (cibus--group-digits
   (cond ((equal unit "kcal") (format "%.0f" value))
         ((< (abs value) 1)
          (replace-regexp-in-string "\\.?0+\\'" "" (format "%.2f" value)))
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

(provide 'cibus-core)

;;; cibus-core.el ends here
