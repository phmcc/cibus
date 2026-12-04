;;; cibus.el --- Nutrition tracking on Tabularium  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; Author: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Maintainer: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (tabularium "0.8.0"))
;; Keywords: data, tools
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

;; Cibus keeps a food diary in a Tabularium database.  Its name is the
;; Latin word for food.
;;
;; The database holds foods, the intake (one entry for each food
;; eaten), recipes and their ingredients, the vessels in which recipes
;; are weighed, goals, and body weight.  A food stores its nutrients as
;; its label gives them: per serving, per 100 g, or per 100 mL.  Its
;; serving is a weight, a volume, or a count (each, piece, slice); a
;; serving counted may be given a weight or not, and servings of a food
;; given per serving need none to be logged.  Every nutrient of
;; `cibus-nutrients' is a column, and those of `cibus-shown-nutrients'
;; are the ones shown from day to day.
;;
;; The command `cibus-daily' shows a day: the totals of its nutrients
;; against the goals in force, each with a bar, and its entries listed
;; under a line for each meal, which gives the meal's energy and its
;; share of the energy goal, as [62%].  From that buffer:
;;
;; - L logs a food read by name with completion (`cibus-log-food'),
;;   S or a scanned barcode logs foods by barcode (`cibus-scan'), and /
;;   searches Open Food Facts and FoodData Central (`cibus-search').
;;   A product new to the database is added from Open Food Facts, and
;;   one that Open Food Facts lacks may be entered from its label.
;; - N enters a new food from its label (`cibus-new-food'), in a form
;;   laid out as a label of the United States or of the European Union.
;; - R opens or starts a recipe (`cibus-recipe'): a food made of other
;;   foods, recorded per 100 g of its weight.  A recipe weighed whole,
;;   such as a pot of stew, is used up over time, and what remains of
;;   it is shown.
;; - G sets a target, a minimum, or a maximum for a nutrient
;;   (`cibus-set-goal'), and W logs the day's body weight.
;; - RET, M, Q, and + open, move, requantify, and duplicate the entry
;;   at point; x removes it, D also deletes its food when nothing else
;;   uses it, and X deletes its food with every reference to it.  m
;;   marks entries, which these commands then act on together, and on a
;;   meal's line they act on the meal's entries.
;; - [ and ] move by day, { and } by week, t shows today, and ' a date
;;   read from the calendar.
;;
;; Quantities are typed as they are written: 150 g, 6 oz, 1.5 s for
;; servings, 250 mL, 2 tbsp, 2 slices, or 2x for twice the usual
;; quantity.  A volume is converted to grams at the food's density.
;;
;; Setup:
;;
;;   (use-package cibus
;;     :after tabularium
;;     :demand t
;;     :custom (cibus-database "~/cibus/cibus.db")
;;     :config (cibus-mode 1))
;;
;; Then run `cibus-database-create' once.  Open Food Facts asks every
;; client to identify itself; see `cibus-off-user-agent'.  FoodData
;; Central is searched with a demonstration key that allows 30 searches
;; an hour; a free key of one's own belongs in `cibus-usda-api-key'.
;;
;; The package is split into modules, which this file loads together:
;; `cibus-core' (options, nutrients, and access to the tables),
;; `cibus-schema' (the tables and the formulas of their columns),
;; `cibus-source' (Open Food Facts and FoodData Central), `cibus-food',
;; `cibus-intake', `cibus-recipe', `cibus-daily', and `cibus-form' (the
;; forms that `cibus-mode' governs).  This file also holds `cibus-mode'
;; and `cibus-manual'.
;;
;; Cibus requires Tabularium 0.8.0 or later and uses only its public
;; interface, which the Tabularium manual documents under "Extending
;; Tabularium".  The manual, `(info "cibus")' or `cibus-manual',
;; documents the package in full.

;;; Code:

;;; * 0 Prerequisites

;; Each module requires the ones beneath it; loading them here, in the
;; order of the sections they were written in, loads the whole package.
(require 'cibus-core)
(require 'cibus-schema)
(require 'cibus-source)
(require 'cibus-food)
(require 'cibus-intake)
(require 'cibus-recipe)
(require 'cibus-daily)
(require 'cibus-form)

;;; * 1 Mode

;; Undo is named by the key Emacs advertises for it everywhere.
(dolist (command '(cibus-undo cibus-recipe-undo))
  (put command :advertised-binding (kbd "C-/")))
(dolist (command '(cibus-redo cibus-recipe-redo))
  (put command :advertised-binding (kbd "C-?")))

;; The keys the hints name are these maps' own; a key added to one of
;; them later is named after them, as the user's own.
(mapc #'tabularium-record-hint-keymap
      (list cibus-daily-mode-map cibus-recipe-mode-map cibus-food-form-mode-map))

;;;###autoload
(define-minor-mode cibus-mode
  "Toggle Cibus's handling of the forms of the nutrition tables.
When the mode is on, the form of a food is laid out as the label from
which it is entered, headed by its name and serving, with a key to lay
it out as the other label; its density is shown for a food measured
by volume, and a food given per serving requires a serving size.  A
barcode entered in the form of a food fills the form from Open Food
Facts.  A barcode entered as the food of an entry or an ingredient
names that food, adding it first if it is new, and the food supplies
its usual quantity; a quantity in servings of a food without a serving
size is refused.  A new intake form begins at the meal of the hour,
and each foreign key of a form is annotated with the row to which it
refers."
  :global t
  :group 'cibus
  (let ((hook (if cibus-mode #'add-hook #'remove-hook)))
    (funcall hook 'tabularium-form-field-changed-functions #'cibus--field-changed)
    (funcall hook 'tabularium-form-new-hook #'cibus--new-form)
    (funcall hook 'tabularium-form-pre-render-hook #'cibus--form-layout)
    (funcall hook 'tabularium-form-render-hook #'cibus--annotate-fks)
    (funcall hook 'tabularium-form-render-hook #'cibus--form-hints)
    (funcall hook 'tabularium-form-required-field-functions #'cibus--required)
    (funcall hook 'tabularium-form-pre-submit-hook #'cibus--check-serving)
    (funcall hook 'tabularium-form-post-submit-functions #'cibus--form-saved)))

;;; * 2 Manual

;;;###autoload
(defun cibus-manual ()
  "Open the Cibus manual in Info."
  (interactive)
  (info "cibus"))

;;; * 3 Provide

(provide 'cibus)

;;; cibus.el ends here
