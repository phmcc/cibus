;;; cibus-source.el --- Online sources of foods for Cibus  -*- lexical-binding: t; -*-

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

;; Open Food Facts, from which a product is read by its barcode, and
;; FoodData Central, which is searched together with Open Food Facts
;; for a food named in words.
;;
;; Part of Cibus, and loaded by `cibus'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cibus-core)

;; Of the libraries that this file requires where it first needs them.
(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-user-agent)
(defvar url-request-method)
(defvar url-request-data)
(defvar url-request-extra-headers)
(defvar json-object-type)
(defvar json-key-type)
(defvar json-array-type)
(defvar json-null)
(defvar json-false)
(declare-function json-read-from-string "json" (string))
(declare-function json-encode "json" (object))
(declare-function url-hexify-string "url-util" (string &optional allowed-chars))

;; Defined in modules that load after this one.
(declare-function cibus--barcode-forms "cibus-food")
(declare-function cibus--barcode-p "cibus-food")

;;; * 1 Sources of Foods

;;; ** 1.1 Open Food Facts

(defconst cibus--off-fields
  (concat "product_name,product_name_en,generic_name,brands,quantity,"
          "serving_size,serving_quantity,serving_quantity_unit,nutriments,nutrition")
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

(defun cibus--json-write (object)
  "Return OBJECT, of alists keyed by symbols and of vectors, as JSON in UTF-8."
  (let ((text (if (and (fboundp 'json-serialize)
                       (or (not (fboundp 'json-available-p)) (json-available-p)))
                  (json-serialize object)
                (require 'json)
                (json-encode object))))
    (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)))

(defun cibus--request (url timeout &optional data)
  "Ask URL for JSON, waiting TIMEOUT seconds for it.
DATA, as `cibus--json-write' takes it, is posted when given.  Return
\(STATUS . JSON), the HTTP status and the parsed answer.  Signals when
no answer comes."
  (require 'url)
  (let* ((url-user-agent (cibus--user-agent))
         (url-request-method (if data "POST" "GET"))
         (url-request-extra-headers (and data '(("Content-Type" . "application/json"))))
         (url-request-data (and data (cibus--json-write data)))
         (buffer (url-retrieve-synchronously url t t timeout)))
    (unless buffer
      (error "No answer"))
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

(defun cibus--off-request (barcode)
  "Ask Open Food Facts for the product BARCODE.
Return (STATUS . JSON), the HTTP status and the parsed answer.  Signals
when no answer comes."
  (cibus--request (format cibus-off-url (url-hexify-string barcode) cibus--off-fields)
                  cibus-off-timeout))

(defun cibus--off-codes (barcode)
  "Return the barcodes to ask Open Food Facts for BARCODE by, in turn.
Each form BARCODE is kept in, and each padded with zeros to thirteen
digits, the form Open Food Facts keeps a UPC in."
  (delete-dups
   (cl-loop for code in (cibus--barcode-forms barcode)
            append (list code
                         (if (< (length code) 13)
                             (concat (make-string (- 13 (length code)) ?0) code)
                           code)))))

(defun cibus--off-lookup (barcode)
  "Ask Open Food Facts about BARCODE; return a product, `none', or a failure.
A failure is (failed . MESSAGE).  Where Open Food Facts stands is shown
as it is asked."
  (cibus--status-show '(("Open Food Facts" wait nil)))
  (let ((answer (condition-case err
                    (or (cibus-off-product barcode) 'none)
                  (error (cons 'failed (error-message-string err))))))
    (cibus--status-show (list (list "Open Food Facts"
                                    (cond ((eq answer 'none) 'none)
                                          ((eq (car-safe answer) 'failed) 'fail)
                                          (t 'ok))
                                    (and (eq (car-safe answer) 'failed) (cdr answer)))))
    answer))

(defun cibus-off-product (barcode)
  "Return the Open Food Facts product with BARCODE, as an alist, or nil.
Nil means that Open Food Facts has no such product.  A barcode of
fewer than thirteen digits, such as a UPC, is also tried padded with
leading zeros, the form in which Open Food Facts stores it, and a
UPC-E is also tried as the UPC-A it abbreviates.  An error is
signaled when Open Food Facts cannot be reached or answers with an
error."
  (let ((codes (cibus--off-codes barcode))
        (product nil))
    (while (and codes (not product))
      (pcase-let ((`(,status . ,json) (cibus--off-request (pop codes))))
        (pcase status
          (200 (setq product (alist-get 'product json)))
          (404 nil)
          (_ (error "HTTP %s" (or status "error"))))))
    product))

(defun cibus--off-aggregated (product)
  "Return the nutrients PRODUCT gives per 100 g or 100 mL, in the newer form.
That is the aggregated set of its `nutrition', or nil when it has none
per 100 g or 100 mL."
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
  "Return non-nil when PRODUCT is a drink, measured per 100 mL."
  (let ((per (alist-get 'per (alist-get 'aggregated_set (alist-get 'nutrition product))))
        (quantity (alist-get 'quantity product)))
    (or (equal per "100ml")
        (and (stringp quantity)
             (string-match-p "[0-9] *\\(?:ml\\|cl\\|dl\\|l\\|fl\\.? *oz\\)\\b"
                             (downcase quantity))))))

(defun cibus--off-name (product)
  "Return the name of PRODUCT, or nil when it has none."
  (when-let* ((name (seq-find (lambda (s) (and (stringp s) (not (string-blank-p s))))
                              (list (alist-get 'product_name product)
                                    (alist-get 'product_name_en product)
                                    (alist-get 'generic_name product)))))
    (string-trim name)))

(defun cibus-off-food (product barcode &optional nutrients)
  "Return the food that Open Food Facts PRODUCT describes, as row values.
The values form an alist over the columns of the foods table.  BARCODE
is the barcode of the product, and NUTRIENTS are the nutrient columns
to fill, by default every nutrient a food stores.  The nutrients are
given per 100 g, or per 100 mL for a drink.  The serving is that of
the product, in grams or milliliters, taken from its serving quantity
or else from its serving size, such as \"250 ml\".  A nutrient the
product does not give is omitted rather than recorded as zero."
  (let* ((brands (alist-get 'brands product))
         (brand (and (stringp brands)
                     (string-trim (car (split-string brands ",")))))
         (size (alist-get 'serving_size product))
         (written (and (stringp size)
                       (let ((case-fold-search t))
                         (string-match "\\([0-9]+\\(?:[.,][0-9]+\\)?\\) *\\(g\\|ml\\)\\b" size))
                       (cons (string-to-number (subst-char-in-string ?, ?. (match-string 1 size)))
                             (downcase (match-string 2 size)))))
         (quantity (or (cibus--number (alist-get 'serving_quantity product)) (car written)))
         (ml (equal (downcase (or (alist-get 'serving_quantity_unit product)
                                  (and (not (cibus--number (alist-get 'serving_quantity product)))
                                       (cdr written))
                                  ""))
                    "ml")))
    (append
     (list (cons 'barcode barcode)
           (cons 'name (or (cibus--off-name product) (format "Product %s" barcode)))
           (cons 'brand (or brand ""))
           (cons 'source "off")
           (cons 'label (symbol-name cibus-label-standard))
           (cons 'per (if (cibus--off-per-ml-p product) "100 mL" "100 g"))
           (cons 'serving_unit (if ml "mL" "g"))
           (cons 'serving_quantity (if (and quantity (> quantity 0)) (cibus--round quantity) "")))
     (delq nil (mapcar (lambda (column)
                         (when-let* ((value (cibus--off-nutrient
                                             product (cibus--off-sources column))))
                           (cons column (cibus--round value))))
                       (or nutrients (cibus--stored-nutrients)))))))

(defun cibus-off-search (words)
  "Return the products of Open Food Facts that match WORDS, as alists.
At most `cibus-search-results' products are returned, the most
frequently scanned first.  Open Food Facts matches whole words of a
product's name, brand, and categories.  An error is signaled when Open
Food Facts cannot be reached or answers with an error."
  (require 'url-util)
  (pcase-let ((`(,status . ,json)
               (cibus--request (format cibus-off-search-url (url-hexify-string words)
                                       cibus-search-results
                                       (concat "code," cibus--off-fields))
                               cibus-search-timeout)))
    (pcase status
      (200 (append (alist-get 'products json) nil))
      ((or 429 503) (error "Rate limited"))
      (_ (error "HTTP %s" (or status "error"))))))

;;; ** 1.2 FoodData Central

(defun cibus--unit-factor (from to)
  "Return what an amount in unit FROM is multiplied by to be in unit TO, or nil.
Nil when the one cannot be had from the other.  Units of mass and of
energy, written as FoodData Central writes them or as Cibus does."
  (let* ((norm (lambda (unit)
                 (pcase (downcase (or unit ""))
                   ((or "ug" "µg" "μg" "mcg") "μg")
                   (u u))))
         (from (funcall norm from))
         (to (funcall norm to))
         (mass '(("g" . 1e6) ("mg" . 1e3) ("μg" . 1.0)))
         (energy '(("kcal" . 1.0) ("kj" . 0.2390057))))
    (cond ((equal from to) 1)
          ((and (assoc from mass) (assoc to mass))
           (/ (cdr (assoc from mass)) (cdr (assoc to mass))))
          ((and (assoc from energy) (assoc to energy))
           (/ (cdr (assoc from energy)) (cdr (assoc to energy)))))))

(defun cibus--usda-nutrient (food sources unit)
  "Return the amount of a nutrient in FoodData Central FOOD, per 100 g in UNIT.
SOURCES are (NUMBER . FACTOR) pairs, as `cibus-nutrients' gives them:
the first FOOD has is taken.  Nil when FOOD has none of them."
  (let ((nutrients (append (alist-get 'foodNutrients food) nil)))
    (cl-some
     (lambda (source)
       (cl-some (lambda (n)
                  (let* ((inner (alist-get 'nutrient n))
                         (number (or (alist-get 'nutrientNumber n) (alist-get 'number n)
                                     (alist-get 'number inner)))
                         (value (cibus--number (or (alist-get 'value n) (alist-get 'amount n))))
                         (factor (and value
                                      (equal (format "%s" number) (car source))
                                      (cibus--unit-factor (or (alist-get 'unitName n)
                                                              (alist-get 'unitName inner))
                                                          unit))))
                    (and factor (* value factor (cdr source)))))
                nutrients))
     sources)))

(defun cibus--usda-name (food)
  "Return the name of FoodData Central FOOD, its description.
One written in capitals, as a branded product's is, is capitalized."
  (let ((name (string-trim (or (alist-get 'description food) ""))))
    (cond ((string-empty-p name) (format "Food %s" (alist-get 'fdcId food)))
          ((and (string-match-p "[[:alpha:]]" name) (equal name (upcase name)))
           (capitalize (downcase name)))
          (t name))))

(defun cibus-usda-search (words)
  "Return the foods of FoodData Central that match WORDS, as alists.
At most `cibus-search-results' foods of `cibus-usda-data-types' are
returned, the best match first.  An error is signaled when FoodData
Central cannot be reached, refuses the key `cibus-usda-api-key', or
answers with an error."
  (require 'url-util)
  (pcase-let ((`(,status . ,json)
               (cibus--request (format cibus-usda-url (url-hexify-string cibus-usda-api-key))
                               cibus-search-timeout
                               `((query . ,words)
                                 (dataType . ,(vconcat cibus-usda-data-types))
                                 (pageSize . ,cibus-search-results)))))
    (cond
     ((eql status 200) (append (alist-get 'foods json) nil))
     ((or (eql status 429)
          (equal (alist-get 'code (alist-get 'error json)) "OVER_RATE_LIMIT"))
      (error "Rate limited"))
     ((eql status 403) (error "Key refused"))
     (t (error "HTTP %s" (or status "error"))))))

(defun cibus-usda-food (food &optional nutrients)
  "Return the food that FoodData Central FOOD describes, as row values.
The values form an alist over the columns of the foods table, and
NUTRIENTS are the nutrient columns to fill, by default every nutrient
a food stores.  The nutrients are given per 100 g, as FoodData Central
gives them, and counted as a label of the United States counts them:
carbohydrate by difference, fiber included.  A branded product also
has its barcode, its brand, and its serving.  A nutrient the food does
not give is omitted rather than recorded as zero."
  (let* ((brand (seq-find (lambda (s) (and (stringp s) (not (string-blank-p s))))
                          (list (alist-get 'brandName food) (alist-get 'brandOwner food))))
         (gtin (alist-get 'gtinUpc food))
         (unit (downcase (or (alist-get 'servingSizeUnit food) "")))
         (liquid (member unit '("ml" "mlt")))
         (size (and (or liquid (member unit '("g" "grm")))
                    (cibus--number (alist-get 'servingSize food))))
         (type (alist-get 'dataType food)))
    (append
     (list (cons 'barcode (if (cibus--barcode-p gtin) (string-trim gtin) ""))
           (cons 'name (cibus--usda-name food))
           (cons 'brand (if brand (string-trim brand) ""))
           (cons 'source "usda")
           (cons 'label "us")
           (cons 'per (if liquid "100 mL" "100 g"))
           (cons 'serving_unit (if liquid "mL" "g"))
           (cons 'serving_quantity (if (and size (> size 0)) (cibus--round size) ""))
           (cons 'notes (format "FoodData Central #%s%s" (alist-get 'fdcId food)
                                (if type (format ", %s" type) ""))))
     (delq nil (mapcar (lambda (column)
                         (when-let* ((value (cibus--usda-nutrient
                                             food (plist-get (cibus--nutrient column) :usda)
                                             (cibus--unit column))))
                           (cons column (cibus--round value))))
                       (or nutrients (cibus--stored-nutrients)))))))

;;; ** 1.3 Searching

(defun cibus--source-name (source)
  "Return the name of SOURCE, as `cibus-search-sources' gives it."
  (pcase source
    ('off "Open Food Facts")
    ('usda "FoodData Central")
    (_ (format "%s" source))))

(defun cibus--sources-text ()
  "Return the names of `cibus-search-sources', for a prompt."
  (let ((names (mapcar #'cibus--source-name cibus-search-sources)))
    (if (cdr names)
        (concat (string-join (butlast names) ", ") " and " (car (last names)))
      (or (car names) "nothing"))))

(defun cibus--status-text (status)
  "Return STATUS, where each source asked stands, as lines to show.
STATUS is a list of (NAME STATE NOTE): STATE `wait', `ok', `none', or
`fail', and NOTE what failed, or nil.  As:

  Open Food Facts:  [ WAIT ]
  FoodData Central: [  OK  ]

The names are as wide as the widest of those of `cibus-search-sources',
so that one source asked alone lines up as it does among the others."
  (let ((width (+ 2 (apply #'max (mapcar #'string-width
                                         (append (mapcar #'car status)
                                                 (mapcar #'cibus--source-name
                                                         cibus-search-sources)))))))
    (mapconcat
     (lambda (s)
       (pcase-let ((`(,name ,state ,note) s))
         (concat (string-pad (concat name ":") width)
                 (pcase state
                   ('wait (propertize "[ WAIT ]" 'face 'cibus-status-wait))
                   ('ok (propertize "[  OK  ]" 'face 'cibus-status-ok))
                   ('none (propertize "[ NONE ]" 'face 'cibus-status-none))
                   (_ (propertize "[ FAIL ]" 'face 'cibus-status-fail)))
                 (if note (concat "  " (truncate-string-to-width note 40 nil nil "…")) ""))))
     status "\n")))

(defun cibus--status-show (status)
  "Show STATUS, where each source asked stands, as `cibus--status-text' writes it."
  (let ((message-log-max nil))
    (message "%s" (cibus--status-text status))))

(defun cibus--search (words)
  "Search `cibus-search-sources' for WORDS.
Where each source stands is shown as it is asked.  Return (FOUND .
FAILURES): FOUND the foods found, each as (SOURCE . ITEM), in the order
of the sources, and FAILURES what kept a source from being searched,
as (SOURCE . MESSAGE) pairs."
  (let* ((found '())
         (failures '())
         (status (mapcar (lambda (source) (list (cibus--source-name source) 'wait nil))
                         cibus-search-sources)))
    (cibus--status-show status)
    (cl-loop
     for source in cibus-search-sources
     for line in status
     do (condition-case err
            (let ((items (pcase source
                           ;; A product without a name cannot be chosen by it.
                           ('off (seq-filter #'cibus--off-name (cibus-off-search words)))
                           ('usda (cibus-usda-search words))
                           (_ (error "No source `%s'" source)))))
              (dolist (item items)
                (push (cons source item) found))
              (setf (nth 1 line) (if items 'ok 'none)))
          (error (push (cons source (error-message-string err)) failures)
                 (setf (nth 1 line) 'fail
                       (nth 2 line) (error-message-string err))))
     (cibus--status-show status))
    (cons (nreverse found) (nreverse failures))))

(defun cibus--found-values (found)
  "Return the foods row values of FOUND, (SOURCE . ITEM), a food a search found."
  (pcase (car found)
    ('off (let ((code (alist-get 'code (cdr found))))
            (cibus-off-food (cdr found) (if (cibus--barcode-p code) (string-trim code) ""))))
    ('usda (cibus-usda-food (cdr found)))))

(provide 'cibus-source)

;;; cibus-source.el ends here
