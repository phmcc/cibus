;;; cibus-tests.el --- Tests for Cibus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run from the directory holding cibus.el, with Tabularium on the load
;; path:
;;
;;   emacs -Q --batch -L /path/to/tabularium/lisp -L . -l cibus-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Each test works on a database of its own, which
;; `cibus-create-database' makes under the label standard the test
;; binds, `us' unless it says otherwise.  Open Food Facts is not asked:
;; its answers are stood in for.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'url)
(require 'cibus)

(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-user-agent)

(defconst cibus-test--nutella
  "{\"code\":\"3017624010701\",\"product\":{\"product_name\":\"Nutella\",
\"brands\":\"Ferrero, Nutella\",\"quantity\":\"400 g\",\"serving_size\":\"15 g\",
\"serving_quantity\":15,\"nutriments\":{
\"energy-kcal_100g\":539,\"energy-kj_100g\":2252,\"proteins_100g\":6.3,
\"carbohydrates_100g\":57.5,\"sugars_100g\":56.3,\"fat_100g\":30.9,
\"saturated-fat_100g\":10.6,\"fiber_100g\":0,\"salt_100g\":0.107,
\"sodium_100g\":0.0428}},\"status\":1,\"status_verbose\":\"product found\"}"
  "An answer of Open Food Facts, in the form of version 2 of its API.")

(defconst cibus-test--oat-drink
  "{\"code\":\"7394376616037\",\"product\":{\"product_name\":\"Haferdrink Barista\",
\"brands\":\"Oatly\",\"quantity\":\"1 L\",\"serving_size\":\"250 ml\",
\"nutrition\":{\"aggregated_set\":{
\"per\":\"100ml\",\"preparation\":\"as_sold\",\"nutrients\":{
\"energy-kcal\":{\"value\":59,\"unit\":\"kcal\"},\"proteins\":{\"value\":1.1,\"unit\":\"g\"},
\"carbohydrates\":{\"value\":6.6,\"unit\":\"g\"},
\"carbohydrates-total\":{\"value\":7.4,\"unit\":\"g\"},
\"fat\":{\"value\":3,\"unit\":\"g\"},\"sodium\":{\"value\":40,\"unit\":\"mg\"},
\"vitamin-d\":{\"value\":1.1,\"unit\":\"µg\"}}}}},
\"status\":\"success\"}"
  "An answer in the form the nutrition schema of API version 3.5 takes.")

(defmacro cibus-test--with-database (&rest body)
  "Run BODY with Cibus on a database made by `cibus-create-database'.
The database is in a directory of its own, and the variable `db' names
its file."
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "cibus-test" t))
          (db (expand-file-name "nutrition.db" dir))
          (tabularium-registry-file (expand-file-name "registry.eld" dir))
          (tabularium-registry--list nil)
          (tabularium-registry--loaded nil)
          (tabularium-registry--loaded-schemata nil)
          (tabularium-schemata nil)
          (tabularium-table-order nil)
          (tabularium--current-schema-name nil)
          (tabularium--db nil)
          (tabularium--computed-cache (make-hash-table :test 'equal))
          (tabularium--undo-ring (make-hash-table :test 'equal))
          (tabularium--redo-ring (make-hash-table :test 'equal))
          (cibus-database cibus-database)
          (kill-ring nil))
     (unwind-protect
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                   ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
           (cibus-create-database db)
           (cibus-mode 1)
           ,@body)
       (cibus-mode -1)
       (dolist (b (buffer-list))
         (when (with-current-buffer b
                 (derived-mode-p 'tabularium-view-mode 'tabularium-entry-mode
                                 'cibus-summary-mode 'cibus-batch-mode))
           (with-current-buffer b (set-buffer-modified-p nil))
           (let ((kill-buffer-query-functions nil))
             (ignore-errors (kill-buffer b)))))
       (ignore-errors (tabularium-db-close-all-connections))
       (delete-directory dir t))))

(defun cibus-test--response (status body)
  "Return a buffer holding an HTTP answer of STATUS with BODY, as from url."
  (let ((buffer (generate-new-buffer " *cibus-test-http*")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (insert (format "HTTP/1.1 %d Status\r\nContent-Type: application/json\r\n\r\n"
                      status))
      (setq-local url-http-end-of-headers (point-marker))
      (setq-local url-http-response-status status)
      (insert (encode-coding-string body 'utf-8)))
    buffer))

(defmacro cibus-test--with-answers (answers &rest body)
  "Run BODY with Open Food Facts answering from ANSWERS.
ANSWERS is an alist of (BARCODE STATUS BODY); any other barcode is not
found.  The variable `asked' holds the barcodes asked about, and
`agents' the user agents they were asked with."
  (declare (indent 1) (debug t))
  `(let ((asked '()) (agents '()))
     (cl-letf (((symbol-function 'url-retrieve-synchronously)
                (lambda (url &rest _)
                  (string-match "/product/\\([0-9]+\\)" url)
                  (let* ((code (match-string 1 url))
                         (answer (assoc code ,answers)))
                    (push code asked)
                    (push url-user-agent agents)
                    (if answer
                        (cibus-test--response (nth 1 answer) (nth 2 answer))
                      (cibus-test--response 404 "{\"status\":0}"))))))
       ,@body)))

(defun cibus-test--food (name &rest values)
  "Add food NAME with VALUES, a plist of columns, and return its key."
  (cibus--insert 'foods
                 (cons (cons 'name name)
                       (cl-loop for (k v) on values by #'cddr
                                collect (cons (intern (substring (symbol-name k) 1)) v)))))

(defun cibus-test--product (answer)
  "Return the product of ANSWER, a JSON text."
  (alist-get 'product (cibus--json-read answer)))

(defun cibus-test--text (buffer)
  "Return the text of BUFFER, with the blanks that end its lines removed."
  (replace-regexp-in-string " +$" "" (with-current-buffer buffer
                                       (buffer-substring-no-properties
                                        (point-min) (point-max)))))

;;; Open Food Facts

(ert-deftest cibus-test-off-food-version-2 ()
  "A product of API version 2 gives its nutrients per 100 g, and its serving."
  (let ((food (cibus-off-food (cibus-test--product cibus-test--nutella) "3017624010701")))
    (should (equal (alist-get 'name food) "Nutella"))
    (should (equal (alist-get 'brand food) "Ferrero"))
    (should (equal (alist-get 'source food) "off"))
    (should (equal (alist-get 'per food) "100 g"))
    (should (equal (alist-get 'serving food) "15 g"))
    (should (= (alist-get 'serving_g food) 15))
    (should (= (alist-get 'kcal food) 539))
    (should (= (alist-get 'protein food) 6.3))
    (should (= (alist-get 'satfat food) 10.6))
    (should (= (alist-get 'fiber food) 0))
    ;; Sodium in milligrams, as a label of the United States gives it;
    ;; salt is derived from it, so not written.
    (should (= (alist-get 'sodium food) 42.8))
    (should-not (assq 'salt food))
    (should-not (assq 'notes food)))
  (let* ((cibus-label-standard 'eu)
         (food (cibus-off-food (cibus-test--product cibus-test--nutella) "3017624010701")))
    (should (= (alist-get 'salt food) 0.107))
    (should-not (assq 'sodium food))))

(ert-deftest cibus-test-off-food-fallbacks ()
  "Kilojoules and salt stand in, and the units are those of the nutrients."
  (let* ((product '((product_name . "Crackers")
                    (nutriments . ((energy-kj_100g . 2000) (salt_100g . "1.5")
                                   (vitamin-c_100g . 0.006) (vitamin-d_100g . 2.5e-6)
                                   (alcohol_100g . 4)))))
         (food (cibus-off-food product "12345678")))
    (should (= (alist-get 'kcal food) 478.01))
    (should (= (alist-get 'sodium food) 600))
    (should (= (alist-get 'vitamin_c food) 6))
    (should (= (alist-get 'vitamin_d food) 2.5))
    ;; Four percent by volume.
    (should (= (alist-get 'alcohol food) 3.16))
    (should (equal (alist-get 'serving_g food) ""))
    (should-not (assq 'protein food))))

(ert-deftest cibus-test-off-food-version-3-5 ()
  "A product in the newer nutrition form is read too, and a drink is per 100 ml."
  (let ((food (cibus-off-food (cibus-test--product cibus-test--oat-drink) "7394376616037")))
    (should (equal (alist-get 'per food) "100 ml"))
    (should (equal (alist-get 'serving food) "250 ml"))
    (should (= (alist-get 'kcal food) 59))
    (should (= (alist-get 'protein food) 1.1))
    (should (= (alist-get 'sodium food) 40))
    (should (= (alist-get 'vitamin_d food) 1.1))
    ;; Carbohydrate with its fiber, as a label of the United States counts it.
    (should (= (alist-get 'carbs food) 7.4)))
  (let ((cibus-label-standard 'eu))
    (should (= (alist-get 'carbs (cibus-off-food (cibus-test--product cibus-test--oat-drink)
                                                 "7394376616037"))
               6.6))))

(ert-deftest cibus-test-off-product-answers ()
  "Found, not found, a UPC found padded, and an error."
  (cibus-test--with-answers `(("3017624010701" 200 ,cibus-test--nutella)
                              ("0725342281209" 200 ,cibus-test--nutella)
                              ("5000000000000" 503 "Service Unavailable"))
    (let ((cibus-off-user-agent "cibus-test/1 (tests@example.org)"))
      (should (equal (alist-get 'product_name (cibus-off-product "3017624010701"))
                     "Nutella"))
      (should (equal (car agents) "cibus-test/1 (tests@example.org)")))
    (should-not (cibus-off-product "4000000000001"))
    (setq asked nil)
    (should (cibus-off-product "725342281209"))
    (should (equal (reverse asked) '("725342281209" "0725342281209")))
    (should-error (cibus-off-product "5000000000000"))
    (should (string-prefix-p "cibus/" (car agents)))))

;;; The schema

(defun cibus-test--column (role name)
  "Return column NAME of the table playing ROLE."
  (cl-find-if (lambda (c) (eq (plist-get c :name) name))
              (plist-get (tabularium--get-schema (cibus--schema role)) :columns)))

(defun cibus-test--file-text (file)
  "Return the text of FILE, without the line saying when it was written."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (delete-matching-lines "^;; Last modified: ")
    (buffer-string)))

(ert-deftest cibus-test-create-database ()
  "The schema written uses formulas only, follows the options, and reads back."
  (cibus-test--with-database
    (let ((schema-file (tabularium-registry--schema-file-for-db db)))
      (should (file-exists-p db))
      (should (equal tabularium--current-schema-name "intake"))
      (should (equal cibus-database (abbreviate-file-name db)))
      ;; Every computed column is a formula, and none is SQL.
      (dolist (role '(foods batches batch-items intake))
        (dolist (column (plist-get (tabularium--get-schema (cibus--schema role)) :columns))
          (when (plist-get column :computed)
            (should (eq (car-safe (plist-get column :computed)) 'tabularium-compute)))))
      (should-not (string-match-p "(:sql\\|SELECT" (cibus-test--file-text schema-file)))
      ;; Every nutrient is a column; those not shown day to day are hidden.
      (should (= (length (cibus--nutrients)) (length cibus-nutrients)))
      (should-not (plist-get (cibus-test--column 'intake 'fiber) :hidden))
      (should (plist-get (cibus-test--column 'intake 'iron) :hidden))
      ;; A label of the United States: per serving, and sodium, not salt.
      (should (equal (plist-get (cibus-test--column 'foods 'per) :default) "serving"))
      (should (equal (plist-get (cibus-test--column 'intake 'unit) :default) "serving"))
      (should (equal (plist-get (cibus-test--column 'batch-items 'unit) :default) "g"))
      (should-not (plist-get (cibus-test--column 'foods 'sodium) :computed))
      (should (plist-get (cibus-test--column 'foods 'salt) :computed))
      (should (equal (mapcar (lambda (c) (plist-get c :name))
                             (cdr (plist-get (tabularium--get-schema "daily") :columns)))
                     '(eaten_on_day sum_kcal sum_protein sum_carbs sum_fat sum_fiber
                                    sum_sodium)))
      ;; Written again from what was read, the file is the same.
      (let ((written (cibus-test--file-text schema-file)))
        (tabularium--save-schema-to-file "foods")
        (should (equal (cibus-test--file-text schema-file) written)))
      ;; Not over a database there already.
      (should-error (cibus-create-database db) :type 'user-error))))

(ert-deftest cibus-test-create-database-refusals ()
  "A table name taken, or a Tabularium without what the schema needs, is refused."
  (let ((tabularium-schemata (list (list "goals" :file "/tmp/other.db"
                                         :columns '((:name id :type integer :pk t)))))
        (dir (make-temp-file "cibus-test" t)))
    (unwind-protect
        (progn
          (should-error (cibus-create-database (expand-file-name "n.db" dir))
                        :type 'user-error)
          (should-not (file-exists-p (expand-file-name "n.schema.el" dir))))
      (delete-directory dir t)))
  (let ((tabularium-compute-operators
         (seq-remove (lambda (op) (eq (car op) 'sum-expr)) tabularium-compute-operators)))
    (should-error (cibus--check-tabularium) :type 'user-error)))

;;; Servings

(ert-deftest cibus-test-servings ()
  "A food is given per serving or per 100 g, and eaten by the serving or the gram."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving "1/2 cup"
                                  :serving_g 40 :kcal 150 :protein 5 :sodium 0 :iron 1.8))
          (lentils (cibus-test--food "Lentils, dry" :per "100 g" :kcal 352 :protein 24.6))
          (bread (cibus-test--food "Bread" :per "100 g" :serving_g 30 :kcal 250))
          (day (encode-time (list 0 0 12 28 10 2026))))
      (cibus-log oats 1.5 "serving" "breakfast" day)
      (cibus-log lentils 50 "g" "lunch" day)
      (cibus-log bread 2 "serving" "dinner" day)
      (cibus-log oats 20 "g" "snack" day)
      (should-error (cibus-log lentils 1 "serving" "lunch" day) :type 'user-error)
      (let ((rows (cibus--rows 'intake "1 = 1")))
        (should (equal (mapcar (lambda (r) (cibus--round (alist-get 'grams r))) rows)
                       '(60 50 60 20)))
        (should (equal (mapcar (lambda (r) (cibus--round (alist-get 'kcal r))) rows)
                       '(225 176 150 75)))
        ;; Salt from sodium, and a nutrient not shown day to day all the same.
        (should (= (alist-get 'iron (car rows)) 2.7))
        (should (= (alist-get 'salt (car rows)) 0)))
      (should (equal (cibus--default-unit oats) "serving"))
      (should (equal (cibus--default-unit lentils) "g"))
      (should (equal (cibus--amount-text 1 "serving") "1 serving"))
      (should (equal (cibus--amount-text 1.5 "serving") "1.5 servings"))
      (should (equal (cibus--amount-text 1500 "g") "1,500 g")))))

(ert-deftest cibus-test-read-amount ()
  "An amount is read in the food's unit, unless another is named."
  (should (equal (cibus--parse-amount "2" "serving") '(2 . "serving")))
  (should (equal (cibus--parse-amount " 150 g " "serving") '(150 . "g")))
  (should (equal (cibus--parse-amount "150grams" "serving") '(150 . "g")))
  (should (equal (cibus--parse-amount "1.5 s" "g") '(1.5 . "serving")))
  (should (equal (cibus--parse-amount "1/2" "serving") '(0.5 . "serving")))
  (should-not (cibus--parse-amount "half" "serving"))
  (should-not (cibus--parse-amount "0" "g"))
  (should-not (cibus--parse-amount "2 cups" "g"))
  (should-not (cibus--parse-amount "1/0" "g"))
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
          (answers nil))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                ((symbol-function 'sit-for) #'ignore))
        ;; Nothing typed is one serving; a unit it is not given in is asked again.
        (setq answers '(""))
        (should (equal (cibus--read-amount oats) '(1 . "serving")))
        (setq answers '("2 cups" "80 g"))
        (should (equal (cibus--read-amount oats) '(80 . "g")))
        (should-not answers)))))

;;; Foods

(ert-deftest cibus-test-barcode-finds-food ()
  "A barcode finds its food, leading zeros aside, and a new one is added."
  (cibus-test--with-database
    (let ((tomatoes (cibus-test--food "Crushed tomatoes" :barcode "0725342281209"
                                      :per "100 g" :kcal 32)))
      (cibus-test--with-answers `(("3017624010701" 200 ,cibus-test--nutella))
        (should (= (cibus-food-for-barcode "725342281209") tomatoes))
        (should-not asked)
        (let ((nutella (cibus-food-for-barcode "3017624010701")))
          (should (/= nutella tomatoes))
          (let ((row (cibus--row 'foods nutella)))
            (should (equal (alist-get 'name row) "Nutella"))
            (should (equal (alist-get 'per row) "100 g"))
            (should (= (alist-get 'serving_g row) 15))
            (should (= (alist-get 'basis_g row) 100))
            ;; Salt, derived from the sodium written.
            (should (= (cibus--round (alist-get 'salt row)) 0.107)))
          ;; Asked once: the second time it is a food.
          (should (= (cibus-food-for-barcode "3017624010701") nutella))
          (should (= (length asked) 1)))
        (should-not (cibus-food-for-barcode "4000000000001"))))))

;;; Batches

(defun cibus-test--stew ()
  "Add the foods, the vessel, and the items of a lentil stew; return its batch.
It weighs 1,600 g raw and as much cooked, and makes eight servings."
  (let* ((lentils (cibus-test--food "Lentils, dry" :per "100 g" :kcal 352 :fat 1.1
                                    :sodium 6 :carbs 63.4 :fiber 10.7 :protein 24.6
                                    :iron 6.5))
         (tomatoes (cibus-test--food "Crushed tomatoes" :per "serving" :serving_g 62
                                     :kcal 20 :fat 0 :sodium 125 :carbs 4 :fiber 1
                                     :protein 1))
         (water (cibus-test--food "Water" :per "100 g" :kcal 0))
         (pot (cibus--insert 'vessels '((name . "Dutch oven") (tare_g . 4800))))
         (batch (cibus--insert 'batches `((name . "Lentil stew") (made_on . "2026-10-28")
                                          (vessel_id . ,pot) (gross_g . 6400)
                                          (servings . 8)))))
    (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,lentils)
                                  (amount . 500) (unit . "g")))
    ;; Twelve servings of 62 g: 744 g.
    (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,tomatoes)
                                  (amount . 12) (unit . "serving")))
    (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,water)
                                  (amount . 356) (unit . "g")))
    batch))

(ert-deftest cibus-test-batch-values ()
  "A batch comes to its items per 100 g of what it weighs cooked."
  (cibus-test--with-database
    (let ((batch (cibus--row 'batches (cibus-test--stew))))
      (should (= (alist-get 'raw_g batch) 1600))
      (should (= (alist-get 'cooked_g batch) 1600))
      (should (= (alist-get 'serving_g batch) 200))
      ;; 1,760 kcal of lentils and 240 of tomatoes, in 1,600 g.
      (should (= (alist-get 'kcal batch) 125))
      ;; 123 g of protein and 12, and 30 mg of sodium and 1,500.
      (should (= (alist-get 'protein batch) 8.4375))
      (should (= (alist-get 'sodium batch) 95.625))
      (should (= (cibus--round (alist-get 'salt batch)) 0.239))
      (should (= (alist-get 'iron batch) 2.03125))
      ;; None of the items gives it.
      (should (= (alist-get 'vitamin_c batch) 0)))))

(ert-deftest cibus-test-batch-finalize ()
  "A batch is recorded as a food per 100 g with its serving, and kept up to date."
  (cibus-test--with-database
    (let* ((batch (cibus-test--stew))
           (item (caar (cibus--query 'batch-items
                                    (format "SELECT MIN(item_id) FROM %s"
                                            (cibus--table 'batch-items))))))
      (cibus-batch-finalize batch)
      (let ((food (cibus--batch-food batch)))
        (should (equal (alist-get 'name food) "Lentil stew 2026-10-28"))
        (should (equal (alist-get 'source food) "batch"))
        (should (equal (alist-get 'per food) "100 g"))
        (should (equal (alist-get 'serving food) "1/8 of the batch"))
        (should (= (alist-get 'serving_g food) 200))
        (should (= (alist-get 'kcal food) 125))
        (should (= (alist-get 'protein food) 8.44))
        (should (= (alist-get 'iron food) 2.03))
        ;; Salt follows from the sodium, to three figures.
        (should (= (cibus--round (alist-get 'salt food)) 0.239))
        ;; Shown day to day, and none: zero.  Not shown, and none: empty.
        (should (= (alist-get 'fat (cibus--row 'foods (alist-get 'food_id food))) 0.344))
        (should (equal (alist-get 'vitamin_c food) ""))
        (should (cibus--batch-current-p food (cibus--row 'batches batch))))
      (should (equal (car kill-ring)
                     (concat "Lentil stew 2026-10-28, per 100 g (a serving is 200 g): "
                             "energy 125 kcal, fat 0.34 g, sodium 95.6 mg, "
                             "carbohydrate 22.8 g, fiber 4.1 g, protein 8.4 g, "
                             "iron 2.0 mg, salt 0.24 g")))
      ;; Logged by the serving, as any food with one is.
      (let ((food (alist-get 'food_id (cibus--batch-food batch))))
        (cibus-log food 1 "serving" "dinner")
        (should (= (alist-get 'kcal (car (cibus--rows 'intake "food_id = ?" food))) 250)))
      ;; Corrected afterward: the same food, brought up to date.
      (cibus--update 'batch-items item '((amount . 600)))
      (should-not (cibus--batch-current-p (cibus--batch-food batch)
                                          (cibus--row 'batches batch)))
      (cibus-batch-finalize batch)
      (should (= 1 (length (cibus--rows 'foods "batch_id = ?" batch))))
      ;; 2,112 + 240 kcal in the 1,600 g weighed cooked.
      (should (= (alist-get 'kcal (cibus--batch-food batch)) 147))
      ;; Undoable where it happened.
      (should (gethash "foods" tabularium--undo-ring)))))

(ert-deftest cibus-test-batch-refusals ()
  "A batch with no items, or a cooked weight under its vessel, is refused."
  (cibus-test--with-database
    (let* ((pot (cibus--insert 'vessels '((name . "Pot") (tare_g . 2000))))
           (batch (cibus--insert 'batches `((name . "Soup") (made_on . "2026-10-28")
                                            (vessel_id . ,pot) (gross_g . 1500))))
           (water (cibus-test--food "Water" :per "100 g" :kcal 0)))
      (should-error (cibus-batch-finalize batch) :type 'user-error)
      (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,water)
                                    (amount . 500) (unit . "g")))
      (should-error (cibus-batch-finalize batch) :type 'user-error)
      (should-not (cibus--batch-food batch)))))

(ert-deftest cibus-test-batch-report ()
  "The report shows the weights, the values per 100 g and per serving, and the gaps."
  (cibus-test--with-database
    (let ((batch (cibus-test--stew))
          (oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "serving" :serving_g 40
                                  :kcal 150 :protein 5 :carbs 27 :fiber "" :fat 2.5
                                  :sodium 0)))
      (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,oats)
                                    (amount . 2) (unit . "serving")))
      (let ((text (cibus-test--text (cibus-batch-report batch))))
        (should (string-match-p "Batch: Lentil stew 2026-10-28" text))
        (should (string-match-p "1,680 g raw, 1,600 g cooked (95%)" text))
        (should (string-match-p "Servings: +8, of 200 g each" text))
        (should (string-match-p "per 100 g +per 200 g" text))
        ;; 2,300 kcal in 1,600 g: 143.75 per 100 g, 287.5 per serving.
        (should (string-match-p "Energy (kcal) +144 +288$" text))
        (should (string-match-p "Iron (mg) +2\\.0 +4\\.1$" text))
        (should (string-match-p "Crushed tomatoes +12 servings +240 kcal" text))
        (should (string-match-p "Rolled oats (Bob's) +2 servings +300 kcal" text))
        ;; Fiber is shown day to day and missing; iron is not, so it is no gap.
        (should (string-match-p "Rolled oats (Bob's): fiber$" text))
        (should-not (string-match-p "Lentils.*: " text))
        (should (string-match-p "not finalized" text))))))

(ert-deftest cibus-test-batch-report-unweighed ()
  "A batch not weighed cooked is taken to weigh what went in."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
           (batch (cibus--insert 'batches '((name . "Porridge") (made_on . "2026-10-27")))))
      (cibus--insert 'batch-items `((batch_id . ,batch) (food_id . ,oats)
                                    (amount . 80) (unit . "g")))
      (let ((text (cibus-test--text (cibus-batch-report batch))))
        (should (string-match-p "80 g raw, not weighed cooked" text))
        (should (string-match-p "Energy (kcal) +375$" text))
        (should-not (string-match-p "Servings:" text))))))

;;; Intake and the summary

(ert-deftest cibus-test-summary ()
  "The summary sums the day against its goals, and shows every nutrient when asked."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150
                                   :protein 5 :sodium 0 :iron 1.8))
           (soup (cibus-test--food "Tomato soup" :per "100 g" :kcal 40 :protein 1
                                   :sodium 400))
           (day (encode-time (list 0 0 12 28 10 2026)))
           (cibus-bar-width 20))
      (cibus--insert 'goals '((nutrient . "kcal") (kind . "target") (amount . 2000)
                              (since . "2026-01-01")))
      ;; A later goal replaces the earlier one from its day on.
      (cibus--insert 'goals '((nutrient . "kcal") (kind . "target") (amount . 500)
                              (since . "2026-10-01")))
      (cibus--insert 'goals '((nutrient . "sodium") (kind . "maximum") (amount . 1000)
                              (since . "2026-01-01")))
      (cibus--insert 'goals '((nutrient . "protein") (kind . "minimum") (amount . 50)
                              (since . "2026-11-01")))
      (cibus-log oats 3 "serving" "breakfast" day)
      (cibus-log soup 250 "g" "dinner" day)
      (cibus-log soup 100 "g" "lunch" (time-add day 86400))
      (should (equal (cibus--goals "2026-10-28")
                     '(("sodium" "maximum" 1000.0) ("kcal" "target" 500.0))))
      (with-current-buffer (cibus-summary day)
        (let ((text (cibus-test--text (current-buffer))))
          ;; 450 + 100 kcal of a 500 target: 110 percent, within the margin.
          (should (string-match-p "Energy +550 / 500 kcal" text))
          (should (string-match-p "110%" text))
          (should (string-match-p "Sodium +1,000 / [≤<=]+1,000 mg" text))
          ;; Protein has no goal in force yet.
          (should (string-match-p "Protein +18 g$" text))
          (should (string-match-p "Breakfast +Rolled oats +3 servings +450 kcal" text))
          (should (string-match-p "Dinner +Tomato soup +250 g +100 kcal" text))
          (should-not (string-match-p "Lunch" text))
          ;; Iron is not shown day to day.
          (should-not (string-match-p "Iron" text)))
        (goto-char (point-min))
        (dolist (expected '(("Energy" . cibus-bar-met) ("Sodium" . cibus-bar-near)))
          (search-forward (car expected))
          (re-search-forward "[█#]" (line-end-position))
          (should (eq (get-text-property (match-beginning 0) 'face) (cdr expected))))
        (cibus-summary-toggle-all)
        (let ((text (cibus-test--text (current-buffer))))
          (should (string-match-p "All nutrients" text))
          (should (string-match-p "Iron +5\\.4 mg$" text))
          (should (string-match-p "Energy +550 / 500 kcal" text))
          ;; None eaten, and no goal: not listed.
          (should-not (string-match-p "Vitamin C" text)))
        (cibus-summary-toggle-all)
        (should-not (string-match-p "Iron" (buffer-string)))
        (cibus-summary-next-day 1)
        (should (string-match-p "Lunch +Tomato soup" (buffer-string)))
        (should (string-match-p "Thursday, October 29, 2026" (buffer-string)))))))

(ert-deftest cibus-test-summary-width ()
  "A summary of every nutrient keeps its lines within the rules of its sections."
  (cibus-test--with-database
    (let ((oil (cibus-test--food "Olive oil" :per "serving" :serving_g 14 :kcal 120
                                 :fat 14 :monofat 10 :polyfat 1.5 :vitamin_e 1.9)))
      (cibus--insert 'goals '((nutrient . "monofat") (kind . "minimum") (amount . 30)
                              (since . "2026-01-01")))
      (cibus-log oil 2 "serving" "dinner")
      (with-current-buffer (cibus-summary)
        (cibus-summary-toggle-all)
        (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
               (lines (split-string
                       (substring text (string-match "All nutrients" text)
                                  (string-match "Entries" text))
                       "\n")))
          (should (cl-some (lambda (l)
                             (string-match-p "Monounsaturated fat +20 / [≥>=]+30 g" l))
                           lines))
          (dolist (line lines)
            (should (<= (string-width (string-trim-right line)) 78))))))))

(ert-deftest cibus-test-helpers ()
  "Bars span the width in eighths, or in ASCII; numbers are written plainly."
  (let ((cibus-bar-width 10))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
      (should (equal (substring-no-properties (cibus--bar 0.55 'cibus-bar)) "█████▌░░░░"))
      (should (equal (substring-no-properties (cibus--bar 1.7 'cibus-bar)) "██████████")))
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) nil)))
      (should (equal (substring-no-properties (cibus--bar 0.55 'cibus-bar)) "#####....."))))
  (should (eq (cibus--bar-face "maximum" 0.5) 'cibus-bar-met))
  (should (eq (cibus--bar-face "maximum" 0.95) 'cibus-bar-near))
  (should (eq (cibus--bar-face "maximum" 1.01) 'cibus-bar-over))
  (should (eq (cibus--bar-face "minimum" 0.99) 'cibus-bar))
  (should (eq (cibus--bar-face "target" 0.5) 'cibus-bar))
  (should (eq (cibus--bar-face "target" 1.05) 'cibus-bar-met))
  (should (eq (cibus--bar-face "target" 1.2) 'cibus-bar-over))
  (should (equal (cibus--group-digits "1234567.5") "1,234,567.5"))
  (should (equal (cibus--amount 4.56 "g") "4.6"))
  (should (equal (cibus--amount 0.239 "g") "0.24"))
  (should (equal (cibus--amount 0.7 "g") "0.7"))
  (should (equal (cibus--amount 42.6 "mg") "43"))
  (should (equal (cibus--amount 42.5 "mg" t) "42.5"))
  (should (equal (cibus--amount 1640.4 "kcal") "1,640"))
  (should (equal (cibus--weight 200) "200"))
  (should (equal (cibus--weight 2.5) "2.5"))
  (should (eql (cibus--round 125.0) 125))
  (should (eql (cibus--round 8.4375) 8.44))
  (should (eql (cibus--round 0.2390625) 0.239))
  (should (eql (cibus--round 0.0075) 0.0075))
  (should (eql (cibus--round 0) 0))
  (should (equal (cibus--meal-at 2) "snack"))
  (should (equal (cibus--meal-at 9) "breakfast")))

(ert-deftest cibus-test-summary-edit ()
  "An entry opened from the summary returns to it, brought up to date."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
          (day (cibus--noon)))
      (cibus-log oats 1 "serving" "breakfast" day)
      (let ((summary (cibus-summary day)))
        (with-current-buffer summary
          (goto-char (point-min))
          (search-forward "Rolled oats")
          (cibus-summary-edit-entry))
        (with-current-buffer tabularium--form-buffer-name
          (setf (alist-get 'amount tabularium-entry--values) "2")
          (tabularium-entry-submit))
        (should (eq (current-buffer) summary))
        (should (string-match-p "Energy +300 kcal" (buffer-string)))
        (should (string-match-p "2 servings" (buffer-string)))))))

(ert-deftest cibus-test-log-interactively ()
  "Food is logged by its name, by a barcode, and by scanning, in its unit or another."
  (cibus-test--with-database
    (cibus-test--with-answers `(("3017624010701" 200 ,cibus-test--nutella))
      (let ((oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "serving"
                                    :serving_g 40 :kcal 150))
            (choices nil)
            (strings nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt collection &rest _)
                     (if (string-prefix-p "Meal" prompt)
                         "lunch"
                       (let ((answer (pop choices)))
                         ;; What is typed must be among the candidates offered.
                         (when (equal answer "Rolled oats | Bob's")
                           (should (member answer (all-completions "" collection))))
                         answer))))
                  ((symbol-function 'read-string) (lambda (&rest _) (pop strings))))
          ;; Nothing typed: one serving.
          (setq choices '("Rolled oats | Bob's") strings '(""))
          (call-interactively #'cibus-log)
          ;; Nutella, added from its barcode, has a serving of 15 g.
          (setq choices '("3017624010701") strings '("2"))
          (call-interactively #'cibus-log)
          (setq strings '("3017624010701" "150 g"))
          (call-interactively #'cibus-scan))
        (let ((rows (cibus--rows 'intake "1 = 1")))
          (should (equal (mapcar (lambda (r) (alist-get 'food r)) rows)
                         '("Rolled oats (Bob's)" "Nutella (Ferrero)" "Nutella (Ferrero)")))
          (should (equal (mapcar (lambda (r) (list (cibus--round (alist-get 'amount r))
                                                   (alist-get 'unit r)))
                                 rows)
                         '((1 "serving") (2 "serving") (150 "g"))))
          (should (equal (mapcar (lambda (r) (cibus--round (alist-get 'kcal r))) rows)
                         '(150 161.7 808.5)))
          (should (equal (alist-get 'meal (car rows)) "lunch"))
          (should (equal (alist-get 'eaten_on (car rows)) (cibus--date (current-time)))))
        ;; Asked about once: the second time, the barcode is a food.
        (should (= (length asked) 1))
        (ignore oats)))))

;;; Forms

(ert-deftest cibus-test-food-form ()
  "A barcode fills a food's form, and a food per serving needs its serving."
  (cibus-test--with-database
    (cibus-test--with-answers `(("3017624010701" 200 ,cibus-test--nutella))
      (cibus--open 'foods)
      (tabularium-new-row)
      (with-current-buffer tabularium--form-buffer-name
        (should (equal (alist-get 'per tabularium-entry--values) "serving"))
        (should (cibus--required 'serving_g tabularium-entry--values))
        (tabularium-entry--set-field-value 'barcode "3017624010701")
        (should (equal (alist-get 'name tabularium-entry--values) "Nutella"))
        (should (equal (alist-get 'source tabularium-entry--values) "off"))
        (should (equal (alist-get 'per tabularium-entry--values) "100 g"))
        (should (equal (alist-get 'serving tabularium-entry--values) "15 g"))
        (should (= (alist-get 'kcal tabularium-entry--values) 539))
        (should-not (cibus--required 'serving_g tabularium-entry--values))
        (tabularium-entry-submit))
      (should (car (cibus--food-with-barcode "3017624010701")))
      ;; Per serving, without the grams of one: refused.
      (tabularium-new-row)
      (with-current-buffer tabularium--form-buffer-name
        (setf (alist-get 'name tabularium-entry--values) "Bread")
        (setf (alist-get 'kcal tabularium-entry--values) "80")
        (should-error (tabularium-entry-submit) :type 'user-error)
        (setf (alist-get 'serving_g tabularium-entry--values) "32")
        (tabularium-entry-submit))
      (should (= (alist-get 'basis_g (car (cibus--rows 'foods "name = 'Bread'"))) 32)))))

(ert-deftest cibus-test-intake-form ()
  "An intake form starts on the meal of the hour, in the unit its food is read in."
  (cibus-test--with-database
    (cibus-test--with-answers `(("3017624010701" 200 ,cibus-test--nutella)
                                ("7394376616037" 200 ,cibus-test--oat-drink))
      (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
            (water (cibus-test--food "Water" :per "100 g" :kcal 0)))
        (cibus--open 'intake)
        (tabularium-new-row)
        (with-current-buffer tabularium--form-buffer-name
          (should (member (alist-get 'meal tabularium-entry--values)
                          '("breakfast" "lunch" "dinner" "snack")))
          (should-not (tabularium-entry-edited-p))
          (tabularium-entry--set-field-value 'food_id (number-to-string water))
          (should (equal (alist-get 'unit tabularium-entry--values) "g"))
          (tabularium-entry--set-field-value 'food_id (number-to-string oats))
          (should (equal (alist-get 'unit tabularium-entry--values) "serving"))
          ;; With an amount given, the unit is left as it is.
          (setf (alist-get 'amount tabularium-entry--values) "1")
          (tabularium-entry--set-field-value 'food_id (number-to-string water))
          (should (equal (alist-get 'unit tabularium-entry--values) "serving"))
          ;; A serving of a food without one is refused.
          (should-error (tabularium-entry-submit) :type 'user-error)
          (tabularium-entry--set-field-value 'unit "g")
          (setf (alist-get 'amount tabularium-entry--values) "")
          ;; A barcode names a food, adding it first when it is new.
          (tabularium-entry--set-field-value 'food_id "3017624010701")
          (let ((nutella (car (cibus--food-with-barcode "3017624010701"))))
            (should (equal (alist-get 'food_id tabularium-entry--values)
                           (number-to-string nutella))))
          (should (equal (alist-get 'unit tabularium-entry--values) "serving"))
          (tabularium-entry-render)
          (should (string-match-p "Nutella | Ferrero" (buffer-string)))
          (tabularium-entry--set-field-value 'food_id "7394376616037")
          (should (car (cibus--food-with-barcode "7394376616037")))
          ;; One Open Food Facts does not have: the link is left as it was.
          (let ((before (alist-get 'food_id tabularium-entry--values)))
            (tabularium-entry--set-field-value 'food_id "4000000000001")
            (should (equal (alist-get 'food_id tabularium-entry--values) before))))))))

;;; The standard of the European Union

(ert-deftest cibus-test-eu-standard ()
  "Under the `eu' standard, a food is per 100 g, with salt, in the label's order."
  (let ((cibus-label-standard 'eu))
    (cibus-test--with-database
      (should (equal (plist-get (cibus-test--column 'foods 'per) :default) "100 g"))
      (should (equal (plist-get (cibus-test--column 'intake 'unit) :default) "g"))
      (should (plist-get (cibus-test--column 'foods 'sodium) :computed))
      (should-not (plist-get (cibus-test--column 'foods 'salt) :computed))
      (should (equal (cibus--shown) '(kcal protein carbs fat fiber salt)))
      (should (equal (seq-take (cibus--nutrients) 12)
                     '(kcal fat satfat monofat polyfat carbs sugars polyols starch
                            fiber protein salt)))
      ;; The form lists them as the label does.
      (let ((names (mapcar (lambda (c) (plist-get c :name))
                           (plist-get (tabularium--get-schema "foods") :columns))))
        (should (< (cl-position 'satfat names) (cl-position 'monofat names)
                   (cl-position 'carbs names) (cl-position 'protein names)
                   (cl-position 'salt names) (cl-position 'sodium names))))
      (let* ((crackers (cibus-test--food "Crackers" :per "100 g" :serving "4 crackers"
                                         :serving_g 20 :kcal 450 :salt 1.2 :protein 9))
             (row (cibus--row 'foods crackers)))
        (should (= (alist-get 'sodium row) 480))
        ;; Grams by default, though the food has a serving.
        (should (equal (cibus--default-unit crackers) "g"))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "30")))
          (should (equal (cibus--read-amount crackers) '(30 . "g"))))
        (cibus-log crackers 30 "g" "snack")
        (cibus-log crackers 1 "serving" "snack")
        (with-current-buffer (cibus-summary)
          (let ((text (cibus-test--text (current-buffer))))
            ;; 50 g: 225 kcal and 0.6 g of salt.
            (should (string-match-p "Energy +225 kcal" text))
            (should (string-match-p "Salt +0\\.6 g" text))
            (should-not (string-match-p "Sodium" text))))
        (should (equal (mapcar (lambda (c) (plist-get c :name))
                               (cdr (plist-get (tabularium--get-schema "daily") :columns)))
                       '(eaten_on_day sum_kcal sum_protein sum_carbs sum_fat sum_fiber
                                      sum_salt)))))))

(provide 'cibus-tests)

;;; cibus-tests.el ends here
