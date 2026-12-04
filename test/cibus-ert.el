;;; cibus-ert.el --- Tests for Cibus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run from the root of the repository, with Tabularium on the load
;; path; `lisp/', which holds the files of Cibus, is put on it here:
;;
;;   emacs -Q --batch -L /path/to/tabularium/lisp -l test/cibus-ert.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Each test works on a database of its own, which
;; `cibus-database-create' makes under the label standard the test
;; binds, `us' unless it says otherwise.  Open Food Facts and FoodData
;; Central are not asked: their answers are stood in for, as are the
;; answers to prompts.  The tests name Tabularium's public interface
;; only, but for `cibus-test--with-database', which begins Tabularium's
;; session afresh for each.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'url)

;; The package's `lisp/' directory, beside this one, wherever this file
;; is loaded from.
(add-to-list 'load-path
             (expand-file-name "../lisp" (file-name-directory
                                          (or load-file-name buffer-file-name))))

(require 'cibus)

(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-user-agent)
(defvar url-request-method)
(defvar url-request-data)

;;; Fixtures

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

(defconst cibus-test--no-facts
  "{\"code\":\"4006381333931\",\"product\":{\"product_name\":\"Granola bar\",
\"brands\":\"Corner Store\",\"serving_size\":\"1 bar (40 g)\",\"serving_quantity\":40,
\"nutriments\":{}},\"status\":1}"
  "An answer for a product whose nutrition facts Open Food Facts lacks.")

(defconst cibus-test--off-search
  "{\"count\":3,\"page\":1,\"page_size\":20,\"products\":[
{\"code\":\"3017624010701\",\"product_name\":\"Nutella\",\"brands\":\"Ferrero\",
\"quantity\":\"400 g\",\"serving_size\":\"15 g\",\"serving_quantity\":15,
\"nutriments\":{\"energy-kcal_100g\":539,\"proteins_100g\":6.3,\"fat_100g\":30.9,
\"carbohydrates_100g\":57.5,\"sodium_100g\":0.0428}},
{\"code\":\"8000500310427\",\"product_name\":\"Nutella Biscuits\",\"brands\":\"Ferrero\",
\"quantity\":\"304 g\",\"nutriments\":{}},
{\"code\":\"20000000\",\"brands\":\"Nameless\"}]}"
  "An answer of Open Food Facts to a search: two products, and one without a name.")

(defconst cibus-test--usda-search
  "{\"totalHits\":2,\"currentPage\":1,\"totalPages\":1,\"foods\":[
{\"fdcId\":170379,\"description\":\"Broccoli, raw\",\"dataType\":\"SR Legacy\",
\"foodNutrients\":[
{\"nutrientId\":1003,\"nutrientName\":\"Protein\",\"nutrientNumber\":\"203\",\"unitName\":\"G\",\"value\":2.82},
{\"nutrientId\":1004,\"nutrientName\":\"Total lipid (fat)\",\"nutrientNumber\":\"204\",\"unitName\":\"G\",\"value\":0.37},
{\"nutrientId\":1005,\"nutrientName\":\"Carbohydrate, by difference\",\"nutrientNumber\":\"205\",\"unitName\":\"G\",\"value\":6.64},
{\"nutrientId\":1008,\"nutrientName\":\"Energy\",\"nutrientNumber\":\"208\",\"unitName\":\"KCAL\",\"value\":34},
{\"nutrientId\":1062,\"nutrientName\":\"Energy\",\"nutrientNumber\":\"268\",\"unitName\":\"kJ\",\"value\":141},
{\"nutrientId\":1079,\"nutrientName\":\"Fiber, total dietary\",\"nutrientNumber\":\"291\",\"unitName\":\"G\",\"value\":2.6},
{\"nutrientId\":2000,\"nutrientName\":\"Sugars, total including NLEA\",\"nutrientNumber\":\"269\",\"unitName\":\"G\",\"value\":1.7},
{\"nutrientId\":1087,\"nutrientName\":\"Calcium, Ca\",\"nutrientNumber\":\"301\",\"unitName\":\"MG\",\"value\":47},
{\"nutrientId\":1093,\"nutrientName\":\"Sodium, Na\",\"nutrientNumber\":\"307\",\"unitName\":\"MG\",\"value\":33},
{\"nutrientId\":1162,\"nutrientName\":\"Vitamin C, total ascorbic acid\",\"nutrientNumber\":\"401\",\"unitName\":\"MG\",\"value\":89.2},
{\"nutrientId\":1185,\"nutrientName\":\"Vitamin K (phylloquinone)\",\"nutrientNumber\":\"430\",\"unitName\":\"UG\",\"value\":101.6},
{\"nutrientId\":1104,\"nutrientName\":\"Vitamin A, IU\",\"nutrientNumber\":\"318\",\"unitName\":\"IU\",\"value\":623},
{\"nutrientId\":1106,\"nutrientName\":\"Vitamin A, RAE\",\"nutrientNumber\":\"320\",\"unitName\":\"UG\",\"value\":31}]},
{\"fdcId\":747447,\"description\":\"Broccoli, raw\",\"dataType\":\"Foundation\",
\"foodNutrients\":[
{\"nutrientNumber\":\"203\",\"unitName\":\"G\",\"value\":2.57},
{\"nutrientNumber\":\"204\",\"unitName\":\"G\",\"value\":0.34},
{\"nutrientNumber\":\"205\",\"unitName\":\"G\",\"value\":6.29},
{\"nutrientNumber\":\"957\",\"unitName\":\"KCAL\",\"value\":39},
{\"nutrientNumber\":\"958\",\"unitName\":\"KCAL\",\"value\":31},
{\"nutrientNumber\":\"307\",\"unitName\":\"MG\",\"value\":36}]}]}"
  "An answer of FoodData Central to a search, of SR Legacy and Foundation foods.
The Foundation food gives its energy by its Atwater factors only.")

(defconst cibus-test--usda-branded
  "{\"fdcId\":2345678,\"description\":\"CREAMY PEANUT BUTTER\",\"dataType\":\"Branded\",
\"brandOwner\":\"The J.M. Smucker Company\",\"brandName\":\"SMUCKER'S\",
\"gtinUpc\":\"051500255162\",\"servingSize\":32,\"servingSizeUnit\":\"GRM\",
\"householdServingFullText\":\"2 Tbsp\",\"foodNutrients\":[
{\"nutrientNumber\":\"208\",\"unitName\":\"KCAL\",\"value\":594},
{\"nutrientNumber\":\"307\",\"unitName\":\"MG\",\"value\":438}]}"
  "A branded food of FoodData Central, as a search lists it.")

(defun cibus-test--gtin (digits)
  "Return DIGITS with the check digit a GTIN ends in."
  (cl-loop for d from 0 to 9
           for code = (format "%s%d" digits d)
           when (cibus--check-digit-p code) return code))

;;; Harness

(defmacro cibus-test--with-database (&rest body)
  "Run BODY with Cibus on a database made by `cibus-database-create'.
The database is in a directory of its own, and the variable `db' names
its file.  Tabularium's session is begun afresh for it: the one place
the tests name what Tabularium keeps to itself, which its interface
has no call for."
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "cibus-test" t))
          (db (expand-file-name "nutrition.db" dir))
          (tabularium-registry-file (expand-file-name "registry.eld" dir))
          (tabularium-registry--list nil)
          (tabularium-registry--loaded nil)
          (tabularium-registry--loaded-schemata nil)
          (tabularium-schemata nil)
          (tabularium-table-order nil)
          (tabularium--open-table nil)
          (tabularium--db nil)
          (tabularium--computed-cache (make-hash-table :test 'equal))
          (tabularium--undo-ring (make-hash-table :test 'equal))
          (tabularium--redo-ring (make-hash-table :test 'equal))
          (cibus-database cibus-database)
          ;; The meal of the hour, unless a test asks for the meal.
          (cibus-meal-by-hour t)
          (kill-ring nil))
     (unwind-protect
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                   ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                   ((symbol-function 'sit-for) #'ignore))
           (cibus-database-create db)
           (cibus-mode 1)
           ,@body)
       (cibus-mode -1)
       (dolist (b (buffer-list))
         (when (with-current-buffer b
                 (derived-mode-p 'tabularium-view-mode 'tabularium-form-mode
                                 'cibus-daily-mode 'cibus-recipe-mode))
           (with-current-buffer b
             (set-buffer-modified-p nil)
             (kill-local-variable 'kill-buffer-hook))
           (let ((kill-buffer-query-functions nil))
             (ignore-errors (kill-buffer b)))))
       (ignore-errors (tabularium-db-close-all-connections))
       (delete-directory dir t))))

(defvar cibus-test--prompts nil
  "The prompts asked under `cibus-test--answering', the latest first.")

(defvar cibus-test--offered nil
  "The candidates the last `completing-read' offered, as (CANDIDATE . NOTE).")

(defvar cibus-test--offers nil
  "What each `completing-read' offered, as (PROMPT . OFFERED), the latest first.")

(defun cibus-test--offered-at (regexp)
  "Return what the latest `completing-read' whose prompt matches REGEXP offered."
  (cdr (seq-find (lambda (offer) (string-match-p regexp (car offer))) cibus-test--offers)))

(defun cibus-test--offered (collection)
  "Return the candidates of COLLECTION with their notes, as (CANDIDATE . NOTE)."
  (let ((annotate (and (functionp collection)
                       (completion-metadata-get (completion-metadata "" collection nil)
                                                'annotation-function))))
    (mapcar (lambda (c)
              (cons c (let ((note (and annotate (funcall annotate c))))
                        (and note (string-trim (substring-no-properties note))))))
            (all-completions "" collection))))

(defmacro cibus-test--answering (answers &rest body)
  "Run BODY, answering each prompt from ANSWERS in turn.
ANSWERS is a plist: `:strings' answers `read-string', `:choices'
`completing-read', `:numbers' `read-number', and `:keys'
`read-multiple-choice'.  A prompt with no answer left fails the test.
A choice must be one of the candidates, unless it is a barcode or the
input is free; what `completing-read' offered last is kept in
`cibus-test--offered'."
  (declare (indent 1) (debug t))
  `(let ((strings (plist-get ,answers :strings))
         (choices (plist-get ,answers :choices))
         (numbers (plist-get ,answers :numbers))
         (keys (plist-get ,answers :keys)))
     (setq cibus-test--prompts nil
           cibus-test--offers nil)
     (cl-letf (((symbol-function 'read-string)
                (lambda (prompt &rest _)
                  (push prompt cibus-test--prompts)
                  (if strings (pop strings) (error "No answer for `%s'" prompt))))
               ((symbol-function 'completing-read)
                (lambda (prompt collection &rest _)
                  (push prompt cibus-test--prompts)
                  (setq cibus-test--offered (cibus-test--offered collection))
                  (push (cons prompt cibus-test--offered) cibus-test--offers)
                  (if choices (pop choices) (error "No choice for `%s'" prompt))))
               ((symbol-function 'read-number)
                (lambda (prompt &rest _)
                  (push prompt cibus-test--prompts)
                  (if numbers (pop numbers) (error "No number for `%s'" prompt))))
               ((symbol-function 'read-multiple-choice)
                (lambda (prompt options &rest _)
                  (push prompt cibus-test--prompts)
                  (if keys
                      (or (assq (pop keys) options) (error "No such choice"))
                    (error "No key for `%s'" prompt)))))
       (prog1 (progn ,@body)
         (should-not strings)
         (should-not choices)
         (should-not numbers)
         (should-not keys)))))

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

(defmacro cibus-test--with-off (answers &rest body)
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

(defmacro cibus-test--with-sources (answers &rest body)
  "Run BODY with Open Food Facts and FoodData Central answering from ANSWERS.
ANSWERS is a plist: `:off' is (STATUS BODY) for a search of Open Food
Facts, `:usda' the same for one of FoodData Central, and `:products'
an alist of (BARCODE STATUS BODY) for products asked for by barcode.
Anything else is not found.  The variable `requests' holds what was
asked, as (URL METHOD DATA), the latest first."
  (declare (indent 1) (debug t))
  `(let ((requests '()))
     (cl-letf (((symbol-function 'url-retrieve-synchronously)
                (lambda (url &rest _)
                  (push (list url url-request-method url-request-data) requests)
                  (let ((answer (cond ((string-match-p "/cgi/search\\.pl" url)
                                       (plist-get ,answers :off))
                                      ((string-match-p "api\\.nal\\.usda\\.gov" url)
                                       (plist-get ,answers :usda))
                                      ((string-match "/product/\\([0-9]+\\)" url)
                                       (cdr (assoc (match-string 1 url)
                                                   (plist-get ,answers :products)))))))
                    (if answer
                        (cibus-test--response (car answer) (cadr answer))
                      (cibus-test--response 404 "{\"status\":0}"))))))
       ,@body)))

(defun cibus-test--food (name &rest values)
  "Add food NAME with VALUES, a plist of columns, and return its key.
A serving of :serving_g grams is given as its quantity in grams."
  (cibus--insert 'foods
                 (cons (cons 'name name)
                       (cl-loop for (k v) on values by #'cddr
                                append (if (eq k :serving_g)
                                           (list (cons 'serving_quantity v)
                                                 (cons 'serving_unit "g"))
                                         (list (cons (intern (substring (symbol-name k) 1))
                                                     v)))))))

(defun cibus-test--product (answer)
  "Return the product of ANSWER, a JSON text."
  (alist-get 'product (cibus--json-read answer)))

(defun cibus-test--text (buffer)
  "Return the text of BUFFER, with the blanks that end its lines removed."
  (replace-regexp-in-string " +$" "" (with-current-buffer buffer
                                       (buffer-substring-no-properties
                                        (point-min) (point-max)))))

(defun cibus-test--entries (&optional columns)
  "Return COLUMNS of every intake entry, as lists, in the order logged.
COLUMNS are food, amount, unit, and kcal by default; numbers rounded."
  (mapcar (lambda (row)
            (mapcar (lambda (c)
                      (let ((v (alist-get c row)))
                        (if (numberp v) (cibus--round v) v)))
                    (or columns '(food amount unit kcal))))
          (cibus--rows 'intake "1 = 1")))

(defun cibus-test--form ()
  "Return the form buffer."
  (tabularium-form-buffer))

(defun cibus-test--after-form ()
  "Let what waits on a form saved run, as it does once the form has closed."
  (sleep-for 0.01))

(defun cibus-test--goto (buffer text)
  "Move point in BUFFER to the start of the line holding TEXT."
  (with-current-buffer buffer
    (goto-char (point-min))
    (search-forward text)
    (beginning-of-line)))

(defun cibus-test--mark (&rest texts)
  "Mark every entry of the current buffer whose line holds one of TEXTS."
  (let ((lines '()))
    (dolist (start (cibus--line-starts))
      (let ((line (buffer-substring start (save-excursion (goto-char start)
                                                          (line-end-position)))))
        (when (seq-some (lambda (text) (string-search text line)) texts)
          (push (line-number-at-pos start) lines))))
    (dolist (line (nreverse lines))
      (goto-char (point-min))
      (forward-line (1- line))
      (cibus-mark))))

;;; Weight, status, and the order things are drawn in

(ert-deftest cibus-test-weight ()
  "Body weight is logged in pounds or kilograms, kept in kilograms, and shown."
  (cibus-test--with-database
    (let ((cibus-weight-unit "lb")
          (day (encode-time (list 0 0 12 28 10 2026))))
      (should (= (cibus--round (cibus--parse-body-weight "180")) 81.65))
      (should (= (cibus--round (cibus--parse-body-weight "180 lbs")) 81.65))
      (should (= (cibus--parse-body-weight "81.6 kg") 81.6))
      (should (= (cibus--parse-body-weight "81.6kg") 81.6))
      (should-not (cibus--parse-body-weight "heavy"))
      (should-not (cibus--parse-body-weight "80 st"))
      (with-current-buffer (cibus-daily (time-subtract day 86400))
        (cibus-test--answering '(:strings ("181.2"))
          (call-interactively #'cibus-daily-weigh))
        (should (string-match-p "Weight (lb): " (car cibus-test--prompts)))
        (should (string-match-p "^  181\\.2 lb$" (cibus-test--text (current-buffer)))))
      (with-current-buffer (cibus-daily day)
        ;; Not weighed: the last weight before.
        (should (string-match-p "Not weighed (181\\.2 lb on Tue Oct 27)"
                                (cibus-test--text (current-buffer))))
        ;; Offered the last weight; kilograms typed are kilograms.
        (cibus-test--answering '(:strings ("" "82 kg"))
          (call-interactively #'cibus-daily-weigh)
          (should (string-match-p "\\[181\\.2 lb\\]" (car cibus-test--prompts)))
          ;; Weighed again the same day: replaced.
          (call-interactively #'cibus-daily-weigh))
        (should (string-match-p "^  180\\.8 lb   [−-]0\\.4 lb since Tue Oct 27$"
                                (cibus-test--text (current-buffer))))
        (let ((cibus-weight-unit "kg"))
          (cibus-refresh-buffer)
          (should (string-match-p "^  82\\.0 kg   [−-]0\\.2 kg since Tue Oct 27$"
                                  (cibus-test--text (current-buffer))))))
      (should (equal (cibus--query 'weights "SELECT weighed_on, weight_kg FROM weights \
ORDER BY weighed_on")
                     '(("2026-10-27" 82.191) ("2026-10-28" 82.0)))))))

(ert-deftest cibus-test-status ()
  "Where each source stands is shown as it is asked, a line to each."
  (should (equal (substring-no-properties
                  (cibus--status-text '(("Open Food Facts" wait nil)
                                        ("FoodData Central" ok nil))))
                 "Open Food Facts:  [ WAIT ]\nFoodData Central: [  OK  ]"))
  (let ((text (cibus--status-text '(("Open Food Facts" none nil)
                                    ("FoodData Central" fail "Rate limited")))))
    (should (equal (substring-no-properties text)
                   "Open Food Facts:  [ NONE ]\nFoodData Central: [ FAIL ]  Rate limited"))
    (should (eq (get-text-property (string-search "[ FAIL" text) 'face text)
                'cibus-status-fail)))
  (cibus-test--with-database
    (cibus-test--with-sources
        `(:off (200 ,cibus-test--off-search)
          :usda (429 "{\"error\":{\"code\":\"OVER_RATE_LIMIT\",\"message\":\"Too many\"}}"))
      (let ((shown '()))
        (cl-letf (((symbol-function 'cibus--status-show)
                   (lambda (status) (push (substring-no-properties (cibus--status-text status))
                                          shown))))
          (cibus--search "nutella"))
        (should (equal (reverse shown)
                       '("Open Food Facts:  [ WAIT ]\nFoodData Central: [ WAIT ]"
                         "Open Food Facts:  [  OK  ]\nFoodData Central: [ WAIT ]"
                         "Open Food Facts:  [  OK  ]\nFoodData Central: [ FAIL ]  Rate limited")))))
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let ((shown '()))
        (cl-letf (((symbol-function 'cibus--status-show)
                   (lambda (status) (push (substring-no-properties (cibus--status-text status))
                                          shown))))
          (cibus-test--answering '()
            (cibus--barcode-food "3017624010701")))
        (should (equal (reverse shown)
                       '("Open Food Facts:  [ WAIT ]" "Open Food Facts:  [  OK  ]")))
        (should (with-current-buffer "*Messages*"
                  (string-match-p "^Added .Nutella (Ferrero). to the database$"
                                  (buffer-string))))))))

(ert-deftest cibus-test-drawn-last ()
  "The daily buffer is drawn once a run of barcodes is done, and its meal asked."
  (cibus-test--with-database
    (setq cibus-meal-by-hour nil)
    (let* ((a (cibus-test--gtin "081234567890"))
           (b (cibus-test--gtin "081234567891"))
           (yogurt (cibus-test--food "Greek yogurt" :barcode a :per "100 g" :kcal 90))
           (bar (cibus-test--food "Granola bar" :barcode b :per "100 g" :kcal 400))
           (drawn '()))
      (ignore yogurt bar)
      (with-current-buffer (cibus-daily)
        (advice-add 'cibus-daily--render :before
                    (lambda () (push (length (cibus-test--entries)) drawn))
                    '((name . cibus-test)))
        (unwind-protect
            (let ((cibus-ask-amount 'never))
              (cibus-test--answering `(:strings (,a ,b "") :choices ("lunch"))
                (cibus-scan)))
          (advice-remove 'cibus-daily--render 'cibus-test))
        ;; Once, with both entries, and after the meal was asked.
        (should (equal drawn '(2)))
        (should (equal (cibus-test--entries '(food meal))
                       '(("Greek yogurt" "lunch") ("Granola bar" "lunch"))))
        (should (with-current-buffer "*Messages*"
                  (string-match-p "^Logged 2 items under lunch for today$" (buffer-string))))))))

(ert-deftest cibus-test-point-on-entries ()
  "Shown, or drawn again, the daily and recipe buffers put point on an entry."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375)))
      (cibus-log oats 40 "g" "breakfast")
      (cibus-log oats 50 "g" "dinner")
      (let ((window (selected-window)))
        (set-window-buffer window (cibus-daily))
        (with-current-buffer "*Cibus Daily*"
          ;; Drawn while shown, the window keeps to an entry, not the start.
          (set-window-point window (point-min))
          (goto-char (point-min))
          (cibus-daily)
          (should (integerp (cibus--line-key (window-point window))))
          ;; On the second entry, it stays there through a redraw.
          (cibus-next-entry)
          (let ((second (cibus--line-key)))
            (cibus--refresh)
            (should (equal (cibus--line-key (window-point window)) second)))
          ;; Another day, and back: on its first entry.
          (cibus-daily-next-day 1)
          (cibus-daily-previous-day 1)
          (should (integerp (cibus--line-key (window-point window)))))))))

(ert-deftest cibus-test-recipe-template ()
  "A recipe starts from another, with its ingredients and servings, and no date."
  (cibus-test--with-database
    (let* ((egg (cibus-test--food "Egg" :per "100 g" :kcal 143))
           (cheese (cibus-test--food "Cheddar" :per "100 g" :kcal 403))
           (bacon (cibus-test--food "Bacon" :per "100 g" :kcal 541))
           (base (cibus--insert 'recipes '((name . "Egg and cheese sandwich")
                                           (servings . 1)))))
      (ignore bacon)
      (cibus--insert 'recipe-items `((recipe_id . ,base) (food_id . ,egg)
                                    (amount . 50) (unit . "g")))
      (cibus--insert 'recipe-items `((recipe_id . ,base) (food_id . ,cheese)
                                    (amount . 20) (unit . "g")))
      (should (eq (keymap-lookup cibus-daily-mode-map "R") #'cibus-recipe))
      (with-current-buffer (cibus-daily)
        (cibus-test--answering '(:choices ("Egg and cheese sandwich" "Bacon" "<<DONE>>")
                                 :strings ("Bacon, egg, and cheese sandwich" "15"))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'cibus-recipe))))
      (let* ((new (caar (cibus--query 'recipes "SELECT recipe_id FROM recipes \
WHERE name LIKE 'Bacon%'")))
             (recipe (cibus--row 'recipes new)))
        (should (= (alist-get 'servings recipe) 1))
        (should (= (alist-get 'raw_g recipe) 85))
        (should (equal (mapcar #'car (cibus--query 'recipe-items "SELECT food_id FROM \
recipe_items WHERE recipe_id = ? ORDER BY item_id" new))
                       (list egg cheese bacon)))
        ;; The template is left as it was.
        (should (= (alist-get 'raw_g (cibus--row 'recipes base)) 70))
        (cibus-recipe-submit new)
        (should (equal (alist-get 'name (cibus--recipe-food new))
                       "Bacon, egg, and cheese sandwich"))
        ;; Never weighed: no amount left is kept track of.
        (should-not (plist-get (gethash "Bacon, egg, and cheese sandwich"
                                        (cdr (cibus--food-candidates)))
                               :left))))))

(ert-deftest cibus-test-units ()
  "Nutrients are in the units labels give them, omega-3 in g, micrograms as μg."
  (should (equal (cibus--unit 'omega3) "g"))
  (should (equal (cibus--unit 'omega6) "g"))
  (should (equal (cibus--unit 'vitamin_d) "μg"))
  (let ((cibus-label-standard 'eu))
    (should (equal (cibus--unit 'vitamin_d) "μg")))
  (should (= (cibus--unit-factor "mcg" "μg") 1))
  (should (= (cibus--unit-factor "µg" "μg") 1))
  (let ((food (cibus-off-food '((product_name . "Flax")
                                (nutriments . ((energy-kcal_100g . 534)
                                               (omega-3-fat_100g . 22.8))))
                              "12345670" '(kcal omega3))))
    (should (= (alist-get 'omega3 food) 22.8))))

;;; Open Food Facts

(ert-deftest cibus-test-off-food-version-2 ()
  "A product of API version 2 gives its nutrients per 100 g, and its serving."
  (let ((food (cibus-off-food (cibus-test--product cibus-test--nutella) "3017624010701")))
    (should (equal (alist-get 'name food) "Nutella"))
    (should (equal (alist-get 'brand food) "Ferrero"))
    (should (equal (alist-get 'source food) "off"))
    (should (equal (alist-get 'label food) "us"))
    (should (equal (alist-get 'per food) "100 g"))
    (should (equal (alist-get 'serving_unit food) "g"))
    (should (= (alist-get 'serving_quantity food) 15))
    (should (= (alist-get 'kcal food) 539))
    (should (= (alist-get 'protein food) 6.3))
    (should (= (alist-get 'satfat food) 10.6))
    (should (= (alist-get 'fiber food) 0))
    ;; Both, in their units, as Open Food Facts has both.
    (should (= (alist-get 'sodium food) 42.8))
    (should (= (alist-get 'salt food) 0.107))
    (should-not (assq 'notes food)))
  (let* ((cibus-label-standard 'eu)
         (food (cibus-off-food (cibus-test--product cibus-test--nutella) "3017624010701")))
    (should (equal (alist-get 'label food) "eu"))
    (should (= (alist-get 'salt food) 0.107))))

(ert-deftest cibus-test-off-food-fallbacks ()
  "Kilojoules and salt stand in, and the units are those of the nutrients."
  (let* ((product '((product_name . "Crackers")
                    (nutriments . ((energy-kj_100g . 2000) (salt_100g . "1.5")
                                   (vitamin-c_100g . 0.006) (vitamin-d_100g . 2.5e-6)
                                   (alcohol_100g . 4)))))
         (food (cibus-off-food product "12345670")))
    (should (= (alist-get 'kcal food) 478.01))
    (should (= (alist-get 'sodium food) 600))
    (should (= (alist-get 'salt food) 1.5))
    (should (= (alist-get 'vitamin_c food) 6))
    (should (= (alist-get 'vitamin_d food) 2.5))
    ;; Four percent by volume.
    (should (= (alist-get 'alcohol food) 3.16))
    (should (equal (alist-get 'serving_quantity food) ""))
    (should-not (assq 'protein food))))

(ert-deftest cibus-test-off-food-version-3-5 ()
  "A product in the newer nutrition form is read too, and a drink is per 100 mL."
  (let ((food (cibus-off-food (cibus-test--product cibus-test--oat-drink) "7394376616037")))
    (should (equal (alist-get 'per food) "100 mL"))
    ;; Its serving written out, without a serving quantity.
    (should (equal (alist-get 'serving_unit food) "mL"))
    (should (= (alist-get 'serving_quantity food) 250))
    (should (= (alist-get 'kcal food) 59))
    (should (= (alist-get 'protein food) 1.1))
    (should (= (alist-get 'sodium food) 40))
    (should (= (alist-get 'salt food) 0.1))
    (should (= (alist-get 'vitamin_d food) 1.1))
    ;; Carbohydrate with its fiber, as a label of the United States counts it.
    (should (= (alist-get 'carbs food) 7.4)))
  (let ((cibus-label-standard 'eu))
    (should (= (alist-get 'carbs (cibus-off-food (cibus-test--product cibus-test--oat-drink)
                                                 "7394376616037"))
               6.6))))

(ert-deftest cibus-test-off-product-answers ()
  "Found, not found, a UPC found padded, a UPC-E found as its UPC-A, and an error."
  (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella)
                          ("0041570054161" 200 ,cibus-test--nutella)
                          ("0012345000065" 200 ,cibus-test--nutella)
                          ("5000000000000" 503 "Service Unavailable"))
    (let ((cibus-off-user-agent "cibus-test/1 (tests@example.org)"))
      (should (equal (alist-get 'product_name (cibus-off-product "3017624010701"))
                     "Nutella"))
      (should (equal (car agents) "cibus-test/1 (tests@example.org)")))
    (should-not (cibus-off-product (cibus-test--gtin "400000000000")))
    (setq asked nil)
    (should (cibus-off-product "041570054161"))
    (should (equal (reverse asked) '("041570054161" "0041570054161")))
    (setq asked nil)
    (should (cibus-off-product "01234565"))
    (should (equal (reverse asked) '("01234565" "0000001234565" "012345000065"
                                     "0012345000065")))
    (should-error (cibus-off-product "5000000000000"))
    (should (string-prefix-p "cibus/" (car agents)))))

;;; Barcodes and amounts

(ert-deftest cibus-test-barcodes ()
  "Check digits are checked, and a UPC-E is known by its UPC-A too."
  (dolist (code '("3017624010701" "041570054161" "0041570054161" "12345670"
                  "01234565" "9780201379624"))
    (should (cibus--barcode-valid-p code)))
  (should-not (cibus--barcode-valid-p "3017624010702"))
  (should-not (cibus--barcode-valid-p "0725342281209"))
  (let ((cibus-check-barcodes nil))
    (should (cibus--barcode-valid-p "3017624010702")))
  (should (equal (cibus--upc-e-expand "01234565") "012345000065"))
  (should (equal (cibus--upc-e-expand "04252614") "042100005264"))
  (should-not (cibus--upc-e-expand "3017624010701"))
  (should (equal (cibus--split-scan "250 g 3017624010701") '("3017624010701" . "250 g")))
  (should (equal (cibus--split-scan " 3017624010701 ") '("3017624010701" . "")))
  (should (equal (cibus--split-scan "2x 3017624010701") '("3017624010701" . "2x")))
  (should (equal (cibus--split-scan "lots") '(nil . "lots"))))

(ert-deftest cibus-test-read-amount ()
  "An amount is read in the unit of its default, unless another is named."
  (should (equal (cibus--parse-amount "2" "serving") '(2 . "serving")))
  (should (equal (cibus--parse-amount " 150 g " "serving") '(150 . "g")))
  (should (equal (cibus--parse-amount "150grams" "serving") '(150 . "g")))
  (should (equal (cibus--parse-amount "1.5 s" "g") '(1.5 . "serving")))
  (should (equal (cibus--parse-amount "1/2" "serving") '(0.5 . "serving")))
  (should (equal (cibus--parse-amount "2x" "g") '(2 . "x")))
  (should-not (cibus--parse-amount "half" "serving"))
  (should-not (cibus--parse-amount "0" "g"))
  (should-not (cibus--parse-amount "2 bananas" "g"))
  (should-not (cibus--parse-amount "1/0" "g"))
  (should (equal (cibus--resolve-amount "2x" '(250 . "g")) '(500 . "g")))
  (should (equal (cibus--resolve-amount "300" '(250 . "g")) '(300 . "g")))
  (should (equal (cibus--resolve-amount "2" '(1 . "serving")) '(2 . "serving")))
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
          (salt (cibus-test--food "Salt" :per "100 g" :sodium 38758)))
      ;; Not logged before: 100 g.
      (cibus-test--answering '(:strings (""))
        (should (equal (cibus--read-amount oats) '(100 . "g"))))
      (cibus-log oats 1.5 "serving" "breakfast")
      ;; Logged before: as much as last time, or twice that.
      (cibus-test--answering '(:strings (""))
        (should (equal (cibus--read-amount oats) '(1.5 . "serving"))))
      (cibus-test--answering '(:strings ("2x"))
        (should (equal (cibus--read-amount oats) '(3 . "serving"))))
      (should (string-match-p "Quantity of .Rolled oats. \\[1.5 servings\\]"
                              (car cibus-test--prompts)))
      ;; Asked again: an amount not understood, and servings of a food
      ;; without them.
      (cibus-test--answering '(:strings ("2 bananas" "1 s" "5 g"))
        (should (equal (cibus--read-amount salt) '(5 . "g")))))))

(ert-deftest cibus-test-usual-amount ()
  "A food is logged as last time, or as `cibus-default-amount' says."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
          (rice (cibus-test--food "Rice" :per "100 g" :kcal 360)))
      (should (equal (cibus--usual-amount oats) '(100 . "g")))
      (let ((cibus-default-amount '(1 . "serving")))
        (should (equal (cibus--usual-amount oats) '(1 . "serving")))
        ;; No serving size: 100 g whatever it says.
        (should (equal (cibus--usual-amount rice) '(100 . "g"))))
      (cibus-log rice 75 "g" "lunch")
      (cibus-log rice 80 "g" "dinner")
      (should (equal (cibus--usual-amount rice) '(80 . "g")))
      ;; An ingredient's amount is that of recipes, not of the diary.
      (should (equal (cibus--ingredient-amount rice) '(100 . "g"))))))

;;; The schema

(defun cibus-test--column (role name)
  "Return column NAME of the table playing ROLE."
  (cl-find-if (lambda (c) (eq (plist-get c :name) name))
              (plist-get (tabularium-get-schema (cibus--table role)) :columns)))

(defun cibus-test--file-text (file)
  "Return the text of FILE, without the line saying when it was written."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (delete-matching-lines "^;; Last modified: ")
    (buffer-string)))

(ert-deftest cibus-test-database-create ()
  "The schema written uses formulas only, follows the options, and reads back."
  (cibus-test--with-database
    (let ((schema-file (tabularium-schema-file db)))
      (should (file-exists-p db))
      (should (member "cibus_intake" (tabularium-database-tables db)))
      (should (equal cibus-database (abbreviate-file-name db)))
      ;; Every computed column is a formula, and none is SQL.
      (dolist (role '(foods recipes recipe-items intake))
        (dolist (column (plist-get (tabularium-get-schema (cibus--table role)) :columns))
          (when (plist-get column :computed)
            (should (eq (car-safe (plist-get column :computed)) 'tabularium-compute)))))
      (should-not (string-match-p "(:sql\\|SELECT" (cibus-test--file-text schema-file)))
      ;; Every nutrient is a column; those not shown day to day are hidden.
      (should (= (length (cibus--nutrients)) (length cibus-nutrients)))
      (should-not (plist-get (cibus-test--column 'intake 'fiber) :hidden))
      (should (plist-get (cibus-test--column 'intake 'iron) :hidden))
      ;; A food keeps what its label gives, sodium and salt alike.
      (should-not (plist-get (cibus-test--column 'foods 'sodium) :computed))
      (should-not (plist-get (cibus-test--column 'foods 'salt) :computed))
      (should (equal (plist-get (cibus-test--column 'foods 'label) :default) "us"))
      (should (equal (plist-get (cibus-test--column 'foods 'per) :default) "serving"))
      (should (equal (plist-get (cibus-test--column 'recipe-items 'unit) :default) "g"))
      (should (equal (mapcar (lambda (c) (plist-get c :name))
                             (cdr (plist-get (tabularium-get-schema (cibus--table 'daily)) :columns)))
                     '(logged_day sum_kcal sum_protein sum_carbs sum_fat sum_fiber
                                    sum_sodium)))
      ;; Written again from what was read, the file is the same.
      (let ((written (cibus-test--file-text schema-file)))
        (tabularium-save-schema-file (cibus--table 'foods))
        (should (equal (cibus-test--file-text schema-file) written)))
      ;; Not over a database there already.
      (should-error (cibus-database-create db) :type 'user-error))))

(ert-deftest cibus-test-database-create-refusals ()
  "A table name taken, or a Tabularium without what the schema needs, is refused."
  (let ((tabularium-schemata (list (list "cibus_goals" :file "/tmp/other.db"
                                         :columns '((:name id :type integer :pk t)))))
        (dir (make-temp-file "cibus-test" t)))
    (unwind-protect
        (progn
          ;; Declined to close the database that has it.
          (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
            (should-error (cibus-database-create (expand-file-name "n.db" dir))
                          :type 'user-error))
          (should-not (file-exists-p (expand-file-name "n.schema.el" dir))))
      (delete-directory dir t)))
  (let ((tabularium-compute-operators
         (seq-remove (lambda (op) (eq (car op) 'sum-expr)) tabularium-compute-operators)))
    (should-error (cibus--check-tabularium) :type 'user-error)))

;;; The database Cibus works on

(ert-deftest cibus-test-designated-database ()
  "Cibus works on `cibus-database' alone, whatever database took its tables' names."
  (cibus-test--with-database
    (let ((trial (expand-file-name "trial.db" dir))
          (oats (cibus-test--food "Oats" :per "100 g" :kcal 380)))
      ;; A database to try Cibus out, made after, its tables named alike:
      ;; it takes the names, the other closed as it is made.
      (let ((cibus-database trial))
        (cibus-database-create trial)
        (cibus-test--food "Trial food" :per "100 g" :kcal 1))
      (should (equal (tabularium-schema-database (cibus--table 'foods)) trial))
      ;; On `cibus-database' again: the trial database is closed, and
      ;; the tables read are its own.
      (should (equal (mapcar (lambda (r) (alist-get 'name r)) (cibus--rows 'foods "1 = 1"))
                     '("Oats")))
      (should (cibus--same-file-p (tabularium-schema-database (cibus--table 'foods)) db))
      (should-not (tabularium-database-tables trial))
      (cibus-log oats 50 "g" "breakfast")
      (should (equal (cibus-test--entries '(food amount)) '(("Oats" 50))))
      ;; Viewed there, the trial database taking the names in between.
      (let ((cibus-database trial))
        (cibus--ensure-loaded))
      ;; A form of the trial database's foods is none of Cibus's.
      (should-not (cibus--role-of (cibus--table 'foods)))
      ;; Both databases are listed in the registry under `intake'.
      ;; Whichever of them Tabularium opens by that name, the view shows
      ;; the database Cibus works on, or says why it cannot: never the
      ;; other in its place.
      (dolist (designated (list db trial))
        (let ((cibus-database designated))
          (condition-case err
              (progn
                (cibus-database-view)
                (with-current-buffer (window-buffer (selected-window))
                  (should (equal (tabularium-current-table)
                                 (cibus--table 'intake)))
                  (should (cibus--same-file-p (tabularium-schema-database) designated))))
            (user-error
             (should (string-match-p "registry lists under that name" (cadr err)))))))
      ;; And the tables are the designated database's again at once.
      (should (equal (mapcar (lambda (r) (alist-get 'name r)) (cibus--rows 'foods "1 = 1"))
                     '("Oats")))
      (should (eq (cibus--role-of (cibus--table 'foods)) 'foods)))))

(ert-deftest cibus-test-database-view ()
  "The nutrition database is shown in Tabularium, the one open before closed."
  (cibus-test--with-database
    (let ((notes (expand-file-name "notes.db" dir)))
      (tabularium-define-schema "notes" :file notes
                                :columns '((:name id :type integer :pk t)
                                           (:name text :type text)))
      (tabularium-open-table "notes" t)
      (should (cibus--same-file-p (tabularium-schema-database "notes") notes))
      (cibus-database-view)
      (should-not (tabularium-get-schema "notes"))
      (with-current-buffer (window-buffer (selected-window))
        (should (equal (tabularium-current-table) (cibus--table 'intake)))
        (should (cibus--same-file-p (tabularium-schema-database) db)))
      ;; With a prefix argument, the table is asked for.
      (cibus-test--answering '(:choices ("foods"))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'cibus-database-view)))
      (with-current-buffer (window-buffer (selected-window))
        (should (equal (tabularium-current-table) (cibus--table 'foods)))))))

;;; What a food's label gives

(ert-deftest cibus-test-labels-count-alike ()
  "Sodium and salt stand in for each other, and carbohydrate counts as the standard does."
  (cibus-test--with-database
    (let ((soup (cibus-test--food "Soup" :label "us" :per "100 g" :kcal 40 :sodium 400
                                  :carbs 8 :fiber 2))
          (bread (cibus-test--food "Brot" :label "eu" :per "100 g" :kcal 250 :salt 1.2
                                   :carbs 45 :fiber 6))
          (both (cibus-test--food "Both" :label "us" :per "100 g" :kcal 10 :sodium 100
                                  :salt 0.5)))
      (cibus-log soup 100 "g" "lunch")
      (cibus-log bread 100 "g" "lunch")
      (cibus-log both 100 "g" "lunch")
      (should (equal (cibus-test--entries '(food sodium salt carbs))
                     ;; A label of the European Union does not count fiber
                     ;; as carbohydrate; one of the United States does.
                     '(("Soup" 400 1 8) ("Brot" 480 1.2 51) ("Both" 100 0.5 nil))))))
  (let ((cibus-label-standard 'eu))
    (cibus-test--with-database
      (let ((cereal (cibus-test--food "Cereal" :label "us" :per "serving" :serving_g 30
                                      :kcal 110 :carbs 24 :fiber 4)))
        (cibus-log cereal 30 "g" "breakfast")
        (should (equal (cibus-test--entries '(carbs)) '((20))))))))

(ert-deftest cibus-test-servings ()
  "A food is given per serving or per 100 g, and eaten by the serving or the gram."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving"
                                  :serving_g 40 :kcal 150 :protein 5 :sodium 0 :iron 1.8))
          (lentils (cibus-test--food "Lentils, dry" :per "100 g" :kcal 352 :protein 24.6))
          (bread (cibus-test--food "Bread" :per "100 g" :serving_g 30 :kcal 250))
          (day (encode-time (list 0 0 12 28 10 2026))))
      (cibus-log oats 1.5 "serving" "breakfast" day)
      (cibus-log lentils 50 "g" "lunch" day)
      (cibus-log bread 2 "serving" "dinner" day)
      (cibus-log oats 20 "g" "snack(s)" day)
      (should-error (cibus-log lentils 1 "serving" "lunch" day) :type 'user-error)
      (let ((rows (cibus--rows 'intake "1 = 1")))
        (should (equal (mapcar (lambda (r) (cibus--round (alist-get 'grams r))) rows)
                       '(60 50 60 20)))
        (should (equal (mapcar (lambda (r) (cibus--round (alist-get 'kcal r))) rows)
                       '(225 176 150 75)))
        (should (= (alist-get 'iron (car rows)) 2.7))
        (should (= (alist-get 'salt (car rows)) 0)))
      (should (equal (cibus--amount-text 1 "serving") "1 serving"))
      (should (equal (cibus--amount-text 1.5 "serving") "1.5 servings"))
      (should (equal (cibus--amount-text 1500 "g") "1,500 g")))))

;;; Scanning

(ert-deftest cibus-test-scan ()
  "Barcodes are logged as much as last time, new ones from Open Food Facts at 100 g."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let* ((code (cibus-test--gtin "081234567890"))
             (yogurt (cibus-test--food "Greek yogurt" :brand "Fage" :barcode code
                                       :per "serving" :serving_g 170 :kcal 90)))
        (cibus-log yogurt 1 "serving" "breakfast")
        ;; Logged as last time, unasked, as `cibus-ask-amount' can say;
        ;; a product added from Open Food Facts brings its brand.
        (let ((cibus-ask-amount 'never))
          (cibus-test--answering `(:strings (,code ,(concat "2x " code) "3017624010701"
                                                   "3017624010702" ,(concat "1.5 s " code) ""))
            (cibus-scan)))
        (should (equal (cibus-test--entries '(food amount unit kcal))
                       '(("Greek yogurt (Fage)" 1 "serving" 90)
                         ("Greek yogurt (Fage)" 1 "serving" 90)
                         ("Greek yogurt (Fage)" 2 "serving" 180)
                         ;; New to the diary: 100 g.
                         ("Nutella (Ferrero)" 100 "g" 539)
                         ("Greek yogurt (Fage)" 1.5 "serving" 135))))
        ;; Each prompt after the first says what was logged, or why not.
        (let ((prompts (reverse cibus-test--prompts)))
          (should (equal (car prompts) "Barcode: "))
          (should (string-match-p "\\`Logged .Greek yogurt (Fage). (1 serving)\\.  Barcode, or RET to stop: "
                                  (nth 1 prompts)))
          (should (string-match-p "\\`Logged .Nutella (Ferrero). (100 g)\\." (nth 3 prompts)))
          (should (string-match-p "\\`Invalid barcode: 3017624010702\\." (nth 4 prompts))))
        ;; Asked about once, the second time it is a food.
        (should (= 1 (length asked)))
        (should (equal (alist-get 'barcode (cibus--row 'foods (car (cibus--food-with-barcode
                                                                     "3017624010701"))))
                       "3017624010701"))))))

(ert-deftest cibus-test-scan-from-label ()
  "A product Open Food Facts lacks is entered from its label, then logged."
  (cibus-test--with-database
    ;; The meal asked for.
    (setq cibus-meal-by-hour nil)
    (cibus-test--with-off `(("4006381333931" 200 ,cibus-test--no-facts))
      (let ((unknown (cibus-test--gtin "400000000000"))
            (fill (lambda (values)
                    (with-current-buffer (cibus-test--form)
                      (dolist (cell values)
                        (cibus--form-set (car cell) (cdr cell)))
                      (cibus-food-form-log)))))
        ;; Not in Open Food Facts at all: the form opens on the barcode,
        ;; and asks nothing.
        (cibus-test--answering `(:strings (,unknown))
          (cibus-scan))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'barcode) unknown)))
        (funcall fill '((name . "Almond butter") (brand . "Kirkland") (serving_quantity . "32")
                        (kcal . "190") (potassium . "230")))
        ;; Saved, it is logged as any food is: how much, then the meal.
        (cibus-test--answering '(:strings ("") :choices ("lunch"))
          (cibus-test--after-form))
        (should (string-match-p "Quantity of .Almond butter (Kirkland). \\[100 g\\]"
                                (cadr cibus-test--prompts)))
        (should (string-match-p "Meal" (car cibus-test--prompts)))
        (should (equal (cibus-test--entries '(food amount unit kcal meal))
                       '(("Almond butter (Kirkland)" 100 "g" 593.75 "lunch"))))
        ;; Its facts not in Open Food Facts: the form opens on what is.
        (cibus-test--answering '(:strings ("4006381333931"))
          (cibus-scan))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'name) "Granola bar"))
          (should (equal (tabularium-form-value 'brand) "Corner Store"))
          (should (equal (tabularium-form-value 'serving_quantity) 40)))
        (funcall fill '((per . "serving") (kcal . "200")))
        (cibus-test--answering '(:strings ("1 s") :choices ("snack(s)"))
          (cibus-test--after-form))
        (should (equal (car (last (cibus-test--entries '(food amount unit kcal meal))))
                       '("Granola bar (Corner Store)" 1 "serving" 200 "snack(s)")))
        ;; An amount typed before the barcode is the one offered.
        (cibus-test--answering `(:strings (,(concat "2x " (cibus-test--gtin "400000000002"))))
          (cibus-scan))
        (funcall fill '((name . "Pretzels") (serving_unit . "oz") (serving_quantity . "1")
                        (kcal . "110")))
        (cibus-test--answering '(:strings ("") :choices ("snack(s)"))
          (cibus-test--after-form))
        (should (string-match-p "\\[200 g\\]" (cadr cibus-test--prompts)))
        (should (equal (car (last (cibus-test--entries '(food amount unit))))
                       '("Pretzels" 200 "g")))
        ;; Quitting what is asked keeps the food, and logs nothing.
        (cibus-test--answering `(:strings (,(cibus-test--gtin "400000000003")))
          (cibus-scan))
        (funcall fill '((name . "Crackers") (serving_quantity . "30") (kcal . "130")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (signal 'quit nil))))
          (cibus-test--after-form))
        (should (cibus--rows 'foods "name = 'Crackers'"))
        (should (= 3 (length (cibus-test--entries))))
        ;; A form canceled logs nothing.
        (cibus-test--answering `(:strings (,(cibus-test--gtin "400000000001")))
          (cibus-scan))
        (with-current-buffer (cibus-test--form)
          (tabularium-form-cancel))
        (cibus-test--answering '()
          (cibus-test--after-form))
        (should-not cibus-test--prompts)
        (should (= 3 (length (cibus-test--entries))))))))

;;; Adding again

(ert-deftest cibus-test-add ()
  "A food is found by name, the latest first, and logged as last time."
  (cibus-test--with-database
    (let* ((cibus-ask-amount 'new-and-recipes)
           (oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "serving"
                                   :serving_g 40 :kcal 150))
           (rice (cibus-test--food "Rice" :per "100 g" :kcal 360))
           (cocoa (cibus-test--food "Cocoa" :per "100 g" :kcal 400))
           (candidates nil)
           (notes nil))
      (cibus-log oats 1.5 "serving" "breakfast" (time-subtract nil (* 2 86400)))
      (cibus-log rice 80 "g" "lunch")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (let ((annotate (completion-metadata-get
                                    (completion-metadata "" collection nil)
                                    'annotation-function)))
                     (setq candidates (all-completions "" collection))
                     (setq notes (mapcar (lambda (c)
                                           (string-trim (substring-no-properties
                                                         (funcall annotate c))))
                                         candidates)))
                   "Rolled oats | Bob's")))
        (cibus-log-food (cibus--read-food "Add food: ")))
      (should (equal candidates '("Rice" "Rolled oats | Bob's" "Cocoa")))
      (should (equal notes '("80 g · 288 kcal · today"
                             "1.5 servings · 225 kcal · 2 days ago"
                             "100 g · 400 kcal · new")))
      (should (equal (car (last (cibus-test--entries)))
                     '("Rolled oats (Bob's)" 1.5 "serving" 225)))
      ;; Asked, with as much as last time by default.
      (let ((cibus-meal-by-hour nil))
        (cibus-test--answering '(:strings ("") :choices ("snack(s)"))
          (cibus-log-food cocoa t)))
      (should (equal (car (last (cibus-test--entries '(food amount meal))))
                     '("Cocoa" 100 "snack(s)")))
      ;; Typed, not completed, and naming one food.
      (cibus-test--answering '(:choices ("Coc"))
        (should (= (cibus--read-food "Add food: ") cocoa)))
      ;; A name no food has: entered from its label, then logged.
      (progn
        (cibus-test--answering '(:choices ("Skyr" "Custom"))
          (cibus-log-food (cibus--read-food "Add food: " nil (cibus--log-then nil))))
        (should (string-match-p "No food named .Skyr." (car cibus-test--prompts)))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'name) "Skyr"))
          (cibus--form-set 'per "100 g")
          (cibus--form-set 'kcal "60")
          (cibus-food-form-log)))
      (let ((cibus-meal-by-hour nil))
        (cibus-test--answering '(:strings ("150") :choices ("snack(s)"))
          (cibus-test--after-form)))
      (should (equal (car (last (cibus-test--entries))) '("Skyr" 150 "g" 90)))
      ;; Or neither.
      (cibus-test--answering '(:choices ("Kefir" "Cancel"))
        (should-error (cibus--read-food "Add food: ") :type 'user-error))
      ;; A food not logged before has its amount asked for, unless told not to.
      (let ((bread (cibus-test--food "Bread" :per "100 g" :kcal 250))
            (jam (cibus-test--food "Jam" :per "100 g" :kcal 240)))
        (cibus-test--answering '(:strings ("60"))
          (cibus-log-food bread))
        (should (string-match-p "Quantity of .Bread. \\[100 g\\]" (car cibus-test--prompts)))
        ;; Then as last time, unasked.
        (cibus-log-food bread)
        (let ((cibus-ask-amount 'never))
          (cibus-log-food jam))
        ;; Always, as by default, as much as last time offered.
        (let ((cibus-ask-amount 'always))
          (cibus-test--answering '(:strings (""))
            (cibus-log-food bread))
          (should (string-match-p "Quantity of .Bread. \\[60 g\\]" (car cibus-test--prompts))))
        (should (equal (last (cibus-test--entries '(food amount)) 4)
                       '(("Bread" 60) ("Bread" 60) ("Jam" 100) ("Bread" 60))))))))

;;; Entering a food from its label

(defun cibus-test--field-names ()
  "Return the names of this form's nutrient fields, in order."
  (seq-filter (lambda (n) (assq n cibus-nutrients))
              (mapcar (lambda (c) (plist-get c :name)) (tabularium-form-fields))))

(ert-deftest cibus-test-new-food-us ()
  "A food is entered as a label of the United States gives it, asking nothing."
  (cibus-test--with-database
    (cibus-test--answering '()
      (cibus-new-food 'us))
    ;; The form is left to be filled as any form is.
    (should-not cibus-test--prompts)
    (with-current-buffer (cibus-test--form)
      (should cibus-food-form-mode)
      (should (equal (seq-take (cibus-test--field-names) 15) cibus--us-label-order))
      (should (equal (plist-get (cl-find 'carbs (tabularium-form-fields)
                                         :key (lambda (c) (plist-get c :name)))
                                :label)
                     "Total carbohydrate (g)"))
      (should (equal (plist-get (cl-find 'vitamin_d (tabularium-form-fields)
                                         :key (lambda (c) (plist-get c :name)))
                                :label)
                     "Vitamin D (μg)"))
      (should (string-match-p "\n\n  L Log +C-c C-l US/EU label\n" (buffer-string)))
      (should (string-match-p "Calories (kcal)" (buffer-string)))
      (dolist (cell '((name . "Peanut butter") (brand . "Smucker's") (serving_unit . "tbsp")
                      (serving_quantity . "2") (density . "1.07") (kcal . "190")
                      (sodium . "140") (potassium . "200")))
        (cibus--form-set (car cell) (cdr cell)))
      ;; Headed by its name and serving, no more.
      (should (equal (cibus--food-header) "  Peanut butter (Smucker's), 2 tbsp (32.1 g)"))
      (tabularium-form-render)
      (should-not (string-match-p "Preview" (buffer-string)))
      (tabularium-form-submit))
    (let ((food (car (cibus--rows 'foods "name = 'Peanut butter'"))))
      (should (equal (alist-get 'label food) "us"))
      (should (equal (alist-get 'per food) "serving"))
      (should (= (alist-get 'serving_g food) 32.1))
      (should (= (alist-get 'basis_g food) 32.1))
      (should (= (alist-get 'sodium food) 140))
      (should (= (alist-get 'potassium food) 200)))))

(ert-deftest cibus-test-new-food-eu ()
  "Switched to a label of the European Union, the form is laid out as one."
  (cibus-test--with-database
    (cibus-new-food 'us)
    (with-current-buffer (cibus-test--form)
      (cibus-food-form-toggle-label)
      (should (equal (tabularium-form-value 'label) "eu"))
      ;; Per 100 g, as such a label is, unless set otherwise.
      (should (equal (tabularium-form-value 'per) "100 g"))
      (should (equal (seq-take (cibus-test--field-names) 12) cibus--eu-label-order))
      (should (string-match-p "of which saturates (g)" (buffer-string)))
      (should (string-match-p "C-c C-l US/EU label" (buffer-string)))
      (dolist (cell '((name . "Vollkornbrot") (serving_quantity . "50") (kcal . "220")
                      (fat . "1.5") (carbs . "38") (fiber . "8") (protein . "7")
                      (salt . "1.1")))
        (cibus--form-set (car cell) (cdr cell)))
      (tabularium-form-submit))
    (let ((bread (car (cibus--rows 'foods "name = 'Vollkornbrot'"))))
      (should (equal (alist-get 'label bread) "eu"))
      (should (= (alist-get 'serving_g bread) 50))
      (should (= (alist-get 'salt bread) 1.1))
      (should (cibus--blank-p (alist-get 'sodium bread)))
      (cibus-log (alist-get 'food_id bread) 100 "g" "lunch")
      ;; Sodium from its salt, and carbohydrate with its fiber.
      (should (equal (cibus-test--entries '(sodium carbs)) '((440 46)))))))

(ert-deftest cibus-test-food-form ()
  "A barcode fills a food's form, and a food per serving needs its serving."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (cibus--open 'foods)
      (tabularium-entry-form)
      (with-current-buffer (cibus-test--form)
        (should (equal (tabularium-form-value 'per) "serving"))
        (should (cibus--required 'serving_quantity (tabularium-form-values)))
        (tabularium-form-change-value 'barcode "3017624010701")
        (should (equal (tabularium-form-value 'name) "Nutella"))
        (should (equal (tabularium-form-value 'source) "off"))
        (should (equal (tabularium-form-value 'per) "100 g"))
        (should (equal (tabularium-form-value 'serving_unit) "g"))
        (should (= (tabularium-form-value 'serving_quantity) 15))
        (should (= (tabularium-form-value 'kcal) 539))
        (should-not (cibus--required 'serving_quantity (tabularium-form-values)))
        (tabularium-form-submit))
      (should (car (cibus--food-with-barcode "3017624010701")))
      (should (= (cibus--food-serving (car (cibus--food-with-barcode "3017624010701"))) 15))
      ;; Per serving, without its size: refused.
      (tabularium-entry-form)
      (with-current-buffer (cibus-test--form)
        (setf (tabularium-form-value 'name) "Bread")
        (setf (tabularium-form-value 'kcal) "80")
        (should-error (tabularium-form-submit) :type 'user-error)
        (tabularium-form-change-value 'serving_quantity "32")
        (tabularium-form-submit))
      (should (= (alist-get 'basis_g (car (cibus--rows 'foods "name = 'Bread'"))) 32)))))

(ert-deftest cibus-test-intake-form ()
  "An intake form starts on the meal of the hour, and its food's usual amount."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
            (water (cibus-test--food "Water" :per "100 g" :kcal 0)))
        (cibus-log oats 1.5 "serving" "breakfast")
        (cibus--open 'intake)
        (tabularium-entry-form)
        (with-current-buffer (cibus-test--form)
          (should (member (tabularium-form-value 'meal)
                          '("breakfast" "lunch" "dinner" "snack(s)")))
          (should-not (tabularium-form-edited-p))
          (tabularium-form-change-value 'food_id (number-to-string oats))
          (should (equal (tabularium-form-value 'amount) "1.5"))
          (should (equal (tabularium-form-value 'unit) "serving"))
          ;; Another food, while the amount is the one Cibus gave.
          (tabularium-form-change-value 'food_id (number-to-string water))
          (should (equal (tabularium-form-value 'amount) "100"))
          (should (equal (tabularium-form-value 'unit) "g"))
          ;; An amount typed is kept.
          (tabularium-form-change-value 'amount "250")
          (tabularium-form-change-value 'food_id (number-to-string oats))
          (should (equal (tabularium-form-value 'amount) "250"))
          (should (equal (tabularium-form-value 'unit) "g"))
          ;; A serving of a food without one is refused.
          (tabularium-form-change-value 'food_id (number-to-string water))
          (tabularium-form-change-value 'unit "serving")
          (should-error (tabularium-form-submit) :type 'user-error)
          (tabularium-form-change-value 'unit "g")
          ;; A barcode names a food, adding it first when it is new.
          (tabularium-form-change-value 'food_id "3017624010701")
          (let ((nutella (car (cibus--food-with-barcode "3017624010701"))))
            (should (equal (tabularium-form-value 'food_id)
                           (number-to-string nutella))))
          (tabularium-form-render)
          (should (string-match-p "Nutella | Ferrero" (buffer-string)))
          ;; One Open Food Facts lacks: the foreign key is left as it was.
          (let ((before (tabularium-form-value 'food_id)))
            (tabularium-form-change-value 'food_id (cibus-test--gtin "400000000000"))
            (should (equal (tabularium-form-value 'food_id) before))))))))

(ert-deftest cibus-test-new-food-logged ()
  "A food entered from its label in a daily buffer is logged, and in a recipe goes in."
  (cibus-test--with-database
    ;; The meal asked for.
    (setq cibus-meal-by-hour nil)
    (let ((yesterday (time-subtract (cibus--noon) 86400)))
      (with-current-buffer (cibus-daily yesterday)
        (call-interactively #'cibus-new-food))
      (with-current-buffer (cibus-test--form)
        (should-not (string-match-p "Saved, it is logged" (buffer-string)))
        (cibus--form-set 'name "Kefir")
        (cibus--form-set 'per "100 mL")
        (cibus--form-set 'kcal "41")
        (tabularium-form-render)
        ;; Its name, at the head of the form, and its serving when it has one.
        (should (string-match-p "\n\n  Kefir\n" (buffer-string)))
        (cibus--form-set 'serving_unit "cup")
        (cibus--form-set 'serving_quantity "1")
        (tabularium-form-render)
        (should (string-match-p "\n\n  Kefir, 1 cup (240 g)\n" (buffer-string)))
        (cibus-food-form-log))
      ;; How much, then the meal, as for any food logged.
      (cibus-test--answering '(:strings ("250 ml") :choices ("breakfast"))
        (cibus-test--after-form))
      (should (equal (cibus-test--entries '(logged meal food amount unit kcal))
                     `((,(cibus--date yesterday) "breakfast" "Kefir" 250 "g" 102.5))))
      ;; From a recipe's buffer, into the recipe.
      (let ((recipe (cibus--insert 'recipes '((name . "Soup") (created_on . "2026-10-28")))))
        (cibus-recipe-show recipe)
        (with-current-buffer "*Cibus Recipe*"
          (call-interactively #'cibus-new-food))
        (with-current-buffer (cibus-test--form)
          (cibus--form-set 'name "Stock")
          (cibus--form-set 'per "100 g")
          (cibus--form-set 'kcal "10")
          (tabularium-form-render)
          (should (string-match-p "\n\n  L Add +C-c C-l US/EU label" (buffer-string)))
          (cibus-food-form-log))
        (cibus-test--answering '(:strings ("500"))
          (cibus-test--after-form))
        (should (string-match-p "Stock +500 g +50 kcal" (cibus-test--text "*Cibus Recipe*"))))
      ;; Saved alone, from a daily buffer, only the food.
      (with-current-buffer (cibus-daily yesterday)
        (call-interactively #'cibus-new-food))
      (with-current-buffer (cibus-test--form)
        (cibus--form-set 'name "Broth")
        (cibus--form-set 'per "100 g")
        (cibus--form-set 'kcal "5")
        (tabularium-form-submit))
      (cibus-test--answering '()
        (cibus-test--after-form))
      (should (cibus--rows 'foods "name = 'Broth'"))
      (should (= 1 (length (cibus-test--entries))))
      ;; Anywhere else, only the food.
      (with-temp-buffer
        (call-interactively #'cibus-new-food))
      (with-current-buffer (cibus-test--form)
        (cibus--form-set 'name "Tea")
        (cibus--form-set 'per "100 mL")
        (cibus--form-set 'kcal "1")
        (tabularium-form-submit))
      (cibus-test--answering '()
        (cibus-test--after-form))
      (should-not cibus-test--prompts)
      (should (cibus--rows 'foods "name = 'Tea'"))
      (should (= 1 (length (cibus-test--entries)))))))

(ert-deftest cibus-test-density ()
  "A food measured by volume is weighed at its density, and an amount can be a volume."
  (should (equal (cibus--parse-amount "250 ml" "g") '(250 . "ml")))
  (should (equal (cibus--parse-amount "0.5 l" "g") '(500.0 . "ml")))
  (should (equal (cibus--parse-amount "2dl" "g") '(200 . "ml")))
  (should (equal (cibus--parse-amount "2 Tbsp." "g") '(30 . "ml")))
  (should (equal (cibus--parse-amount "1 fl oz" "g") '(30 . "ml")))
  (should (equal (cibus--parse-amount "1/2 cup" "g") '(120.0 . "ml")))
  (should (equal (cibus--parse-amount "1.5 kg" "serving") '(1500.0 . "g")))
  (should (equal (cibus--parse-amount "2 lbs" "g") '(907.18474 . "g")))
  (should-not (cibus--parse-amount "3 bananas" "g"))
  ;; A serving in a unit of its own: in grams, at the density by volume.
  (should (equal (cibus--serving-grams 1 "cup" nil) 240))
  (should (equal (cibus--round (cibus--serving-grams 1 "cup" 1.03)) 247.2))
  (should (equal (cibus--round (cibus--serving-grams 2 "tbsp" 0.92)) 27.6))
  (should (equal (cibus--serving-grams 1 "oz" 0.5) 28.349523125))
  (should (equal (cibus--serving-grams 30 "" nil) 30))
  (should-not (cibus--serving-grams "" "g" nil))
  (should (equal (cibus--serving-text 2 "tbsp" 32) "2 tbsp (32 g)"))
  (should (equal (cibus--serving-text 30 "g" 30) "30 g"))
  (should-not (cibus--serving-text "" "g" nil))
  (cibus-test--with-database
    (let ((milk (cibus-test--food "Milk" :per "100 mL" :density 1.03 :kcal 64))
          (juice (cibus-test--food "Juice" :per "100 mL" :kcal 45))
          (oil (cibus-test--food "Olive oil" :per "100 g" :density 0.92 :kcal 884))
          (cream (cibus-test--food "Cream" :per "serving" :serving_quantity 1
                                   :serving_unit "tbsp" :density 1.0 :kcal 50)))
      ;; 100 mL of milk weighs 103 g, and has its 64 kcal.
      (cibus-log milk 103 "g" "breakfast")
      ;; A volume is weighed: at the food's density, or as water.
      (cibus-test--answering '(:strings ("250 ml" "250 ml" "1 tbsp"))
        (should (equal (cibus--read-amount milk) '(257.5 . "g")))
        (should (equal (cibus--read-amount juice) '(250 . "g")))
        (should (equal (cibus--read-amount oil) '(13.8 . "g"))))
      (cibus-log milk 257.5 "g" "breakfast")
      (cibus-log juice 250 "g" "breakfast")
      (cibus-log oil 13.8 "g" "dinner")
      ;; A serving of a tablespoon: 15 g, worked out and kept.
      (should (= (cibus--food-serving cream) 15))
      (should (= (alist-get 'serving_g (cibus--row 'foods cream)) 15))
      (cibus-log cream 2 "serving" "dinner")
      (should (equal (cibus-test--entries '(food amount kcal))
                     '(("Milk" 103 64) ("Milk" 257.5 160) ("Juice" 250 112.5)
                       ("Olive oil" 13.8 121.99) ("Cream" 2 100))))
      ;; Changed by Cibus, the grams follow; changed behind its back, as
      ;; in a view, they are caught up with before a Cibus buffer is drawn.
      (cibus--update 'foods cream '((density . 1.2)))
      (should (= (alist-get 'serving_g (cibus--row 'foods cream)) 18))
      (cibus--with-table 'foods
        (tabularium-db-execute (tabularium-connection)
                               (format "UPDATE %s SET serving_quantity = 2 WHERE food_id = ?"
                                       (cibus--sql-table 'foods))
                               (list cream)))
      (cibus-daily)
      (should (= (alist-get 'serving_g (cibus--row 'foods cream)) 36)))
    ;; The form: density shown only for a food measured by volume, and
    ;; the serving's grams worked out from its unit, in the head of the
    ;; form and once it is saved.
    (cibus-new-food 'us)
    (with-current-buffer (cibus-test--form)
      (cibus--form-set 'name "Soy milk")
      (tabularium-form-render)
      (let ((names (mapcar (lambda (c) (plist-get c :name)) (tabularium-form-fields))))
        (should-not (memq 'density names))
        (should-not (memq 'serving_g names))
        (should (< (cl-position 'serving_unit names) (cl-position 'serving_quantity names))))
      (should (equal (tabularium-form-value 'serving_unit) "g"))
      (tabularium-form-change-value 'serving_unit "cup")
      (tabularium-form-change-value 'serving_quantity "1")
      (tabularium-form-render)
      (should (memq 'density (mapcar (lambda (c) (plist-get c :name))
                                     (tabularium-form-fields))))
      (tabularium-form-change-value 'density "1.02")
      (should (equal (cibus--food-header) "  Soy milk, 1 cup (244.8 g)"))
      (cibus--form-set 'kcal "100")
      (tabularium-form-submit))
    (should (= (alist-get 'serving_g (car (cibus--rows 'foods "name = 'Soy milk'"))) 244.8))))

;;; Recipes

(defun cibus-test--stew ()
  "Add the foods, vessel, and ingredients of a lentil stew; return its recipe.
It weighs 1,600 g raw and as much cooked, and makes eight servings."
  (let* ((lentils (cibus-test--food "Lentils, dry" :per "100 g" :kcal 352 :fat 1.1
                                    :sodium 6 :carbs 63.4 :fiber 10.7 :protein 24.6
                                    :iron 6.5))
         (tomatoes (cibus-test--food "Crushed tomatoes" :per "serving" :serving_g 62
                                     :kcal 20 :fat 0 :sodium 125 :carbs 4 :fiber 1
                                     :protein 1))
         (water (cibus-test--food "Water" :per "100 g" :kcal 0))
         (pot (cibus--insert 'vessels '((name . "Dutch oven") (tare_g . 4800))))
         (recipe (cibus--insert 'recipes `((name . "Lentil stew") (created_on . "2026-10-28")
                                          (vessel_id . ,pot) (gross_g . 6400)
                                          (servings . 8)))))
    (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,lentils)
                                  (amount . 500) (unit . "g")))
    ;; Twelve servings of 62 g: 744 g.
    (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,tomatoes)
                                  (amount . 12) (unit . "serving")))
    (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,water)
                                  (amount . 356) (unit . "g")))
    recipe))

(ert-deftest cibus-test-recipe-values ()
  "A recipe comes to its ingredients per 100 g of what it weighs cooked."
  (cibus-test--with-database
    (let ((recipe (cibus--row 'recipes (cibus-test--stew))))
      (should (= (alist-get 'raw_g recipe) 1600))
      (should (= (alist-get 'total_g recipe) 1600))
      (should (= (alist-get 'serving_g recipe) 200))
      ;; 1,760 kcal of lentils and 240 of tomatoes, in 1,600 g.
      (should (= (alist-get 'kcal recipe) 125))
      ;; 123 g of protein and 12, and 30 mg of sodium and 1,500.
      (should (= (alist-get 'protein recipe) 8.4375))
      (should (= (alist-get 'sodium recipe) 95.625))
      (should (= (cibus--round (alist-get 'salt recipe)) 0.239))
      (should (= (alist-get 'iron recipe) 2.03125))
      ;; None of the ingredients gives it.
      (should (= (alist-get 'vitamin_c recipe) 0)))))

(ert-deftest cibus-test-recipe-workflow ()
  "A recipe is made, weighed, served, and eaten, its food kept up to date throughout."
  (cibus-test--with-database
    (let* ((lentils (cibus-test--food "Lentils, dry" :per "100 g" :kcal 352 :protein 24.6))
           (tomatoes (cibus-test--food "Crushed tomatoes" :per "serving" :serving_g 62
                                       :kcal 20 :protein 1))
           (water (cibus-test--food "Water" :per "100 g" :kcal 0))
           (recipe nil))
      (ignore lentils tomatoes water)
      (cibus-test--answering '(:strings ("Lentil stew" "500" "12 s" "356")
                               :choices ("Lentils, dry" "Crushed tomatoes" "Water"
                                         "<<DONE>>"))
        (setq recipe (call-interactively #'cibus-recipe-new)))
      ;; Not in the database until submitted.
      (should-not (cibus--recipe-food recipe))
      (cibus-recipe-submit recipe)
      (let ((food (cibus--recipe-food recipe)))
        ;; Not weighed: per 100 g of what went in, and named as it is.
        (should (equal (alist-get 'name food) "Lentil stew"))
        (should (= (alist-get 'kcal food) 125))
        (should (equal (alist-get 'source food) "recipe")))
      ;; Weighed in a new pot: 6,200 g with it, 4,800 g without.
      (with-current-buffer "*Cibus Recipe*"
        (cibus-test--answering '(:strings ("Dutch oven" "4800" "6.2 kg") :choices ("<<NEW>>"))
          (call-interactively #'cibus-recipe-weigh))
        (cibus-test--answering '(:strings ("7"))
          (call-interactively #'cibus-recipe-servings)))
      (let ((food (cibus--recipe-food recipe)))
        ;; 2,000 kcal in 1,400 g.
        (should (= (alist-get 'kcal food) 142.86))
        (should (= (alist-get 'serving_g food) 200))
        (should (= (alist-get 'serving_quantity food) 200))
        (should (equal (alist-get 'serving_unit food) "g"))
        ;; Logged from its buffer, how much asked for: 100 g the first
        ;; time by default, and a number alone in grams.
        (with-current-buffer "*Cibus Recipe*"
          (cibus-test--answering '(:strings ("150"))
            (call-interactively #'cibus-recipe-log))
          (should (string-match-p "Quantity of .Lentil stew. \\[100 g\\]"
                                  (car cibus-test--prompts))))
        (let ((cibus-meal-by-hour nil))
          (cibus-test--answering '(:strings ("250 g") :choices ("dinner"))
            (cibus-log-food (alist-get 'food_id food) t)))
        ;; Found by name, a recipe has its amount asked for too, as much
        ;; as last time by default.
        (cibus-test--answering '(:strings (""))
          (cibus-log-food (alist-get 'food_id food)))
        (should (string-match-p "\\[250 g\\]" (car cibus-test--prompts)))
        (should (equal (cibus-test--entries '(amount unit kcal))
                       ;; From the 142.86 kcal per 100 g the food keeps.
                       '((150 "g" 214.29) (250 "g" 357.15) (250 "g" 357.15))))
        (let ((text (cibus-test--text "*Cibus Recipe*")))
          (should (string-match-p (concat "Weight: +1,400 g "
                                          "(88% of the 1,600 g of its ingredients)")
                                  text))
          (should (string-match-p "Vessel: +Dutch oven" text))
          (should (string-match-p "Servings: +7, of 200 g each" text))
          (should (string-match-p "Logged: +650 g in 3 entries" text))
          ;; Weighed, it runs out: what is left is shown, and offered.
          (should (string-match-p "Remaining: +750 g of 1,400 g" text))
          (should (equal (plist-get (gethash "Lentil stew" (cdr (cibus--food-candidates))) :left)
                         750.0)))
        ;; Its weight cleared, it weighs what went in, and runs out no more.
        (with-current-buffer "*Cibus Recipe*"
          (cibus-test--answering '(:strings ("") :choices ("Dutch oven (4,800 g)"))
            (call-interactively #'cibus-recipe-weigh))
          (let ((text (cibus-test--text "*Cibus Recipe*")))
            (should (string-match-p "Weight: +1,600 g, that of its ingredients" text))
            (should-not (string-match-p "Remaining" text))))
        (should-not (plist-get (gethash "Lentil stew" (cdr (cibus--food-candidates))) :left))
        ;; The vessel is offered again, first, for the next recipe.
        (should (equal (cibus--vessel-text (car (cibus--query 'vessels "SELECT vessel_id, \
name, tare_g FROM vessels"))) "Dutch oven (4,800 g)"))))))

(ert-deftest cibus-test-recipe-edits ()
  "An ingredient's amount changed, taken out, and put back keeps the food up to date."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (cibus-recipe-submit recipe)
      (cibus-recipe-show recipe)
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 125))
      (cibus-test--goto "*Cibus Recipe*" "Lentils, dry")
      (with-current-buffer "*Cibus Recipe*"
        (cibus-test--answering '(:strings ("600"))
          (cibus-recipe-set-amount)))
      ;; 2,112 + 240 kcal in the 1,600 g weighed cooked.
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 147))
      (cibus-test--goto "*Cibus Recipe*" "Crushed tomatoes")
      (with-current-buffer "*Cibus Recipe*"
        (cibus-recipe-remove))
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 132))
      (with-current-buffer "*Cibus Recipe*"
        (cibus-recipe-undo))
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 147))
      (with-current-buffer "*Cibus Recipe*"
        (cibus-recipe-redo))
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 132))
      (with-current-buffer "*Cibus Recipe*"
        (cibus-recipe-undo))
      (should (= (alist-get 'kcal (cibus--recipe-food recipe)) 147))
      (should (string-match-p "Crushed tomatoes +12 servings"
                              (cibus-test--text "*Cibus Recipe*"))))))

(ert-deftest cibus-test-recipe-rename-and-food-form ()
  "A recipe renamed renames its food, which opens in its form."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (cibus-recipe-submit recipe)
      (cibus-recipe-show recipe)
      (with-current-buffer "*Cibus Recipe*"
        (cibus-test--answering '(:strings ("Lentil soup"))
          (call-interactively #'cibus-recipe-rename)))
      (let ((food (alist-get 'food_id (cibus--recipe-food recipe))))
        (should (equal (alist-get 'name (cibus--recipe-food recipe)) "Lentil soup"))
        (cibus-log food 250 "g" "dinner")
        (progn
          (cibus-edit-food food)
          (with-current-buffer (cibus-test--form)
            (should (equal tabularium-form-editing-id food))
            (should (string-match-p "Calories (kcal)" (buffer-string)))
            (tabularium-form-cancel)))
        (cibus-test--answering '(:choices ("Water"))
          (call-interactively #'cibus-edit-food))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'name) "Water"))
          (tabularium-form-cancel))))))

(ert-deftest cibus-test-recipe-finalize ()
  "A recipe submitted is a food per 100 g with its serving, not logged."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (cibus-recipe-submit recipe)
      (let ((food (cibus--recipe-food recipe)))
        (should (equal (alist-get 'name food) "Lentil stew"))
        (should (equal (alist-get 'source food) "recipe"))
        (should (equal (alist-get 'label food) "us"))
        (should (equal (alist-get 'per food) "100 g"))
        (should (= (alist-get 'serving_quantity food) 200))
        (should (= (alist-get 'serving_g food) 200))
        (should (= (alist-get 'kcal food) 125))
        (should (= (alist-get 'protein food) 8.44))
        (should (= (alist-get 'iron food) 2.03))
        ;; 95.625, to two places as a food keeps it.
        (should (= (alist-get 'sodium food) 95.62))
        (should (= (alist-get 'salt food) 0.239))
        ;; Shown day to day, and none: zero.  Not shown, and none: empty.
        (should (= (alist-get 'fat food) 0.344))
        (should (equal (alist-get 'vitamin_c food) ""))
        (should (cibus--recipe-current-p food (cibus--row 'recipes recipe))))
      ;; Not copied; copied from its buffer.
      (should-not kill-ring)
      (with-current-buffer (cibus-recipe-show recipe)
        (cibus-recipe-copy))
      (should (equal (car kill-ring)
                     (concat "Lentil stew, per 100 g (a serving is 200 g): "
                             "energy 125 kcal, fat 0.34 g, sodium 95.6 mg, "
                             "carbohydrate 22.8 g, fiber 4.1 g, protein 8.4 g, "
                             "iron 2.0 mg, salt 0.24 g")))
      (should-not (cibus-test--entries))
      ;; Once, however often it is submitted.
      (cibus-recipe-submit recipe)
      (should (= 1 (length (cibus--rows 'foods "recipe_id = ?" recipe))))
      ;; Recorded for undo, as a row entered by hand is.
      (cibus--with-table 'foods (tabularium-undo)))))

(ert-deftest cibus-test-recipe-refusals ()
  "A recipe with no ingredients, or a cooked weight under its vessel, is refused."
  (cibus-test--with-database
    (let* ((pot (cibus--insert 'vessels '((name . "Pot") (tare_g . 2000))))
           (recipe (cibus--insert 'recipes `((name . "Soup") (created_on . "2026-10-28")
                                            (vessel_id . ,pot) (gross_g . 1500))))
           (water (cibus-test--food "Water" :per "100 g" :kcal 0)))
      (should-error (cibus-recipe-submit recipe) :type 'user-error)
      (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,water)
                                    (amount . 500) (unit . "g")))
      (should-error (cibus-recipe-submit recipe) :type 'user-error)
      (should-not (cibus--recipe-food recipe))
      (should-error (cibus-recipe-weigh recipe pot 1900) :type 'user-error))))

(ert-deftest cibus-test-recipe-report ()
  "The recipe's buffer shows its weights, values, ingredients, and gaps."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew))
          (oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "serving" :serving_g 40
                                  :kcal 150 :protein 5 :carbs 27 :fiber "" :fat 2.5
                                  :sodium 0))
          (bread (cibus-test--food "Brot" :label "eu" :per "100 g" :kcal 250 :salt 1.2
                                   :carbs 45 :fiber 6 :protein 8 :fat 2)))
      (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,oats)
                                    (amount . 2) (unit . "serving")))
      (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,bread)
                                    (amount . 10) (unit . "g")))
      (cibus-recipe-submit recipe)
      (let ((text (cibus-test--text (cibus-recipe-show recipe))))
        (should (string-match-p "Recipe: Lentil stew" text))
        (should (string-match-p (concat "Weight: +1,600 g "
                                        "(95% of the 1,690 g of its ingredients)")
                                text))
        (should (string-match-p "Vessel: +Dutch oven" text))
        (should (string-match-p "Servings: +8, of 200 g each" text))
        (should (string-match-p "per 100 g +per 200 g" text))
        ;; 2,325 kcal in 1,600 g.
        (should (string-match-p "Energy (kcal) +145 +291$" text))
        (should (string-match-p "Crushed tomatoes +12 servings +240 kcal" text))
        (should (string-match-p "Rolled oats (Bob's) +2 servings +300 kcal" text))
        ;; Fiber is shown day to day and missing; the bread's salt stands
        ;; for its sodium, so it has no gap.
        (should (string-match-p "Rolled oats (Bob's): fiber$" text))
        (should-not (string-match-p "Brot: " text))
        (should (string-match-p "Food: +.Lentil stew.$" text))
        (should-not (string-match-p "Logged:" text))
        (should (string-match-p "Remaining: +1,600 g of 1,600 g" text))
        (should (string-match-p "\n  Nutrients\n" text))
        (should-not (string-match-p "^  Values$" text))
        ;; The keys the daily buffer has for its entries, then the recipe's own.
        (should (string-match-p "^  L Log +A Add +N New +S/0-9 Scan +/ Search$" text))
        (should (string-match-p "^  W Total weight +# Servings$" text))
        (should (string-match-p "^  TAB/S-TAB Item ↓/↑ +RET Edit +Q Quantity$" text))
        (should (string-match-p "^  m Mark +\\+ Duplicate +x Remove +D Delete +X Expunge$" text))
        (should (string-match-p "^  \\$ Rename +C Copy +\\. Submit$" text))
        (should (string-match-p "^  q Quit +g/= Refresh$" text))
        (dolist (line (split-string text "\n"))
          (should (<= (string-width line) 80)))))))

(ert-deftest cibus-test-recipe-report-unweighed ()
  "A recipe not weighed is taken to weigh what went in, and does not run out."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
           (recipe (cibus--insert 'recipes '((name . "Porridge") (created_on . "2026-10-27")))))
      (cibus--insert 'recipe-items `((recipe_id . ,recipe) (food_id . ,oats)
                                    (amount . 80) (unit . "g")))
      (let ((text (cibus-test--text (cibus-recipe-show recipe))))
        (should (string-match-p "Weight: +80 g, that of its ingredients" text))
        (should (string-match-p "Energy (kcal) +375$" text))
        (should (string-match-p "Servings:$" text))
        (should-not (string-match-p "Remaining" text))))))

;;; Searching

(ert-deftest cibus-test-usda-food ()
  "A food of FoodData Central gives its nutrients per 100 g, in the units Cibus keeps."
  (let* ((foods (append (alist-get 'foods (cibus--json-read cibus-test--usda-search)) nil))
         (raw (cibus-usda-food (car foods) '(kcal protein fat carbs fiber sugars sodium salt
                                                  calcium vitamin_c vitamin_k vitamin_a iron)))
         (foundation (cibus-usda-food (cadr foods) '(kcal sodium)))
         (branded (cibus-usda-food (cibus--json-read cibus-test--usda-branded) '(kcal))))
    (should (equal (alist-get 'name raw) "Broccoli, raw"))
    (should (equal (alist-get 'source raw) "usda"))
    ;; Carbohydrate by difference, with its fiber: as a label of the United States.
    (should (equal (alist-get 'label raw) "us"))
    (should (equal (alist-get 'per raw) "100 g"))
    (should (equal (alist-get 'barcode raw) ""))
    (should (equal (alist-get 'notes raw) "FoodData Central #170379, SR Legacy"))
    (should (equal (mapcar (lambda (n) (alist-get n raw))
                           '(kcal protein fat carbs fiber sugars sodium salt calcium
                                  vitamin_c vitamin_k vitamin_a))
                   '(34 2.82 0.37 6.64 2.6 1.7 33 0.0825 47 89.2 101.6 31)))
    ;; None given: left out, not zero.
    (should-not (assq 'iron raw))
    ;; Energy by the Atwater factors specific to the food, when it gives no other.
    (should (equal (alist-get 'kcal foundation) 31))
    (should (equal (alist-get 'name branded) "Creamy Peanut Butter"))
    (should (equal (alist-get 'brand branded) "SMUCKER'S"))
    (should (equal (alist-get 'barcode branded) "051500255162"))
    (should (equal (alist-get 'serving_unit branded) "g"))
    (should (equal (alist-get 'serving_quantity branded) 32)))
  (should (= (cibus--unit-factor "MG" "g") 0.001))
  (should (= (cibus--unit-factor "UG" "mg") 0.001))
  (should (= (cibus--unit-factor "G" "mg") 1000))
  (should (= (cibus--unit-factor "KCAL" "kcal") 1))
  (should (= (cibus--unit-factor "kJ" "kcal") 0.2390057))
  (should-not (cibus--unit-factor "IU" "µg")))

(ert-deftest cibus-test-search ()
  "Foods are searched for in both sources, chosen among, added, and logged."
  (cibus-test--with-database
    (cibus-test--with-sources `(:off (200 ,cibus-test--off-search)
                                :usda (200 ,cibus-test--usda-search))
      (cibus-test--answering '(:strings ("broccoli" "") :choices ("Broccoli, raw #3" ""))
        (call-interactively #'cibus-search))
      (should (string-match-p "Brand of .Broccoli, raw.: " (cadr cibus-test--prompts)))
      ;; Open Food Facts first, a product without a name left out; the
      ;; same name told apart by its place.
      (should (equal (cibus-test--offered-at "Search result")
                     '(("Nutella | Ferrero" . "Open Food Facts · 539 kcal/100 g · 400 g")
                       ("Nutella Biscuits | Ferrero"
                        . "Open Food Facts · no energy given · 304 g")
                       ("Broccoli, raw #3" . "USDA SR Legacy · 34 kcal/100 g")
                       ("Broccoli, raw #4" . "USDA Foundation · 31 kcal/100 g"))))
      (should (string-match-p "Search Open Food Facts and FoodData Central for"
                              (car (last cibus-test--prompts))))
      (should (equal (cibus-test--entries) '(("Broccoli, raw" 100 "g" 34))))
      (let ((food (car (cibus--rows 'foods "name = 'Broccoli, raw'"))))
        (should (equal (alist-get 'source food) "usda"))
        (should (= (alist-get 'vitamin_c food) 89.2)))
      ;; Asked of each: Open Food Facts by its address, FoodData
      ;; Central by what is posted to it.
      (pcase-let ((`((,usda ,method ,data) (,off ,_ ,_)) requests))
        (should (string-match-p "search_terms=broccoli&" off))
        (should (string-match-p "fields=code,product_name," off))
        (should (string-match-p "api_key=DEMO_KEY" usda))
        (should (equal method "POST"))
        (let ((asked (cibus--json-read (decode-coding-string data 'utf-8))))
          (should (equal (alist-get 'query asked) "broccoli"))
          (should (equal (append (alist-get 'dataType asked) nil) '("Foundation" "SR Legacy")))))
      ;; Found again: the food the diary has, logged as asked.
      (cibus-test--answering '(:strings ("broccoli" "150") :choices ("Broccoli, raw #3"))
        (call-interactively #'cibus-search))
      (should (equal (cdr (assoc "Broccoli, raw #3" (cibus-test--offered-at "Search result")))
                     "USDA SR Legacy · 34 kcal/100 g · in the diary"))
      (should (= 1 (length (cibus--rows 'foods "name = 'Broccoli, raw'"))))
      (should (equal (cadr (cibus-test--entries)) '("Broccoli, raw" 150 "g" 51)))
      ;; A product with no energy given: entered from its label.
      (cibus-test--answering '(:choices ("Nutella Biscuits | Ferrero"))
        (should-not (cibus-search "nutella")))
      (with-current-buffer (cibus-test--form)
        (should (equal (tabularium-form-value 'name) "Nutella Biscuits"))
        (should (equal (tabularium-form-value 'barcode) "8000500310427"))
        (tabularium-form-cancel)))))

(ert-deftest cibus-test-search-failures ()
  "A source that cannot be searched is passed over, and nothing found asks again."
  (cibus-test--with-database
    (cibus-test--with-sources
        `(:off (200 ,cibus-test--off-search)
          :usda (429 "{\"error\":{\"code\":\"OVER_RATE_LIMIT\",\"message\":\"Too many\"}}"))
      (cibus-test--answering '(:choices ("Nutella | Ferrero"))
        (should (integerp (cibus--search-food "nutella"))))
      (should (string-match-p "Search result (FoodData Central failed)"
                              (car cibus-test--prompts)))
      (should (equal (alist-get 'source (car (cibus--rows 'foods "1 = 1"))) "off")))
    (cibus-test--with-sources `(:off (200 "{\"count\":0,\"products\":[]}")
                                :usda (200 "{\"foods\":[]}"))
      (cibus-test--answering '(:strings ("kohlrabi" ""))
        (should-not (cibus--search-food "kohlrabbi")))
      (should (equal "Nothing found.  Search for: " (cadr cibus-test--prompts)))
      (should (equal "Nothing found.  Search for: " (car cibus-test--prompts)))
      ;; Asked once more for each word, of each source.
      (should (= 4 (length requests))))
    (let ((cibus-search-sources nil))
      (should-error (cibus--search-food "anything") :type 'user-error))))

(ert-deftest cibus-test-recipe-search ()
  "An ingredient is searched for, by S or by a name no food has, and added."
  (cibus-test--with-database
    (cibus-test--with-sources `(:off (200 "{\"count\":0,\"products\":[]}")
                                :usda (200 ,cibus-test--usda-search))
      (let ((recipe (cibus--insert 'recipes '((name . "Soup") (created_on . "2026-10-28")))))
        (cibus-recipe-show recipe)
        (with-current-buffer "*Cibus Recipe*"
          (cibus-test--answering '(:strings ("broccoli" "300") :choices ("Broccoli, raw #1" ""))
            (call-interactively #'cibus-recipe-search)))
        ;; A name no food has, while adding ingredients: searched for.
        (with-current-buffer "*Cibus Recipe*"
          (cibus-test--answering '(:choices ("spinach" "Search" "Broccoli, raw #2" "" "<<DONE>>")
                                   :strings ("200"))
            (cibus-recipe-add recipe)))
        (should (equal (alist-get 'query (cibus--json-read (nth 2 (car requests))))
                       "spinach"))
        (let ((text (cibus-test--text "*Cibus Recipe*")))
          (should (string-match-p "Broccoli, raw +300 g +102 kcal" text))
          (should (string-match-p "Broccoli, raw +200 g +62 kcal" text))
          ;; 164 kcal in 500 g.
          (should (string-match-p "Energy (kcal) +33$" text)))))))

(ert-deftest cibus-test-recipe-log ()
  "Some of a recipe is logged in grams, whatever the amount offered is in."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew))
          (cibus-default-amount '(1 . "serving")))
      (cibus-recipe-show recipe)
      (with-current-buffer "*Cibus Recipe*"
        (cibus-test--answering '(:strings ("300"))
          (cibus-recipe-log recipe))
        (should (string-match-p "Quantity of .Lentil stew. in grams \\[1 serving\\]"
                                (car cibus-test--prompts)))
        (let ((cibus-meal-by-hour nil))
          (cibus-test--answering '(:strings ("1 s") :choices ("lunch"))
            (cibus-recipe-log recipe)))
        (cibus-test--answering '(:strings ("2x"))
          (cibus-recipe-log recipe))
        (should (string-match-p "Logged: +900 g in 3 entries\n +Remaining: +700 g of 1,600 g"
                                (cibus-test--text "*Cibus Recipe*"))))
      (should (equal (cibus-test--entries '(amount unit meal kcal))
                     `((300 "g" ,(cibus--meal-now) 375) (1 "serving" "lunch" 250)
                       (2 "serving" ,(cibus--meal-now) 500)))))))

;;; The daily buffer

(ert-deftest cibus-test-daily ()
  "The daily buffer sums the day against its goals, and shows every nutrient when asked."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150
                                   :protein 5 :sodium 0 :iron 1.8))
           (soup (cibus-test--food "Tomato soup" :per "100 g" :kcal 40 :protein 1
                                   :sodium 400))
           (day (encode-time (list 0 0 12 28 10 2026))))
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
      (with-current-buffer (cibus-daily day)
        (let ((text (cibus-test--text (current-buffer))))
          ;; 450 + 100 kcal of a 500 target: 110 percent, within the margin.
          (should (string-match-p "Energy +550 / 500 kcal" text))
          (should (string-match-p "110%" text))
          (should (string-match-p "Sodium +1,000 / [≤<=]+1,000 mg" text))
          ;; Protein has no goal in force yet.
          (should (string-match-p "Protein +18 g$" text))
          ;; Each meal a line of its share of the energy goal and its
          ;; energy, its entries under it; a meal without any, its name.
          (should (string-match-p (concat "\n  Breakfast \\[90%\\] +450 kcal\n"
                                          "    Rolled oats +3 servings +450 kcal\n"
                                          "  Lunch\n"
                                          "  Dinner \\[20%\\] +100 kcal\n"
                                          "    Tomato soup +250 g +100 kcal\n"
                                          "  Snack(s)\n")
                                  text))
          (should (eq (get-text-property (save-excursion
                                           (goto-char (point-min))
                                           (search-forward "[90%]")
                                           (match-beginning 0))
                                         'face)
                      'cibus-meal-percentage))
          (should-not (string-match-p "Subtotal" text))
          (should (string-match-p "Food entries (2)" text))
          (should (string-match-p "Weight\n  ─+\n  Not weighed" text))
          (should (string-match-p "^  L Log +N New +S/0-9 Scan +/ Search +R Recipe +G Goal$"
                                  text))
          (should (string-match-p "^  TAB/S-TAB Item ↓/↑ +RET Edit +M Meal +Q Quantity$"
                                  text))
          (should (string-match-p (concat "^  m Mark +\\+ Duplicate +x Remove +D Delete "
                                          "+X Expunge$")
                                  text))
          (should (string-match-p "^  \\[/] Day ←/→ +{/} Week ←/→ +t Today +' Date$" text))
          (should (string-match-p "^  W Weight +v View nutrients +O Open database$" text))
          (should (string-match-p "^  q Quit +g/= Refresh +C-//C-\\? Undo/redo$" text))
          (should (string-match-p "Tracked nutrients" text))
          (dolist (line (split-string text "\n"))
            (should (<= (string-width line) 80)))
          ;; Iron is not shown day to day.
          (should-not (string-match-p "Iron" text)))
        (goto-char (point-min))
        (dolist (expected '(("Energy" . cibus-bar-met) ("Sodium" . cibus-bar-near)))
          (search-forward (car expected))
          (re-search-forward "[█#]" (line-end-position))
          (should (eq (get-text-property (match-beginning 0) 'face) (cdr expected))))
        (cibus-daily-toggle-all)
        (let ((text (cibus-test--text (current-buffer))))
          (should (string-match-p "All nutrients" text))
          (should (string-match-p "Iron +5\\.4 mg$" text))
          (should (string-match-p "Energy +550 / 500 kcal" text))
          ;; None eaten, and no goal: not listed.
          (should-not (string-match-p "Vitamin C" text)))
        (cibus-daily-toggle-all)
        (should-not (string-match-p "Iron" (buffer-string)))
        (cibus-daily-next-day 1)
        (should (string-match-p "Lunch .*\n +Tomato soup" (buffer-string)))
        (should (string-match-p "Thursday, October 29, 2026" (buffer-string)))
        (cibus-daily-next-week 1)
        (should (string-match-p "Thursday, November 5, 2026" (buffer-string)))
        (cibus-daily-previous-week 1)
        (cibus-daily-previous-day 1)
        (should (string-match-p "Wednesday, October 28, 2026" (buffer-string)))
        ;; Without weight tracking, neither the weight nor its key.
        (let ((cibus-track-weight nil))
          (cibus-refresh-buffer)
          (should-not (string-match-p "Weight\\|Not weighed" (buffer-string)))
          (should (string-match-p "^  v View nutrients +O Open database$"
                                  (cibus-test--text (current-buffer))))
          (should-error (call-interactively #'cibus-daily-weigh) :type 'user-error))))))

(ert-deftest cibus-test-daily-entries ()
  "An entry is changed, moved, duplicated, deleted, and brought back from the daily buffer."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
           (yesterday (time-subtract (cibus--noon) 86400))
           (date (cibus--date yesterday))
           (daily nil))
      (cibus-log oats 1 "serving" "breakfast" yesterday)
      (setq daily (cibus-daily yesterday))
      (cibus-test--goto daily "Rolled oats")
      (with-current-buffer daily
        (cibus-test--answering '(:strings ("2"))
          (cibus-daily-set-amount))
        (should (string-match-p "Rolled oats +2 servings +300 kcal" (buffer-string)))
        (cibus-test--goto daily "Rolled oats")
        (cibus-test--answering '(:choices ("snack(s)"))
          (cibus-daily-set-meal))
        (should (string-match-p "Snack(s) .*\n +Rolled oats" (buffer-string)))
        ;; Duplicated on the day shown, at the entry's own meal there.
        (cibus-test--goto daily "Rolled oats")
        (cibus-daily-duplicate)
        (should (equal (cibus-test--entries '(logged meal amount))
                       `((,date "snack(s)" 2) (,date "snack(s)" 2))))
        (cibus-test--goto daily "Rolled oats")
        (cibus-daily-delete)
        (should (= 1 (length (cibus-test--entries))))
        (cibus-undo)
        (should (= 2 (length (cibus-test--entries))))
        (cibus-redo)
        (should (= 1 (length (cibus-test--entries))))
        (should (string-match-p "Snack(s) .*\n +Rolled oats +2 servings" (buffer-string))))
      ;; Today, at the meal of the hour.
      (cibus-log oats 1 "serving" "breakfast")
      (with-current-buffer (cibus-daily)
        (cibus-test--goto (current-buffer) "Rolled oats")
        (cl-letf (((symbol-function 'cibus--meal-now) (lambda () "dinner")))
          (cibus-daily-duplicate)))
      (should (equal (cibus-test--entries '(logged meal amount))
                     `((,date "snack(s)" 2) (,(cibus--date nil) "breakfast" 1)
                       (,(cibus--date nil) "dinner" 1)))))))

(ert-deftest cibus-test-daily-new ()
  "N enters a new food from the daily buffer, in the daily buffer's window, a side one too.
Saved, the daily buffer is shown there again; logged, on the daily buffer's day."
  (cibus-test--with-database
    ;; The meal asked for.
    (setq cibus-meal-by-hour nil)
    (let* ((yesterday (time-subtract (cibus--noon) 86400))
           (daily (save-window-excursion (cibus-daily yesterday)))
           (main (progn (delete-other-windows) (selected-window)))
           (side (display-buffer-in-side-window daily '((side . right) (slot . 0)))))
      (select-window side)
      (with-current-buffer daily
        (should (eq (key-binding (kbd "N")) #'cibus-new-food))
        (call-interactively #'cibus-new-food))
      (should (eq (window-buffer side) (cibus-test--form)))
      (should (= 2 (length (window-list nil 'nomini))))
      (with-current-buffer (cibus-test--form)
        (cibus--form-set 'name "Kefir")
        (cibus--form-set 'per "100 g")
        (cibus--form-set 'kcal "60")
        (cibus-food-form-log))
      (should (eq (window-buffer side) daily))
      (cibus-test--answering '(:strings ("200") :choices ("lunch"))
        (cibus-test--after-form))
      (should (equal (cibus-test--entries '(logged meal food amount))
                     `((,(cibus--date yesterday) "lunch" "Kefir" 200))))
      (should (string-match-p "Kefir +200 g +120 kcal" (cibus-test--text daily)))
      (ignore main))))

(ert-deftest cibus-test-daily-days-from-anywhere ()
  "The daily buffer's day commands show the daily buffer, from any buffer."
  (cibus-test--with-database
    (let ((day (lambda () (with-current-buffer "*Cibus Daily*"
                            (cibus--date cibus-daily--day)))))
      (with-temp-buffer
        (cibus-daily-today)
        (should (string-match-p ", [0-9]+ (today) ]" (cibus-test--text "*Cibus Daily*"))))
      (with-temp-buffer
        (cibus-daily-previous-day 1)
        (should (equal (funcall day) (cibus--date (time-subtract nil 86400)))))
      ;; From the day it showed last.
      (with-temp-buffer
        (cibus-daily-previous-day 1)
        (should (equal (funcall day) (cibus--date (time-subtract nil (* 2 86400))))))
      (with-temp-buffer
        (cibus-daily-today)
        (should (equal (funcall day) (cibus--date nil)))
        (cibus-daily-toggle-all)
        (should (string-match-p "All nutrients" (cibus-test--text "*Cibus Daily*"))))
      (with-current-buffer "*Cibus Daily*"
        (cibus-daily-next-day 2)
        (should (equal (funcall day) (cibus--date (time-add nil (* 2 86400)))))))))

(ert-deftest cibus-test-daily-width ()
  "A daily of every nutrient keeps its lines within the rules of its sections."
  (cibus-test--with-database
    (let ((oil (cibus-test--food "Olive oil" :per "serving" :serving_g 14 :kcal 120
                                 :fat 14 :monofat 10 :polyfat 1.5 :vitamin_e 1.9)))
      (cibus--insert 'goals '((nutrient . "monofat") (kind . "minimum") (amount . 30)
                              (since . "2026-01-01")))
      (cibus-log oil 2 "serving" "dinner")
      (with-current-buffer (cibus-daily)
        (cibus-daily-toggle-all)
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

(ert-deftest cibus-test-daily-edit ()
  "An entry opened from the daily buffer returns to it, brought up to date."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150))
          (day (cibus--noon)))
      (cibus-log oats 1 "serving" "breakfast" day)
      (let ((daily (cibus-daily day)))
        (cibus-test--goto daily "Rolled oats")
        (with-current-buffer daily
          (cibus-daily-edit-entry))
        (with-current-buffer (cibus-test--form)
          (setf (tabularium-form-value 'amount) "2")
          (tabularium-form-submit))
        (should (eq (current-buffer) daily))
        (should (string-match-p "Energy +300 kcal" (buffer-string)))
        (should (string-match-p "2 servings" (buffer-string)))))))

(ert-deftest cibus-test-log-interactively ()
  "`cibus-log-food' with a prefix argument asks for everything.
The quantity is offered as last time, and the meal asked for."
  (cibus-test--with-database
    ;; The meal asked for.
    (setq cibus-meal-by-hour nil)
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let ((oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "serving"
                                    :serving_g 40 :kcal 150)))
        (cibus-log oats 1 "serving" "breakfast")
        (cibus-test--answering '(:strings ("" "30 g") :choices ("Rolled oats | Bob's" "lunch"
                                                                "3017624010701" "snack(s)"))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'cibus-log-food)
            (call-interactively #'cibus-log-food)))
        (should (equal (cibus-test--entries '(food amount unit meal))
                       '(("Rolled oats (Bob's)" 1 "serving" "breakfast")
                         ("Rolled oats (Bob's)" 1 "serving" "lunch")
                         ("Nutella (Ferrero)" 30 "g" "snack(s)"))))
        (ignore oats)))))

(ert-deftest cibus-test-logged-message ()
  "Logging says, tersely, what was logged, under which meal, and for which day."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150
                                  :protein 5 :carbs 27 :fat 2.5)))
      (should (equal (cibus--logged-text (cibus-log oats 2 "serving" "breakfast"))
                     (format-message
                      "Logged `Rolled oats' (2 servings) under breakfast for today")))
      (should (equal (cibus--logged-text
                      (cibus-log oats 40 "g" "snack(s)" (encode-time (list 0 0 12 28 10 2026))))
                     (format-message
                      "Logged `Rolled oats' (40 g) under snack(s) for Wed Oct 28"))))))

(ert-deftest cibus-test-helpers ()
  "Bars span the width in eighths, or in ASCII; numbers are written plainly."
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
    (should (equal (substring-no-properties (cibus--bar 0.55 'cibus-bar 10)) "█████▌░░░░"))
    (should (equal (substring-no-properties (cibus--bar 1.7 'cibus-bar 10)) "██████████")))
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) nil)))
    (should (equal (substring-no-properties (cibus--bar 0.55 'cibus-bar 10)) "#####.....")))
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
  (should (equal (cibus--amount 0 "g") "0"))
  (should (equal (cibus--amount 0.05 "g") "0.05"))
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
  (should (equal (cibus--meal-at 2) "snack(s)"))
  (should (equal (cibus--meal-at 9) "breakfast")))

(ert-deftest cibus-test-set-goal ()
  "A goal set from the daily buffer holds from its day on."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "serving" :serving_g 40 :kcal 150
                                  :protein 5)))
      (cibus-log oats 2 "serving" "breakfast")
      (cibus-test--answering '(:choices ("Protein (g)" "Minimum") :numbers (120))
        (call-interactively #'cibus-set-goal))
      (should (equal (cibus--goals (cibus--date nil)) '(("protein" "minimum" 120.0))))
      (should-not (cibus--goals (cibus--date (time-subtract nil 86400))))
      (with-current-buffer (cibus-daily)
        (should (string-match-p "Protein +10 / [≥>=]+120 g" (buffer-string))))
      (should-error (cibus-set-goal 'kcal "most" 2000) :type 'user-error))))

;;; The standard of the European Union

(ert-deftest cibus-test-eu-standard ()
  "Under the `eu' standard, a food is per 100 g, with salt, in the label's order."
  (let ((cibus-label-standard 'eu))
    (cibus-test--with-database
      (should (equal (plist-get (cibus-test--column 'foods 'per) :default) "100 g"))
      (should (equal (plist-get (cibus-test--column 'foods 'label) :default) "eu"))
      (should (equal (plist-get (cibus-test--column 'intake 'unit) :default) "g"))
      (should (equal (cibus--shown) '(kcal protein carbs fat fiber salt)))
      (should (equal (seq-take (cibus--nutrients) 12) cibus--eu-label-order))
      (let* ((crackers (cibus-test--food "Crackers" :per "100 g"
                                         :serving_g 20 :kcal 450 :salt 1.2 :protein 9)))
        (cibus-test--answering '(:strings ("30"))
          (should (equal (cibus--read-amount crackers) '(30 . "g"))))
        (cibus-log crackers 30 "g" "snack(s)")
        (cibus-log crackers 1 "serving" "snack(s)")
        (should (equal (cibus-test--entries '(sodium)) '((144) (96))))
        ;; A food of FoodData Central counts its carbohydrate with its
        ;; fiber, as a label of the United States does: here, without.
        (let ((broccoli (cibus--insert
                         'foods (cibus-usda-food
                                 (aref (alist-get 'foods (cibus--json-read
                                                          cibus-test--usda-search))
                                       0)))))
          (should (equal (alist-get 'label (cibus--row 'foods broccoli)) "us"))
          (cibus-log broccoli 100 "g" "dinner" (time-subtract nil 86400))
          (should (equal (car (last (cibus-test--entries '(carbs salt)))) '(4.04 0.0825))))
        (with-current-buffer (cibus-daily)
          (let ((text (cibus-test--text (current-buffer))))
            ;; 50 g: 225 kcal and 0.6 g of salt.
            (should (string-match-p "Energy +225 kcal" text))
            (should (string-match-p "Salt +0\\.6 g" text))
            (should-not (string-match-p "Sodium" text))))
        (should (equal (mapcar (lambda (c) (plist-get c :name))
                               (cdr (plist-get (tabularium-get-schema (cibus--table 'daily)) :columns)))
                       '(logged_day sum_kcal sum_protein sum_carbs sum_fat sum_fiber
                                      sum_salt)))))))

;;; Moving among entries, and the windows of Cibus's buffers

(ert-deftest cibus-test-meal-lines ()
  "A meal's line acts on its entries, and food logged from it goes to it."
  (cibus-test--with-database
    (setq cibus-meal-by-hour nil)
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
          (tea (cibus-test--food "Green tea" :per "100 g" :kcal 1))
          (drawn 0))
      (cibus-log oats 50 "g" "breakfast")
      (cibus-log tea 250 "g" "breakfast")
      (cibus-log tea 250 "g" "lunch")
      (with-current-buffer (cibus-daily)
        (let ((goto-meal (lambda (meal)
                           (goto-char (point-min))
                           (cibus--goto-line (cons 'meal meal)))))
          ;; The meals offered as headings name them.
          (funcall goto-meal "dinner")
          (cibus-test--answering '(:choices ("Rolled oats" "Dinner") :strings (""))
            (call-interactively #'cibus-log-food))
          (should (equal (mapcar #'car (cdr (assoc "Meal [Dinner]: " cibus-test--offers)))
                         '("Breakfast" "Lunch" "Dinner" "Snack(s)")))
          (should (equal (car (last (cibus-test--entries '(food meal))))
                         '("Rolled oats" "dinner")))
          ;; Taken from the meal's line without asking, by the hour.
          (funcall goto-meal "snack(s)")
          (let ((cibus-meal-by-hour t))
            (cibus-test--answering '(:choices ("Green tea") :strings (""))
              (call-interactively #'cibus-log-food)))
          (should (equal (car (last (cibus-test--entries '(food meal))))
                         '("Green tea" "snack(s)")))
          ;; Marked from the meal's line: its entries, and unmarked again,
          ;; without drawing the buffer again.
          (advice-add 'cibus-daily--render :before (lambda () (cl-incf drawn))
                      '((name . cibus-test)))
          (unwind-protect
              (progn
                (funcall goto-meal "breakfast")
                (cibus-mark)
                (should (= 2 (length cibus--marks)))
                ;; On, to the first of them.
                (should (member (cibus--line-key) cibus--marks))
                (funcall goto-meal "breakfast")
                (cibus-mark)
                (should-not cibus--marks)
                (funcall goto-meal "breakfast")
                (cibus-mark)
                (cibus-unmark-all)
                (should (zerop drawn)))
            (advice-remove 'cibus-daily--render 'cibus-test))
          (funcall goto-meal "breakfast")
          ;; Moved, and removed, from the meal's line: all its entries.
          (cibus-test--answering '(:choices ("Lunch"))
            (cibus-daily-set-meal))
          (should (equal (mapcar #'car (cibus-test--entries '(meal)))
                         '("lunch" "lunch" "lunch" "dinner" "snack(s)")))
          (funcall goto-meal "lunch")
          (cibus-daily-remove)
          (should (equal (cibus-test--entries '(meal)) '(("dinner") ("snack(s)"))))
          (should (with-current-buffer "*Messages*"
                    (string-match-p "^Removed 3 entries$" (buffer-string))))
          ;; Nothing logged at a meal: nothing to act on.
          (funcall goto-meal "breakfast")
          (should-error (cibus-mark) :type 'user-error)
          (should-error (cibus-daily-remove) :type 'user-error))))))

(ert-deftest cibus-test-entry-cycling ()
  "Point starts on the first entry, and moves among entries and meals around."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
          (soup (cibus-test--food "Tomato soup" :per "100 g" :kcal 40)))
      (cibus-log oats 50 "g" "breakfast")
      (cibus-log soup 250 "g" "lunch")
      (cibus-log oats 30 "g" "dinner")
      (with-current-buffer (cibus-daily)
        (let ((food (lambda () (alist-get 'food (cibus--entry (cibus--entry-at-point))))))
          ;; The lines: Breakfast, oats, Lunch, soup, Dinner, oats, Snack(s).
          (should (equal (funcall food) "Rolled oats"))
          (should (= 1 (cdr (cibus--line-at-point))))
          (cibus-next-entry)
          (should (equal (cibus--line-key) '(meal . "lunch")))
          (should (equal (cibus--meal-at-point) "lunch"))
          (cibus-next-entry)
          (should (equal (funcall food) "Tomato soup"))
          ;; The keys bound to moving by lines move by these lines, as n and p do.
          (should (eq (key-binding [remap next-line]) #'cibus-next-entry))
          (should (eq (lookup-key cibus-daily-mode-map (kbd "n")) #'cibus-next-entry))
          (cibus-next-entry 4)
          ;; From the last on to the first.
          (should (equal (cibus--line-key) '(meal . "breakfast")))
          (should (= 0 (cdr (cibus--line-at-point))))
          (cibus-previous-entry)
          (should (= 6 (cdr (cibus--line-at-point))))
          ;; From another line, the next below, or the last above.
          (goto-char (point-min))
          (cibus-next-entry)
          (should (= 0 (cdr (cibus--line-at-point))))
          (goto-char (point-max))
          (cibus-previous-entry)
          (should (= 6 (cdr (cibus--line-at-point))))
          ;; Drawn again, point stays on its line, and on the next when
          ;; its own is gone.
          (cibus-previous-entry 5)
          (should (equal (funcall food) "Rolled oats"))
          (cibus-refresh-buffer)
          (should (= 1 (cdr (cibus--line-at-point))))
          (cibus-daily-remove)
          (should (equal (cibus--line-key) '(meal . "lunch"))))))
    (let ((recipe (cibus-test--stew)))
      (with-current-buffer (cibus-recipe-show recipe)
        (should (equal (alist-get 'food (car (cibus--select 'recipe-items '(food) "item_id = ?"
                                                            (cibus--entry-at-point))))
                       "Lentils, dry"))
        (cibus-previous-entry)
        (should (= 2 (cdr (cibus--line-at-point))))))))

(ert-deftest cibus-test-expunge ()
  "A food is expunged with every entry and ingredient that names it."
  (cibus-test--with-database
    (let* ((recipe (cibus-test--stew))
           (water (car (cibus-test--food-named "Water")))
           (oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375)))
      (cibus-log water 250 "g" "breakfast")
      (cibus-log water 250 "g" "lunch" (time-subtract nil 86400))
      (cibus-log oats 50 "g" "breakfast")
      (with-current-buffer (cibus-daily)
        (cibus-test--goto (current-buffer) "Water")
        ;; Declined, nothing goes.
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (should-error (cibus-daily-expunge) :type 'user-error))
        (should (= 3 (length (cibus-test--entries))))
        (let ((asked nil))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) t)))
            (cibus-daily-expunge))
          (should (string-match-p "Expunge .Water. from the database, with its 2 entries \
and 1 ingredient\\? " asked)))
        (should (equal (cibus-test--entries '(food)) '(("Rolled oats"))))
        (should-not (cibus--rows 'foods "name = 'Water'"))
        (should (= 2 (length (cibus--rows 'recipe-items "recipe_id = ?" recipe))))
        (should-not (string-match-p "Water" (buffer-string)))))))

(ert-deftest cibus-test-marks ()
  "Marked entries are acted on at once: moved to a meal, removed, deleted, expunged."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
           (tea (cibus-test--food "Green tea" :per "100 g" :kcal 1))
           (water (cibus-test--food "Water" :per "100 g" :kcal 0)))
      (should (eq (keymap-lookup cibus-daily-mode-map "TAB") #'cibus-next-entry))
      (should (eq (keymap-lookup cibus-daily-mode-map "<backtab>") #'cibus-previous-entry))
      (should (eq (keymap-lookup cibus-recipe-mode-map "TAB") #'cibus-next-entry))
      (cibus-log oats 50 "g" "breakfast")
      (cibus-log tea 250 "g" "breakfast")
      (cibus-log water 250 "g" "lunch")
      (cibus-log oats 40 "g" "dinner")
      (with-current-buffer (cibus-daily)
        ;; Marked, a line is starred and moves point to the next.
        (cibus-test--goto (current-buffer) "Rolled oats")
        (cibus-mark)
        (should (looking-at-p ".*Green tea"))
        (let ((tea (line-beginning-position)))
          (cibus-mark)
          (should (equal (get-char-property tea 'display) "*"))
          (should (eq (get-char-property (1+ tea) 'face) 'tabularium-marked))
          ;; Drawn over the buffer, not in it.
          (should-not (get-text-property tea 'display))
          (goto-char tea))
        (should (equal (length (cibus--targets)) 2))
        ;; Marked again, unmarked.
        (cibus-mark)
        (should (equal (length (cibus--targets)) 1))
        (cibus-unmark-all)
        (should-not cibus--marks)
        ;; Without marks, the entry at point.
        (cibus-test--goto (current-buffer) "Water")
        (should (equal (length (cibus--targets)) 1))
        ;; One meal for every marked entry, then the marks are gone.
        (cibus-test--goto (current-buffer) "Green tea")
        (cibus-mark)
        (cibus-mark)
        (cibus-test--answering '(:choices ("snack(s)"))
          (cibus-daily-set-meal))
        (should (equal (cibus-test--entries '(food meal))
                       '(("Rolled oats" "breakfast") ("Green tea" "snack(s)")
                         ("Water" "snack(s)") ("Rolled oats" "dinner"))))
        (should-not cibus--marks)
        ;; Duplicated, each.
        (cibus-test--mark "Water" "Green tea")
        (cibus-daily-duplicate)
        (should (= 6 (length (cibus-test--entries))))
        ;; Removed, the entries go and their foods stay.
        (cibus-test--mark "Water" "Green tea")
        (cibus-daily-remove)
        (should (equal (cibus-test--entries '(food)) '(("Rolled oats") ("Rolled oats"))))
        (should (cibus--rows 'foods "name = 'Water'"))
        ;; Deleted, a food used nowhere else goes too, once asked; the oats,
        ;; logged again at dinner, stay.
        (cibus-log tea 250 "g" "breakfast")
        (cibus--refresh)
        (cibus-test--goto (current-buffer) "Rolled oats")
        (cibus-mark)
        (cibus-test--mark "Green tea")
        (let ((asked nil))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) t)))
            (cibus-daily-delete))
          (should (string-match-p "Also delete .Green tea., used nowhere else, from the database\\? "
                                  asked)))
        (should-not (cibus--rows 'foods "name = 'Green tea'"))
        (should (cibus--rows 'foods "name = 'Rolled oats'"))
        (should (equal (cibus-test--entries '(food meal)) '(("Rolled oats" "dinner"))))
        ;; Declined, the entry goes all the same, and the food stays.
        (cibus-log water 250 "g" "breakfast")
        (cibus--refresh)
        (cibus-test--goto (current-buffer) "Water")
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (cibus-daily-delete))
        (should (cibus--rows 'foods "name = 'Water'"))
        (should (equal (cibus-test--entries '(food)) '(("Rolled oats"))))
        ;; Expunged, every food marked, with one question.
        (cibus-log water 100 "g" "lunch" (time-subtract nil 86400))
        (cibus-log water 100 "g" "lunch")
        (cibus--refresh)
        (cibus-test--mark "Water" "Rolled oats")
        (let ((asked '()))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) t)))
            (cibus-daily-expunge))
          (should (= 1 (length asked)))
          (should (string-match-p "Expunge 2 foods from the database, with their 3 entries\\? "
                                  (car asked))))
        (should-not (cibus-test--entries))
        (should-not (cibus--rows 'foods "name IN ('Water', 'Rolled oats')"))))))

(ert-deftest cibus-test-recipe-marks ()
  "Marked ingredients of a recipe are acted on at once."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (with-current-buffer (cibus-recipe recipe)
        (cibus-test--goto (current-buffer) "Lentils, dry")
        (cibus-mark)
        (cibus-mark)
        (cibus-recipe-duplicate)
        (should (= 5 (length (cibus--rows 'recipe-items "recipe_id = ?" recipe))))
        (cibus-test--goto (current-buffer) "Water")
        (cibus-mark)
        (cibus-mark)
        (cibus-recipe-remove)
        (should (= 3 (length (cibus--rows 'recipe-items "recipe_id = ?" recipe))))
        (should (with-current-buffer "*Messages*"
                  (string-match-p "^Removed 2 ingredients$" (buffer-string))))
        ;; Deleted, a food used nowhere else goes too, once asked; the
        ;; lentils, logged, stay.
        (cibus-log (alist-get 'food_id (car (cibus--rows 'foods "name = 'Lentils, dry'")))
                   100 "g" "lunch")
        (cibus-test--mark "Crushed tomatoes" "Lentils, dry")
        (let ((asked nil))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) t)))
            (cibus-recipe-delete))
          (should (string-match-p "Also delete .Crushed tomatoes., used nowhere else" asked)))
        (should-not (cibus--rows 'foods "name = 'Crushed tomatoes'"))
        (should (cibus--rows 'foods "name = 'Lentils, dry'"))))))

(defun cibus-test--food-named (name)
  "Return (KEY) of the food named NAME."
  (list (alist-get 'food_id (car (cibus--rows 'foods "name = ?" name)))))

(ert-deftest cibus-test-windows ()
  "From a side window, a view of the database takes the main window, and a
recipe takes the side window."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375)))
      (cibus-log oats 50 "g" "breakfast")
      (let* ((daily (save-window-excursion (cibus-daily)))
             (main (progn (delete-other-windows) (selected-window)))
             (side (display-buffer-in-side-window daily '((side . right) (slot . 0)))))
        (select-window side)
        (with-current-buffer daily
          (cibus--goto-line)
          (should (eq (cibus--main-window) main))
          (cibus-daily-open))
        (should (eq (selected-window) main))
        (should (eq (window-buffer side) daily))
        (with-current-buffer (window-buffer main)
          (should (equal (tabularium-current-table) (cibus--table 'intake)))
          (should (equal (tabularium-row-id-at-point)
                         (caar (cibus--query 'intake "SELECT intake_id FROM intake")))))
        ;; A recipe from the daily buffer in its side window takes that window.
        (select-window side)
        (let ((recipe (cibus--insert 'recipes '((name . "Soup") (created_on . "2026-10-28")))))
          (with-current-buffer daily
            (cibus-recipe recipe)))
        (should (eq (selected-window) side))
        (should (equal (buffer-name (window-buffer side)) "*Cibus Recipe*"))
        (should (= 2 (length (window-list nil 'nomini))))
        ;; Quit, the daily buffer is there again.
        (quit-window)
        (should (eq (window-buffer side) daily))
        ;; In the main window itself, the daily buffer's window is the main one.
        (delete-other-windows main)
        (select-window main)
        (switch-to-buffer daily)
        (should (eq (cibus--main-window) main))))))

;;; The daily buffer's lines and goals

(ert-deftest cibus-test-daily-layout ()
  "The label and total are as narrow as they need, and the bar fills the line."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375 :protein 13
                                  :carbs 68 :fat 7 :fiber 10 :sodium 6)))
      (dolist (goal '(("kcal" "target" 2000) ("protein" "minimum" 120)
                      ("sodium" "maximum" 2300)))
        (cibus--insert 'goals `((nutrient . ,(car goal)) (kind . ,(nth 1 goal))
                                (amount . ,(nth 2 goal)) (since . "2026-01-01"))))
      (cibus-log oats 80 "g" "breakfast")
      (cl-letf (((symbol-function 'char-displayable-p) (lambda (_) t)))
        (cibus-daily))
      (with-current-buffer "*Cibus Daily*"
        (let* ((lines (split-string (buffer-substring-no-properties (point-min) (point-max))
                                    "\n"))
               (bars (seq-filter (lambda (l) (string-match-p "[█░]" l)) lines)))
          (should (= 3 (length bars)))
          ;; Out to the right margin, all alike, the bar the longest part.
          (dolist (line bars)
            (should (= (string-width line) (- tabularium-details-width 2)))
            (should (string-match "[█▏▎▍▌▋▊▉░]+" line))
            (should (>= (- (match-end 0) (match-beginning 0)) 36)))
          (should (cl-some (lambda (l) (string-match-p "^  Energy +300 / 2,000 kcal   [█▏▎▍▌▋▊▉░]+  15%$" l))
                           lines))
          (should (cl-some (lambda (l) (string-match-p "^  Fiber +8\\.0 g$" l)) lines)))))))

(ert-deftest cibus-test-goal-days ()
  "A goal is set from the daily buffer's day on, replacing one set that day."
  (cibus-test--with-database
    (let ((day (time-subtract (cibus--noon) (* 3 86400))))
      (with-current-buffer (cibus-daily day)
        (cibus-test--answering '(:choices ("Energy (kcal)" "Target") :numbers (2200))
          (call-interactively #'cibus-set-goal))
        (should (equal (nth 1 (reverse cibus-test--prompts)) "Goal type: "))
        (should (equal (cibus-test--offered-at "Goal type")
                       '(("Target") ("Minimum") ("Maximum"))))
        (cibus-test--answering '(:choices ("Energy (kcal)" "Maximum") :numbers (2100))
          (call-interactively #'cibus-set-goal)))
      (should (= 1 (length (cibus--rows 'goals "1 = 1"))))
      (dolist (offset '(0 1 3))
        (should (equal (cibus--goals (cibus--date (time-add day (* offset 86400))))
                       '(("kcal" "maximum" 2100.0)))))
      (should-not (cibus--goals (cibus--date (time-subtract day 86400)))))))

;;; Foods: templates, barcodes, and how they are offered

(ert-deftest cibus-test-template ()
  "A custom food starts from a food of the database, or of Open Food Facts."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let ((oats (cibus-test--food "Rolled oats" :brand "Bob's" :barcode "039978003850"
                                    :per "serving" :serving_g 40
                                    :kcal 150 :protein 5 :source "off")))
        (cibus-test--answering '(:choices ("Rolled oats | Bob's"))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'cibus-new-food)))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'name) "Rolled oats"))
          (should (equal (tabularium-form-value 'brand) "Bob's"))
          (should (equal (tabularium-form-value 'barcode) "039978003850"))
          (should (equal (tabularium-form-value 'source) "label"))
          (should-not tabularium-form-editing-id)
          (tabularium-form-change-value 'kcal "160")
          (tabularium-form-submit))
        (should (= 2 (length (cibus--rows 'foods "name = 'Rolled oats'"))))
        ;; The user's own version is the one its barcode names now.
        (should-not (equal (car (cibus--food-with-barcode "039978003850")) oats))
        ;; A barcode no food has: Open Food Facts', not added.
        (cibus-test--answering '(:choices ("3017624010701"))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'cibus-new-food)))
        (should-not (cibus--food-with-barcode "3017624010701"))
        (with-current-buffer (cibus-test--form)
          (should (equal (tabularium-form-value 'name) "Nutella"))
          (should (equal (tabularium-form-value 'source) "label"))
          (tabularium-form-cancel))))))

(ert-deftest cibus-test-barcode-versions ()
  "A barcode given a food's form offers the user's own version first."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (cibus-test--food "Nutella" :brand "Ferrero" :barcode "3017624010701" :source "off"
                        :per "100 g" :kcal 539)
      (cibus-test--food "Nutella, mine" :brand "Ferrero" :barcode "3017624010701"
                        :source "label" :per "100 g" :kcal 530 :protein 6)
      (cibus-new-food 'us)
      (with-current-buffer (cibus-test--form)
        (cibus-test--answering '(:choices ("Recent"))
          (tabularium-form-change-value 'barcode "3017624010701"))
        (should (string-match-p "Barcode 3017624010701 is .Nutella, mine (Ferrero)., \
and 1 other food: " (car cibus-test--prompts)))
        (should (equal (mapcar #'car (cibus-test--offered-at "Barcode"))
                       '("Recent" "Database" "Online" "Keep")))
        (should (equal (tabularium-form-value 'name) "Nutella, mine"))
        (should (= (tabularium-form-value 'kcal) 530))
        ;; Another of the database, chosen among them.
        (cibus-test--answering '(:choices ("Database" "Nutella (Ferrero) #1"))
          (tabularium-form-change-value 'barcode "03017624010701"))
        (should (equal (tabularium-form-value 'name) "Nutella"))
        ;; Open Food Facts', or none.
        (cibus-test--answering '(:choices ("Online"))
          (tabularium-form-change-value 'barcode "3017624010701"))
        (should (= (tabularium-form-value 'kcal) 539))
        (setf (tabularium-form-value 'name) "Kept")
        (cibus-test--answering '(:choices ("Keep"))
          (tabularium-form-change-value 'barcode "03017624010701"))
        (should (equal (tabularium-form-value 'name) "Kept"))
        (tabularium-form-cancel)))))

(ert-deftest cibus-test-offered-faces ()
  "Sentinels are in Tabularium's face, and how recently a food was logged in heat."
  (should (eq (get-text-property 0 'face cibus--done) 'tabularium-sentinel))
  (should (equal (substring-no-properties cibus--done) "<<DONE>>"))
  (cl-letf* ((colors '((cibus-recent . "#ff9248") (cibus-stale . "#6c7a8f")))
             ((symbol-function 'face-foreground)
              (lambda (face &rest _) (alist-get face colors))))
   (let ((today (cibus--recency-face (cibus--date nil)))
        (old (cibus--recency-face (cibus--date (time-subtract nil (* 400 86400)))))
        (week (cibus--recency-face (cibus--date (time-subtract nil (* 7 86400))))))
    (should (equal (plist-get today :foreground)
                   (cibus--blend (face-foreground 'cibus-recent nil t)
                                 (face-foreground 'cibus-recent nil t) 0)))
    (should (equal (plist-get old :foreground)
                   (cibus--blend (face-foreground 'cibus-stale nil t)
                                 (face-foreground 'cibus-stale nil t) 0)))
    (should (equal (plist-get today :foreground) "#ff9248"))
    (should-not (member (plist-get week :foreground)
                        (list (plist-get today :foreground) (plist-get old :foreground))))))
  (should (eq (cibus--recency-face nil) 'cibus-stale))
  (should (equal (cibus--blend "#000000" "#ffffff" 0.5) "#808080")))

(ert-deftest cibus-test-scan-asks ()
  "A barcode scanned has its amount asked for, unless one was typed before it."
  (cibus-test--with-database
    (let* ((code (cibus-test--gtin "081234567890"))
           (yogurt (cibus-test--food "Greek yogurt" :brand "Fage" :barcode code
                                     :per "serving" :serving_g 170 :kcal 90)))
      (cibus-log yogurt 1 "serving" "breakfast")
      (cibus-test--answering `(:strings (,code "2 s" ,(concat "150 g " code) ""))
        (cibus-scan))
      (should (string-match-p "Quantity of .Greek yogurt (Fage). \\[1 serving\\]"
                              (nth 1 (reverse cibus-test--prompts))))
      (should (equal (cdr (cibus-test--entries '(amount unit)))
                     '((2 "serving") (150 "g")))))))

(ert-deftest cibus-test-database-identity ()
  "The database is labeled Cibus, and its tables named for it."
  (cibus-test--with-database
    (should (equal (tabularium-database-label db) "Cibus"))
    (should (cl-every (lambda (cell) (string-prefix-p "cibus_" (cdr cell))) cibus-tables))
    (should (equal (cibus--meal-title "snack(s)") "Snack(s)"))
    (should (member "snack(s)" (cibus--meal-choices)))))

;;; Meals, refusals, goals, and other days

(ert-deftest cibus-test-invalid-input ()
  "A meal kept from an earlier setting finds its choice; others are refused tersely."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375)))
      ;; As `cibus-meals' set before "snack" was "snack(s)".
      (let ((cibus-meals '((0 . "snack"))))
        (should (equal (cibus--meal-now) "snack(s)"))
        (cibus-test--answering '(:strings ("50"))
          (cibus-log-food oats)))
      (should (equal (cibus-test--entries '(meal)) '(("snack(s)"))))
      (let ((cibus-meals '((0 . "brunch"))))
        (should-error (cibus--meal-now) :type 'user-error))
      (should (equal (error-message-string (should-error (cibus-log oats 50 "g" "brunch") :type 'user-error))
                     "Invalid meal: brunch"))
      (should (equal (error-message-string (should-error (cibus-log oats 50 "cup" "lunch") :type 'user-error))
                     "Invalid unit: cup"))
      ;; Whatever else a table refuses, said as briefly.
      (progn
        (should (equal (error-message-string
                        (should-error (cibus--insert 'foods '((source . "label") (label . "us")
                                                              (per . "100 g")))
                                      :type 'user-error))
                       "No name given"))
        (should (equal (error-message-string
                        (should-error (cibus-log 999 50 "g" "lunch") :type 'user-error))
                       "Invalid food: 999")))
      ;; Any other error passes as it was.
      (should (equal (error-message-string
                      (should-error (cibus--terse (lambda () (user-error "Something else")))
                                    :type 'user-error))
                     "Something else"))
      (should (= 1 (length (cibus-test--entries)))))))

(ert-deftest cibus-test-goal-message ()
  "Setting a goal says what was set, and no more."
  (cibus-test--with-database
    (let ((shown nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (setq shown (apply #'format format args)))))
        (cibus-set-goal 'kcal "target" 2000))
      (should (equal shown "Set a target of 2,000 kcal for energy")))))

(ert-deftest cibus-test-daily-gaps ()
  "The daily buffer's columns are three apart, at their longest."
  (cibus-test--with-database
    (let ((oats (cibus-test--food "Rolled oats" :brand "Bob's" :per "100 g" :kcal 375
                                  :protein 13 :carbs 68 :fat 7 :fiber 10 :sodium 6)))
      (cibus--insert 'goals '((nutrient . "kcal") (kind . "target") (amount . 2000)
                              (since . "2026-01-01")))
      (cibus-log oats 80 "g" "breakfast")
      (let ((text (cibus-test--text (cibus-daily))))
        ;; Carbohydrate the longest label, and the energy's the longest total.
        (should (string-match-p "^  Energy         300 / 2,000 kcal   [█▏▎▍▌▋▊▉░#.]+" text))
        (should (string-match-p "^  Carbohydrate               54 g$" text))
        (should (string-match-p "^  Breakfast \\[15%\\] +300 kcal\n    Rolled oats (Bob's) +80 g   +300 kcal$" text))
        (dolist (line (split-string text "\n"))
          (should (<= (string-width line) 80)))))))

(ert-deftest cibus-test-other-days ()
  "Food logged from a daily buffer of another day is logged on that day, by every means."
  (cibus-test--with-database
    (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
      (let* ((day (time-subtract (cibus--noon) (* 4 86400)))
             (date (cibus--date day))
             (later (cibus--date (time-add (cibus--noon) (* 2 86400))))
             (oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
             (cibus-ask-amount 'never)
             (cibus-meal-by-hour nil))
        (with-current-buffer (cibus-daily day)
          (cibus-test--answering '(:choices ("Rolled oats" "lunch"))
            (call-interactively #'cibus-log-food))
          (cibus-test--answering '(:choices ("dinner") :strings ("3017624010701" ""))
            (call-interactively #'cibus-scan))
          (cibus-test--answering '(:choices ("<<NEW>>" "Rolled oats" "<<DONE>>")
                                   :strings ("Stew" "200"))
            (call-interactively #'cibus-recipe)))
        (should (equal (alist-get 'created_on (car (cibus--rows 'recipes "1 = 1"))) date))
        (with-current-buffer "*Cibus Recipe*"
          (cibus-test--answering '(:strings ("150") :choices ("snack(s)"))
            (call-interactively #'cibus-recipe-log)))
        (with-current-buffer (cibus-daily (time-add (cibus--noon) (* 2 86400)))
          (cibus-test--answering '(:choices ("Rolled oats" "breakfast"))
            (call-interactively #'cibus-log-food)))
        (should (equal (mapcar #'car (cibus-test--entries '(logged)))
                       (list date date date later)))
        ;; Asked for from a daily buffer, the meal of each.
        (should (equal (mapcar #'car (cibus-test--entries '(meal)))
                       (list "lunch" "dinner" "snack(s)" "breakfast")))
        (ignore oats)))))

;;; Audit of 0.2.0

(ert-deftest cibus-test-distinct-texts ()
  "Candidates that share a text are told apart by their keys, and only they."
  (should (equal (cibus--distinct-texts '("Oats" "Milk" "Oats") '(1 2 3))
                 '("Oats #1" "Milk" "Oats #3")))
  (should (equal (cibus--distinct-texts nil nil) nil))
  (cibus-test--with-database
    (let ((a (cibus-test--food "Oats" :per "100 g" :kcal 375))
          (b (cibus-test--food "Oats" :per "100 g" :kcal 380))
          (c (cibus-test--food "Milk" :per "100 g" :kcal 61)))
      (pcase-let ((`(,candidates . ,info) (cibus--food-candidates)))
        (should (equal (sort (copy-sequence candidates) #'string<)
                       (sort (list (format "Oats #%s" a) (format "Oats #%s" b) "Milk")
                             #'string<)))
        (should (equal (plist-get (gethash "Milk" info) :id) c))))))

(ert-deftest cibus-test-many-foods ()
  "Completion over thousands of foods takes time in proportion to their number."
  (cibus-test--with-database
    (cibus--with-table 'foods
      (let ((c (tabularium-connection))
            (table (tabularium-schema-table (cibus--table 'foods))))
        (tabularium-db-execute c "BEGIN")
        (dotimes (i 4000)
          (tabularium-db-execute
           c (format "INSERT INTO %s (name, source, label, per) VALUES (?, 'label', 'us', '100 g')"
                     table)
           (list (format "Food %d" (% i 2000)))))
        (tabularium-db-execute c "COMMIT")))
    (let ((start (float-time)))
      (pcase-let ((`(,candidates . ,_) (cibus--food-candidates)))
        (should (= 4000 (length candidates)))
        (should (= 4000 (length (delete-dups (copy-sequence candidates))))))
      ;; Quadratic, it took minutes; linear, well under a few seconds.
      (should (< (- (float-time) start) 10)))))

(ert-deftest cibus-test-indexes ()
  "The date of an entry is declared indexed, and its foreign keys are indexed."
  (cibus-test--with-database
    (should (plist-get (tabularium-schema-column 'logged (cibus--table 'intake)) :index))
    (let ((indexes (cibus--with-table 'intake
                     (mapcar #'car (tabularium-db-query
                                    (tabularium-connection)
                                    "SELECT name FROM sqlite_master WHERE type = 'index' \
AND name LIKE 'tabularium%'")))))
      (dolist (index `(("ix" intake "logged") ("fk" intake "food_id")
                       ("fk" recipe-items "recipe_id")))
        (should (member (format "tabularium_%s_%s_%s" (nth 0 index)
                                (cibus--sql-table (nth 1 index)) (nth 2 index))
                        indexes))))))

(ert-deftest cibus-test-entry-at-end-of-line ()
  "An entry or ingredient is acted on from anywhere on its line."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (with-current-buffer (cibus-recipe-show recipe)
        (cibus-test--goto (current-buffer) "Lentils, dry")
        (end-of-line)
        (should (integerp (cibus--entry-at-point)))
        (cibus-recipe-edit-item)
        (with-current-buffer (tabularium-form-buffer)
          (should (derived-mode-p 'tabularium-form-mode))
          (should (= (cibus--number (tabularium-form-value 'amount)) 500)))))
    (let ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375)))
      (cibus-log oats 40 "g" "breakfast")
      (with-current-buffer (cibus-daily)
        (cibus-test--goto (current-buffer) "Breakfast")
        (should-error (cibus--entry-at-point) :type 'user-error)
        (should (equal (cibus--meal-at-point) "breakfast"))
        (cibus-test--goto (current-buffer) "Rolled oats")
        (end-of-line)
        (should (integerp (cibus--entry-at-point)))))))

(ert-deftest cibus-test-goal-amounts ()
  "A target or a minimum is positive; a maximum may be zero, and is then passed."
  (cibus-test--with-database
    (should-error (cibus-set-goal 'kcal "target" 0) :type 'user-error)
    (should-error (cibus-set-goal 'protein "minimum" -5) :type 'user-error)
    (should-error (cibus-set-goal 'sodium "maximum" -1) :type 'user-error)
    (cibus-set-goal 'transfat "maximum" 0)
    (pcase-let ((`((,nutrient ,kind ,amount)) (cibus--goals (cibus--date nil))))
      (should (equal (list nutrient kind) '("transfat" "maximum")))
      (should (= amount 0)))
    (let ((widths '(12 12 20)))
      (let ((none (cibus--nutrient-line 'transfat 0 '("transfat" "maximum" 0) widths))
            (some (cibus--nutrient-line 'transfat 0.5 '("transfat" "maximum" 0) widths)))
        ;; None eaten meets it; any at all passes it, by no percentage.
        (should (eq (cibus--bar-face "maximum" 0.0) 'cibus-bar-met))
        (should-not (string-match-p "%" none))
        (should-not (string-match-p "%" some))
        (should (text-property-any 0 (length some) 'face 'cibus-bar-over some))))))

(ert-deftest cibus-test-logged-without-meal ()
  "An entry without a meal is reported without one."
  (cibus-test--with-database
    (let* ((oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
           (id (cibus--insert 'intake `((logged . ,(cibus--date nil)) (food_id . ,oats)
                                        (amount . 40) (unit . "g")))))
      (should (equal (cibus--logged-text id)
                     (format-message "Logged `Rolled oats' (40 g) for today")))
      (with-current-buffer (cibus-daily)
        (should (string-match-p "^  Other" (buffer-string)))
        (cibus-test--goto (current-buffer) "  Other")
        (should-not (cibus--meal-at-point))
        (should (equal (cibus--targets) (list id)))))))

(ert-deftest cibus-test-commands ()
  "Logging has one command, `cibus-log-food'; `cibus-log' is for Lisp."
  (should (commandp #'cibus-log-food))
  (should-not (commandp #'cibus-log))
  (should-not (fboundp 'cibus-add))
  (should (eq (lookup-key cibus-daily-mode-map (kbd "L")) #'cibus-log-food)))

(ert-deftest cibus-test-recipe-scan-and-expunge ()
  "A barcode scanned into a recipe adds its food; X expunges an ingredient's food."
  (cibus-test--with-database
    (let ((recipe (cibus-test--stew)))
      (cibus-test--with-off `(("3017624010701" 200 ,cibus-test--nutella))
        (with-current-buffer (cibus-recipe-show recipe)
          (cibus-test--answering '(:strings ("30"))
            (cibus-recipe-scan recipe "3017624010701"))
          (should (string-match-p "Nutella (Ferrero) +30 g" (buffer-string)))
          (cibus-test--goto (current-buffer) "Nutella")
          (cibus-recipe-expunge)
          (should-not (cibus--rows 'foods "name = 'Nutella'"))
          (should-not (string-match-p "Nutella" (buffer-string)))
          (should (= 3 (length (cibus--rows 'recipe-items "recipe_id = ?" recipe)))))))))

(ert-deftest cibus-test-goto-day ()
  "A day read from the calendar is shown, from the daily buffer or elsewhere."
  (cibus-test--with-database
    (let ((day (encode-time (list 0 0 9 3 7 2026 nil -1 nil))))
      (cl-letf (((symbol-function 'org-read-date) (lambda (&rest _) day))
                ((symbol-function 'require) (lambda (&rest _) t)))
        (with-temp-buffer
          (cibus-daily-goto-day)))
      (with-current-buffer "*Cibus Daily*"
        (should (equal (cibus--date cibus-daily--day) "2026-07-03"))
        (should (string-match-p "Friday, July 3, 2026" (buffer-string)))))))

;;; Servings counted

(ert-deftest cibus-test-counted-serving-without-weight ()
  "A food given per slice, of unknown weight, is logged by the slice, and not by weight."
  (cibus-test--with-database
    (let ((pizza (cibus-test--food "Pizza, cheese" :per "serving" :serving_quantity 1
                                   :serving_unit "slice" :kcal 285 :protein 12)))
      (cibus--sync-servings)
      (should (cibus--blank-p (alist-get 'serving_g (cibus--row 'foods pizza))))
      (should (equal (cibus--food-units pizza) '("serving")))
      (should (equal (cibus--usual-amount pizza) '(1 . "serving")))
      (should (equal (cdr (cibus--food-count pizza)) "slice"))
      (should (= (car (cibus--food-count pizza)) 1))
      (should (equal (cibus--resolve-amount "2 slices" '(1 . "serving") nil pizza)
                     '(2.0 . "serving")))
      (should-not (cibus--resolve-amount "2 pieces" '(1 . "serving") nil pizza))
      (should (string-match-p "No weight for a serving"
                              (error-message-string
                               (should-error (cibus-log pizza 100 "g" "lunch")
                                             :type 'user-error))))
      (let ((id (cibus-log pizza 2 "serving" "lunch")))
        (should (equal (cibus--logged-text id)
                       (format-message "Logged `Pizza, cheese' (2 slices) under lunch for today")))
        (pcase-let ((`((,_ ,amount ,unit ,kcal)) (cibus-test--entries)))
          (should (equal (list amount unit kcal) '(2 "serving" 570))))
        (should (cibus--blank-p (alist-get 'grams (cibus--entry id)))))
      (with-current-buffer (cibus-daily)
        (should (string-match-p "Pizza, cheese +2 slices +570 kcal" (buffer-string)))))))

(ert-deftest cibus-test-counted-serving-with-weight ()
  "A food given per two slices of known weight is logged by the slice or by weight."
  (cibus-test--with-database
    (let ((bread (cibus-test--food "Rye bread" :per "serving" :serving_quantity 2
                                   :serving_unit "slice" :kcal 160)))
      (cibus--update 'foods bread '((serving_g . 60)))
      ;; The weight entered stays; a measure of mass is worked out.
      (cibus--sync-servings)
      (should (= (alist-get 'serving_g (cibus--row 'foods bread)) 60))
      (should (equal (cibus--food-units bread) '("g" "serving")))
      (should (equal (cibus--serving-text 2 "slice" 60) "2 slices (60 g)"))
      (should (equal (cibus--serving-text 1 "slice" nil) "1 slice"))
      (should (equal (cibus--resolve-amount "3 slices" '(1 . "serving") nil bread)
                     '(1.5 . "serving")))
      (cibus-log bread 90 "g" "breakfast")
      (cibus-log bread 1.5 "serving" "breakfast")
      (should (equal (mapcar #'cdr (cibus-test--entries))
                     '((90 "g" 240) (1.5 "serving" 240))))
      (with-current-buffer (cibus-daily)
        (should (string-match-p "Rye bread +3 slices +240 kcal" (buffer-string))))
      (cibus--update 'foods bread '((serving_unit . "g")))
      (cibus--sync-servings)
      (should (= (alist-get 'serving_g (cibus--row 'foods bread)) 2)))
    ;; Given per 100 g, a serving counted without a weight is no serving.
    (let ((cake (cibus-test--food "Cake" :per "100 g" :serving_quantity 1
                                  :serving_unit "piece" :kcal 350)))
      (should (equal (cibus--food-units cake) '("g")))
      (should (equal (cibus--usual-amount cake) '(100 . "g"))))))

(ert-deftest cibus-test-counted-food-form ()
  "A serving counted asks for its weight in the form, and the head shows both."
  (cibus-test--with-database
    (cibus-new-food 'us)
    (with-current-buffer (cibus-test--form)
      (should-not (memq 'serving_g (mapcar (lambda (c) (plist-get c :name))
                                           (tabularium-form-fields))))
      (cibus--form-set 'name "Pizza, pepperoni")
      (cibus--form-set 'serving_quantity "1")
      (tabularium-form-change-value 'serving_unit "slice")
      (tabularium-form-render)
      (let ((weight (cl-find 'serving_g (tabularium-form-fields)
                             :key (lambda (c) (plist-get c :name)))))
        (should weight)
        (should (equal (plist-get weight :label) "Serving weight (g)")))
      (should (string-match-p "Pizza, pepperoni, 1 slice$" (cibus--food-header)))
      (cibus--form-set 'serving_g "107")
      (should (string-match-p "Pizza, pepperoni, 1 slice (107 g)$" (cibus--food-header)))
      (cibus--form-set 'kcal "300")
      (tabularium-form-submit))
    (cibus-test--after-form)
    (let ((food (car (cibus--rows 'foods "name = 'Pizza, pepperoni'"))))
      (should (equal (alist-get 'serving_unit food) "slice"))
      (should (= (alist-get 'serving_g food) 107)))))

(ert-deftest cibus-test-counted-ingredient ()
  "An ingredient of unknown weight adds its nutrients, and asks for the recipe to be weighed."
  (cibus-test--with-database
    (let* ((pizza (cibus-test--food "Pizza, cheese" :per "serving" :serving_quantity 1
                                    :serving_unit "slice" :kcal 285))
           (oats (cibus-test--food "Rolled oats" :per "100 g" :kcal 375))
           (recipe (cibus-recipe-new "Odd lunch" nil nil)))
      (should (equal (cibus--ingredient-amount pizza) '(1 . "serving")))
      (cibus--recipe-add-item recipe pizza '(2 . "serving"))
      (cibus--recipe-add-item recipe oats '(100 . "g"))
      (with-current-buffer (cibus-recipe-show recipe)
        (let ((text (buffer-string)))
          (should (string-match-p "Pizza, cheese +2 slices +570 kcal" text))
          (should (string-match-p "Unknown weights" text))
          (should (string-match-p "Pizza, cheese: weigh the recipe whole" text))))
      (cibus-recipe-weigh recipe nil 400)
      (with-current-buffer (cibus-recipe-show recipe)
        (should-not (string-match-p "Unknown weights" (buffer-string))))
      ;; 945 kcal in 400 g.
      (should (= (cibus--round (cibus--number
                                (alist-get 'kcal (cibus--row 'recipes recipe))))
                 236.25)))))

(provide 'cibus-ert)

;;; cibus-ert.el ends here
