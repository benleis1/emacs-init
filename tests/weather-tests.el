;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'weather-dash)

(defconst my-weather-tests--reports
  "station,valid,p01i,tmpf,relh,mslp
SEA,2026-01-01 00:53,0.02,40.00,80.00,1010.00
SEA,2026-01-01 01:53,0.03,50.00,90.00,1020.00
SEA,2026-01-02 00:53,M,M,M,M
")

(defun my-weather-tests--get (url)
  "Fetch URL and return (ok BODY) or (error TEXT)."
  (let* ((result nil)
         (deadline (+ (float-time) 10))
         (process (my-weather--get url
                                   (lambda (body) (setq result (list 'ok body)))
                                   (lambda (text) (setq result (list 'error text))))))
    (while (and (not result) (< (float-time) deadline))
      (accept-process-output process 0.1))
    result))

(ert-deftest my-weather-test-get-success ()
  (skip-unless (executable-find "curl"))
  (let ((file (make-temp-file "weather" nil nil "hello")))
    (unwind-protect
        (should (equal (my-weather-tests--get (concat "file://" file))
                       '(ok "hello")))
      (delete-file file))))

(ert-deftest my-weather-test-get-curl-failure ()
  (skip-unless (executable-find "curl"))
  ;; Nothing listens on port 1, so this needs no network.
  (pcase-let ((`(,kind ,text) (my-weather-tests--get "http://127.0.0.1:1/x")))
    (should (eq kind 'error))
    (should (string-match-p "\\`127\\.0\\.0\\.1:1: curl: (7)" text))))

(ert-deftest my-weather-test-get-missing-curl ()
  (let ((exec-path nil))
    (pcase-let ((`(,kind ,text) (my-weather-tests--get "http://127.0.0.1:1/x")))
      (should (eq kind 'error))
      (should (string-match-p "curl" text)))))

(ert-deftest my-weather-test-curl-error-text ()
  (should (equal (my-weather--curl-error
                  "https://example.com/a?b=1" 28 "partialcurl: (28) Timed out\n")
                 "example.com: curl: (28) Timed out"))
  (should (equal (my-weather--curl-error "https://example.com/a" 15 "")
                 "example.com: curl failed with status 15")))

(ert-deftest my-weather-test-hourly-summaries ()
  (let ((reports my-weather-tests--reports))
    (should (equal (my-weather--hourly-range reports "2026-01-01") '(50.0 40.0)))
    (should-not (my-weather--hourly-range reports "2026-01-02"))
    (pcase-let ((`(,total . ,time)
                 (my-weather--hourly-total reports "2026-01-01")))
      (should (< (abs (- total 0.05)) 1e-9))
      (should (equal time "01:53")))
    (should (equal (gethash "2026-01-01" (my-weather--hourly-stats reports 4))
                   '(85.0 90.0 80.0)))))

(ert-deftest my-weather-test-entry-fills-gaps ()
  (let ((empty (make-hash-table :test #'equal)))
    (pcase-let ((`(,_ ,rain ,average ,hourly ,temps)
                 (my-weather--entry
                  '("2026-01-01" "M" "0.20" "M" "47.0" "M" "36.0")
                  my-weather-tests--reports empty empty)))
      (should (< (abs (- rain 0.05)) 1e-9))
      (should (equal average 0.2))
      (should (equal hourly "01:53"))
      (should (equal temps '(50.0 47.0 40.0 36.0 t))))
    (should (eq (nth 1 (my-weather--entry
                        '("2026-01-01" "T" "M" "45" "47" "35" "36")
                        nil empty empty))
                'trace))))

(ert-deftest my-weather-test-air-stats ()
  (let ((stats (my-weather--air-stats
                "{\"hourly\":{\"time\":[\"2026-01-01T00:00\",\"2026-01-01T01:00\",\"2026-01-01T02:00\",\"2026-01-01T03:00\"],\"us_aqi\":[20,null,40,90]}}"
                "2026-01-01T02:30")))
    (should (equal (gethash "2026-01-01" stats) '(30.0 40 20)))))

(ert-deftest my-weather-test-map-helpers ()
  (let ((my-weather-air-colors '((0 . "#000000") (100 . "#ffffff"))))
    (should (equal (my-weather--air-color 50) "#7f7f7f"))
    (should (equal (my-weather--air-color 500) "#ffffff")))
  (should (equal (my-weather--latest-frame
                  "<Domain>2026-01-01/2026-01-01T13:50:00Z/PT10M,2026-01-01T14:10:00Z/2026-01-01T20:10:00Z/PT10M</Domain>")
                 "2026-01-01T20:10:00Z"))
  (should (equal (my-weather--satellite-layer '(47.4 -122.3))
                 "GOES-West_ABI_GeoColor"))
  (should-not (my-weather--satellite-layer '(13.5 144.8))))

(ert-deftest my-weather-test-formatting ()
  (let ((my-weather-units 'imperial))
    (should (equal (my-weather--number 1.0) "1.00"))
    (should (equal (my-weather--temperature 212) "212")))
  (let ((my-weather-units 'metric))
    (should (equal (my-weather--number 1.0) "25.4"))
    (should (equal (my-weather--temperature 212) "100")))
  (should (equal (my-weather--duration 3660) "1:01"))
  (should (equal (my-weather--duration nil) "-"))
  (should (equal (my-weather--code "SEA") "KSEA"))
  (should (equal (my-weather--code "PANC") "PANC"))
  (should-not (my-weather--code "s36")))
