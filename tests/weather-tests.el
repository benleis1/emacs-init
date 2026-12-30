;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
;; Autoloading this mid-test would overwrite the `image-type-available-p' mock.
(require 'image)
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
  (let ((reports (my-weather--parse-reports my-weather-tests--reports)))
    (should (equal (my-weather--hourly-range reports "2026-01-01") '(50.0 40.0)))
    (should-not (my-weather--hourly-range reports "2026-01-02"))
    (pcase-let ((`(,total . ,time)
                 (my-weather--hourly-total reports "2026-01-01")))
      (should (< (abs (- total 0.05)) 1e-9))
      (should (equal time "01:53")))
    (should (equal (gethash "2026-01-01"
                            (my-weather--hourly-stats
                             reports #'my-weather--report-humidity))
                   '(85.0 90.0 80.0)))))

(ert-deftest my-weather-test-parse-skips-junk ()
  (should-not (my-weather--parse-reports "header\nERROR\na,b\n")))

(ert-deftest my-weather-test-entry-fills-gaps ()
  (let* ((empty (make-hash-table :test #'equal))
         (day (my-weather--entry
               '("2026-01-01" "M" "0.20" "M" "47.0" "M" "36.0")
               (my-weather--parse-reports my-weather-tests--reports)
               empty empty)))
    (should (< (abs (- (my-weather--day-rain day) 0.05)) 1e-9))
    (should (equal (my-weather--day-average day) 0.2))
    (should (equal (my-weather--day-hourly day) "01:53"))
    (should (equal (list (my-weather--day-max day) (my-weather--day-avgmax day)
                         (my-weather--day-min day) (my-weather--day-avgmin day)
                         (my-weather--day-partial day))
                   '(50.0 47.0 40.0 36.0 t)))
    (should (eq (my-weather--day-rain
                 (my-weather--entry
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
    (should (equal (my-weather--gradient-color 50 my-weather-air-colors) "#7f7f7f"))
    (should (equal (my-weather--gradient-color 500 my-weather-air-colors) "#ffffff")))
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
;;; rendering, on canned replies

(defvar my-weather-tests--now (encode-time '(0 30 14 3 1 2026 nil -1 "UTC0")))

(defun my-weather-tests--image (magic)
  (concat magic (make-string 6000 ?x)))

(defun my-weather-tests--reply (url)
  "Return the canned body for URL."
  (cond
   ((string-match-p "rcc-acis" url)
    (json-serialize
     '((meta . ((name . "Testville") (ll . [-122.3 47.4])))
       (data . [["2026-01-01" "0.10" "0.20" "48" "47.0" "35" "36.0"]
                ["2026-01-02" "T" "0.20" "50" "47.0" "40" "36.0"]
                ["2026-01-03" "M" "0.20" "M" "48.0" "M" "37.0"]]))))
   ((string-match-p "asos\\.py" url)
    "station,valid,p01i,tmpf,relh,mslp
SEA,2026-01-01 00:53,0.02,40.00,80.00,1010.00
SEA,2026-01-02 00:53,T,42.00,70.00,1000.00
SEA,2026-01-03 00:53,0.02,41.00,85.00,1012.00
SEA,2026-01-03 01:53,T,43.00,90.00,1014.00
SEA,2026-01-03 02:53,M,M,M,M
")
   ((string-match-p "archive-api" url)
    "{\"daily\":{\"time\":[\"2026-01-01\",\"2026-01-02\",\"2026-01-03\"],\"sunrise\":[\"2026-01-01T07:57\",\"2026-01-02T07:57\",\"2026-01-03T07:56\"],\"sunset\":[\"2026-01-01T16:28\",\"2026-01-02T16:29\",null],\"daylight_duration\":[30660,30720,30780],\"sunshine_duration\":[3600,null,7200]},\"hourly\":{\"time\":[\"2026-01-03T09:00\",\"2026-01-03T10:00\"],\"sunshine_duration\":[1800,3600]}}")
   ((string-match-p "current=us_aqi" url)
    (concat "[" (string-join
                 (make-list 63 "{\"current\":{\"time\":\"2026-01-03T14:00\",\"us_aqi\":42}}")
                 ",")
            "]"))
   ((string-match-p "n0q_0\\.json" url)
    "{\"meta\":{\"valid\":\"2026-01-03T14:00:00Z\"}}")
   ((string-match-p "current=temperature_2m" url)
    (concat "[" (string-join
                 (make-list 63 "{\"current\":{\"time\":\"2026-01-03T14:00\",\"temperature_2m\":45.2}}")
                 ",")
            "]"))
   ((string-match-p "current=total_column" url)
    (concat "[" (string-join
                 (make-list 63 "{\"current\":{\"time\":\"2026-01-03T14:00\",\"total_column_integrated_water_vapour\":20.5,\"wind_speed_850hPa\":40,\"wind_direction_850hPa\":200}}")
                 ",")
            "]"))
   ((string-match-p "air-quality" url)
    "{\"hourly\":{\"time\":[\"2026-01-01T00:00\",\"2026-01-02T00:00\",\"2026-01-03T00:00\",\"2026-01-03T01:00\"],\"us_aqi\":[20,80,30,null]}}")
   ((string-match-p "observations/latest" url)
    "{\"geometry\":{\"coordinates\":[-122.3,47.4]},\"properties\":{\"timestamp\":\"2026-01-03T14:00:00+00:00\",\"textDescription\":\"Cloudy\",\"icon\":null,\"temperature\":{\"value\":5},\"dewpoint\":{\"value\":2},\"relativeHumidity\":{\"value\":81},\"windSpeed\":{\"value\":10},\"windDirection\":{\"value\":180},\"windGust\":{\"value\":null},\"seaLevelPressure\":{\"value\":101300},\"visibility\":{\"value\":16093}}}")
   ((string-match-p "/points/" url)
    "{\"properties\":{\"forecast\":\"https://example.test/forecast\"}}")
   ((string-match-p "example\\.test/forecast" url)
    "{\"properties\":{\"periods\":[{\"name\":\"Today\",\"startTime\":\"2026-01-03T06:00\",\"temperature\":45,\"temperatureUnit\":\"F\",\"shortForecast\":\"Rain\",\"detailedForecast\":\"Rain all day.\"}]}}")
   ((string-match-p "DescribeDomains\\|wmts" url)
    "<Domain>2026-01-03T13:00:00Z/2026-01-03T14:00:00Z/PT10M</Domain>")
   ((string-match-p "image/jpeg" url) (my-weather-tests--image "\xff\xd8\xff\xe0"))
   ((string-match-p "image/png" url) (my-weather-tests--image "\x89PNG\r\n\x1a\n"))
   ((string-match-p "tigerweb" url)
    "{\"features\":[{\"geometry\":{\"coordinates\":[[-122,47],[-121,48]]}}]}")
   (t (error "Unexpected request: %s" url))))

;; Void on an Emacs built without window-system support, as on CI.
(defvar image-types)

(defmacro my-weather-tests--with-dashboard (graphic &rest body)
  "Run BODY in a loaded dashboard, as a graphical one if GRAPHIC."
  (declare (indent 1))
  `(let ((format-time (symbol-function 'format-time-string))
         (my-weather-station "KSEA")
         (my-weather-timezone "UTC0")
         (my-weather-units 'imperial)
         ;; `create-image' rejects svg on an Emacs built without it.
         (image-types (cons 'svg (bound-and-true-p image-types)))
         (graphic ,graphic))
     (cl-letf (((symbol-function 'format-time-string)
                (lambda (format &optional time zone)
                  (funcall format-time format (or time my-weather-tests--now) zone)))
               ((symbol-function 'my-weather--get)
                (lambda (url callback &optional errback _)
                  (condition-case err
                      (funcall callback (my-weather-tests--reply url))
                    (error (funcall (or errback #'my-weather--complain)
                                    (error-message-string err))))
                  nil))
               ((symbol-function 'display-graphic-p) (lambda (&rest _) graphic))
               ((symbol-function 'face-foreground) (lambda (&rest _) "gray"))
               ((symbol-function 'color-name-to-rgb)
                (lambda (&rest _) (list 0.5 0.5 0.5)))
               ((symbol-function 'image-type-available-p) (lambda (_) graphic))
               ((symbol-function 'default-font-height) (lambda () 16))
               ((symbol-function 'default-font-width) (lambda () 8))
               ((symbol-function 'window-default-line-height) (lambda (&rest _) 18))
               ((symbol-function 'window-body-width) (lambda (&rest _) 800))
               ((symbol-function 'window-body-height) (lambda (&rest _) 600))
               ((symbol-function 'image-size) (lambda (&rest _) '(486 . 560))))
       (when (get-buffer "*weather*")
         (kill-buffer "*weather*"))
       (my-weather--load my-weather-station my-weather-timezone 3)
       (with-current-buffer "*weather*"
         ,@body))))

(defun my-weather-tests--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest my-weather-test-render-tables ()
  (my-weather-tests--with-dashboard nil
    (should (string-match-p "Conditions.*Cloudy" (my-weather-tests--text)))
    (should (string-match-p "Today: 45 °F, Rain" (my-weather-tests--text)))
    (pcase-dolist (`(,show ,daily ,hourly)
                   '((my-weather-show-rain
                      "3-day total +│ +0\\.12 │ +0\\.60" "Total +│ +0\\.02")
                     (my-weather-show-sun
                      "3-day total .*25:36 │ +3:00" "Total +│ +1:30")
                     (my-weather-show-temperature
                      "3-day mean +│ +47 │ +47 │ +39 │ +36" "Mean +│ +42")
                     (my-weather-show-humidity
                      "2026-01-03 +│ +88 │ +90 │ +85 " "Mean +│ +88")
                     (my-weather-show-pressure
                      "2026-01-02 +│ +29\\.53 " "Mean +│ +29\\.91")
                     (my-weather-show-air
                      "3-day mean +│ +43 │ +43 │ +43" "Mean +│ +30")))
      (funcall show)
      (should (string-match-p daily (my-weather-tests--text)))
      (my-weather-toggle-period)
      (should (string-match-p hourly (my-weather-tests--text)))
      (my-weather-toggle-period))))

(ert-deftest my-weather-test-render-graphs ()
  (my-weather-tests--with-dashboard t
    (dolist (show '(my-weather-show-rain my-weather-show-sun
                    my-weather-show-temperature my-weather-show-humidity
                    my-weather-show-pressure my-weather-show-air))
      (funcall show)
      (my-weather-toggle-view)
      (dotimes (_ 2)
        (goto-char (point-min))
        (should (text-property-search-forward
                 'display 'image (lambda (type spec) (eq (car-safe spec) type))))
        (my-weather-toggle-period))
      (my-weather-toggle-view))))

(ert-deftest my-weather-test-render-error-is-not-a-fetch-error ()
  (my-weather-tests--with-dashboard nil
    (let ((calls 0))
      (cl-letf (((symbol-function 'my-weather--day-hours)
                 (lambda (&rest _) (setq calls (1+ calls)) (error "Boom"))))
        (my-weather--load my-weather-station my-weather-timezone 3))
      (should (= calls 1)))))

(ert-deftest my-weather-test-conditions-precede-daily-data ()
  (let ((reply (symbol-function 'my-weather-tests--reply)))
    (cl-letf (((symbol-function 'my-weather-tests--reply)
               (lambda (url)
                 (if (string-match-p "rcc-acis" url)
                     (error "Offline")
                   (funcall reply url)))))
      (my-weather-tests--with-dashboard nil
        (should (string-match-p "Could not load" (my-weather-tests--text)))
        (should (string-match-p "Conditions.*Cloudy" (my-weather-tests--text)))
        (should (string-match-p "Today: 45 °F, Rain"
                                (my-weather-tests--text)))))))

(ert-deftest my-weather-test-failed-load-refetches-current ()
  (my-weather-tests--with-dashboard nil
    ;; As though the observation were still on its way.
    (setq my-weather--observation nil)
    (let ((reply (symbol-function 'my-weather-tests--reply)))
      (cl-letf (((symbol-function 'my-weather-tests--reply)
                 (lambda (url)
                   (if (string-match-p "rcc-acis" url)
                       (error "Offline")
                     (funcall reply url)))))
        (my-weather--load my-weather-station my-weather-timezone 5)))
    (should my-weather--observation)))
