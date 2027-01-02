;;; weather-dash.el --- Weather dashboard  -*- lexical-binding: t; -*-

;;; Commentary:

;; `M-x my-weather' shows current conditions, rain, sun, temperature,
;; humidity, pressure and air quality for a US airport weather station.
;; In graphical Emacs the current conditions include satellite and air
;; quality maps.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'svg)
(require 'transient)

;; Undefined in Emacs builds without window-system support.
(declare-function image-size "image.c" (spec &optional pixels frame))

;;; measured weather

(defcustom my-weather-station "KSEA"
  "ICAO code of the airport weather station for the weather dashboard."
  :type 'string
  :group 'applications)

(defcustom my-weather-timezone "America/Los_Angeles"
  "Time zone of `my-weather-station'."
  :type 'string
  :group 'applications)

(defcustom my-weather-days 30
  "Number of days the weather dashboard opens with."
  :type 'natnum
  :group 'applications)

(defun my-weather--complain (text)
  (message "Weather: %s" text))

(defun my-weather--curl-error (url status output)
  "Describe the failure of curl on URL from its exit STATUS and OUTPUT."
  (format "%s: %s"
          (if (string-match "//\\([^/?]+\\)" url) (match-string 1 url) url)
          ;; OUTPUT may hold part of the body ahead of the error.
          (if (string-match "curl: ([0-9]+).*" output)
              (match-string 0 output)
            (format "curl failed with status %s" status))))

(defun my-weather--get (url callback &optional errback binary)
  "Fetch URL in the background, then call CALLBACK with its body.
If curl or CALLBACK fails, call ERRBACK with a description.
The body is raw bytes if BINARY is non-nil.
Return the curl process, or nil if it could not start."
  (let ((output (generate-new-buffer " *weather-fetch*" t))
        (fail (or errback #'my-weather--complain)))
    (when binary
      (with-current-buffer output (set-buffer-multibyte nil)))
    (condition-case err
        (make-process
         :name "weather-fetch"
         :buffer output
         :command (list "curl" "-q" "-sS" "-f" "-L" "--max-time" "30"
                        "--retry" "3" "--retry-max-time" "60" url)
         :coding (if binary 'binary 'utf-8)
         :connection-type 'pipe
         :noquery t
         :sentinel
         (lambda (process _event)
           (unless (process-live-p process)
             (let ((text (with-current-buffer output (buffer-string)))
                   (status (process-exit-status process)))
               (kill-buffer output)
               (condition-case err
                   (if (eql status 0)
                       (funcall callback text)
                     (funcall fail (my-weather--curl-error url status text)))
                 (error (funcall fail (error-message-string err))))))))
      (error
       (kill-buffer output)
       (funcall fail (error-message-string err))
       nil))))

(defun my-weather--json (string)
  "Parse the JSON STRING into alists and lists, with null and false as nil."
  (json-parse-string string :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun my-weather--guard (function errback)
  "Wrap FUNCTION so its errors go to ERRBACK, not to the caller's."
  (lambda (&rest args)
    (condition-case err
        (apply function args)
      (error (funcall errback (error-message-string err))))))

(defun my-weather--hourly-reports (station timezone first last callback errback)
  "Pass CALLBACK the hourly reports at STATION from date FIRST through LAST.
TIMEZONE is the station's.  ERRBACK is as for `my-weather--get'."
  (pcase-let ((`(,year1 ,month1 ,day1) (mapcar #'string-to-number (split-string first "-")))
              (`(,year2 ,month2 ,day2) (mapcar #'string-to-number (split-string last "-"))))
    (my-weather--get
     (format "https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?station=%s&data=p01i&data=tmpf&data=relh&data=mslp&tz=%s&format=onlycomma&report_type=3&year1=%d&month1=%d&day1=%d&%s"
             ;; Mesonet drops the K from US station codes.
             (replace-regexp-in-string "\\`K" "" station)
             (url-hexify-string timezone)
             year1 month1 day1
             (format-time-string "year2=%Y&month2=%m&day2=%d"
                                 (encode-time 0 0 12 (1+ day2) month2 year2)))
     callback errback)))

(cl-defstruct my-weather--report
  "One hour of weather.  Values are nil if unknown.
RAIN is inches or `trace', AIR the US AQI and SUNSHINE seconds."
  date time hour rain temp humidity pressure air sunshine)

(cl-defstruct my-weather--day
  "One day of weather.  Values are nil if unknown.
RAIN is inches or `trace', AVERAGE inches.  HOURLY is the time of the last
hourly report when RAIN was summed from them.  Temperatures are Fahrenheit;
PARTIAL is non-nil if MAX or MIN came from hourly reports.  HUMIDITY
\(percent), PRESSURE (hPa) and AIR (US AQI) are (MEAN MAX MIN).  SUNRISE and
SUNSET are strings; DAYLIGHT and SUNSHINE are seconds."
  date rain average hourly max avgmax min avgmin partial
  humidity pressure air sunrise sunset daylight sunshine)

(defun my-weather--parse-reports (csv)
  "Return the reports in the Mesonet CSV, which may be nil."
  (let ((number (lambda (value)
                  (and value (string-match-p "\\`-?[0-9.]+\\'" value)
                       (string-to-number value)))))
    ;; The first line names the columns.  Lines without a time are skipped.
    (delq nil
          (mapcar
           (lambda (line)
             (pcase-let ((`(,_ ,valid ,rain ,temp ,humidity ,pressure)
                          (split-string line ",")))
               (when valid
                 (pcase-let ((`(,date ,time) (split-string valid " ")))
                   (when time
                     (make-my-weather--report
                      :date date :time time :hour (string-to-number time)
                      :rain (if (equal rain "T") 'trace (funcall number rain))
                      :temp (funcall number temp)
                      :humidity (funcall number humidity)
                      :pressure (funcall number pressure)))))))
           (cdr (split-string (or csv "") "\n" t))))))

(defun my-weather--on-date (reports date)
  "Return those of REPORTS made on DATE."
  (seq-filter (lambda (report) (equal (my-weather--report-date report) date))
              reports))

(defun my-weather--hourly-range (reports date)
  "Return (MAX MIN) temperature in REPORTS for DATE, or nil."
  (when-let* ((temps (delq nil (mapcar #'my-weather--report-temp
                                       (my-weather--on-date reports date)))))
    (list (apply #'max temps) (apply #'min temps))))

(defun my-weather--hourly-stats (reports value)
  "Return a table from date to (MEAN MAX MIN) of VALUE of each of REPORTS."
  (let ((values (make-hash-table :test #'equal)))
    (dolist (report reports)
      (when-let* ((number (funcall value report)))
        (push number (gethash (my-weather--report-date report) values))))
    (my-weather--summarize values)))

(defun my-weather--summarize (values)
  "Return a table from date to (MEAN MAX MIN) of the lists in VALUES."
  (let ((stats (make-hash-table :test #'equal)))
    (maphash (lambda (date numbers)
               (puthash date
                        (list (/ (apply #'+ 0.0 numbers) (length numbers))
                              (apply #'max numbers)
                              (apply #'min numbers))
                        stats))
             values)
    stats))

(defun my-weather--hourly-total (reports date)
  "Return (INCHES . TIME) summed from REPORTS for DATE, or nil.
INCHES may be `trace'.  TIME is that of the latest report."
  (let* ((on-date (my-weather--on-date reports date))
         (rains (delq nil (mapcar #'my-weather--report-rain on-date))))
    (when rains
      (let ((total (apply #'+ 0.0 (seq-filter #'numberp rains))))
        (cons (if (and (= total 0) (memq 'trace rains)) 'trace total)
              (my-weather--report-time (car (last on-date))))))))

(defun my-weather--hour-values (body key date &optional shift)
  "Return a table from hour of DATE to the hourly KEY values in JSON BODY.
SHIFT is added to each time's hour."
  (let ((hourly (alist-get 'hourly (my-weather--json body)))
        (values (make-hash-table)))
    (seq-mapn (lambda (time value)
                (when (string-prefix-p date time)
                  (puthash (+ (string-to-number (substring time 11 13)) (or shift 0))
                           value values)))
              (alist-get 'time hourly) (alist-get key hourly))
    values))

(defun my-weather--day-hours (reports date last air sunshine)
  "Return a report for each hour of DATE from 0 through LAST.
REPORTS are the hourly reports; AIR and SUNSHINE are tables by hour."
  (let ((table (make-hash-table)))
    (dolist (report (my-weather--on-date reports date))
      (puthash (my-weather--report-hour report) report table))
    (mapcar (lambda (hour)
              (let ((report (if-let* ((found (gethash hour table)))
                                (copy-my-weather--report found)
                              (make-my-weather--report :date date :hour hour))))
                (setf (my-weather--report-air report) (gethash hour air)
                      (my-weather--report-sunshine report)
                      (gethash hour sunshine))
                report))
            (number-sequence 0 last))))

;;; weather dashboard

(defcustom my-weather-popup nil
  "Non-nil means show the weather dashboard in a centered popup."
  :type 'boolean
  :group 'applications)

(defcustom my-weather-units 'imperial
  "Units for the weather dashboard."
  :type '(choice (const imperial) (const metric))
  :group 'applications)

(defcustom my-weather-rain-colors '("#1e3a8a" . "#93c5fd")
  "Gradient of the rainfall graph's bars, as (BOTTOM . TOP) colors."
  :type '(cons color color)
  :group 'applications)

(defcustom my-weather-humidity-colors '("#b68a14" . "#3cb371")
  "Gradient of the rainfall graph's bars, as (BOTTOM . TOP) colors."
  :type '(cons color color)
  :group 'applications)

(defface my-weather-sun
  '((t :foreground "goldenrod"))
  "Sunshine bars in the sun graph."
  :group 'applications)

(defcustom my-weather-temperature-colors
  '((15 . "#ffffff")
    (32 . "#3b82f6")
    (50 . "#22c55e")
    (62 . "#facc15")
    (74 . "#f97316")
    (88 . "#ef4444")
    (102 . "#a855f7"))
  "Gradient of the temperature graph's bars, coldest first.
Each element is (FAHRENHEIT . COLOR)."
  :type '(alist :key-type number :value-type color)
  :group 'applications)

(defface my-weather-normal
  '((((background dark)) :foreground "white")
    (t :foreground "black"))
  "Average maximum and minimum lines in the temperature graph."
  :group 'applications)

(defcustom my-weather-pressure-colors
  '((995 . "#4338ca")
    (1013 . "#9370db")
    (1030 . "#f472b6"))
  "Gradient of the pressure graph's bars, lowest first.
Each element is (HPA . COLOR)."
  :type '(alist :key-type number :value-type color)
  :group 'applications)

(defcustom my-weather-air-colors
  '((25 . "#22c55e")
    (75 . "#facc15")
    (125 . "#f97316")
    (175 . "#ef4444")
    (250 . "#a855f7")
    (350 . "#7f1d1d"))
  "Gradient of the air quality graph's bars, cleanest first.
Each element is (AQI . COLOR), following the EPA categories."
  :type '(alist :key-type number :value-type color)
  :group 'applications)

(defcustom my-weather-moisture-colors
  '((5 . "#a8a29e")
    (10 . "#d9f99d")
    (20 . "#22c55e")
    (30 . "#3b82f6")
    (45 . "#a855f7"))
  "Gradient of the moisture map, driest first.
Each element is (MILLIMETERS . COLOR) of precipitable water."
  :type '(alist :key-type number :value-type color)
  :group 'applications)

(defface my-weather-daylight
  '((t :inherit shadow))
  "Daylight without sunshine in the sun graph."
  :group 'applications)

(defface my-weather-header
  '((((background dark)) :background "gray30")
    (t :background "gray85"))
  "Header row of the rainfall tables."
  :group 'applications)

(defface my-weather-total
  '((((background dark)) :background "gray22")
    (t :background "gray93"))
  "Total and mean rows of the weather tables."
  :group 'applications)

(defface my-weather-grid-divider
  '((((background dark)) :foreground "gray60" :inverse-video t)
    (t :foreground "gray40" :inverse-video t))
  "Vertical lines of the rainfall tables."
  :group 'applications)

(defface my-weather-grid-top
  '((((background dark)) :overline "gray60")
    (t :overline "gray40"))
  "Top line of the rainfall tables."
  :group 'applications)

(defface my-weather-grid-bottom
  '((((background dark)) :underline (:color "gray60" :position t))
    (t :underline (:color "gray40" :position t)))
  "Line under each row of the rainfall tables."
  :group 'applications)

(defvar-local my-weather--name nil)
(defvar-local my-weather--days nil
  "The `my-weather--day' structs shown, oldest first.")
(defvar-local my-weather--selected 0
  "Index of the day under point in the table.")
(defvar-local my-weather--chart-size nil
  "Window (WIDTH . HEIGHT) in pixels that the graph was drawn for.")
(defvar-local my-weather--map-width nil
  "Window width in pixels the maps were last laid out for.")
(defvar-local my-weather--location nil
  "(LATITUDE LONGITUDE) of the station.")
(defvar-local my-weather--observation nil
  "Latest observation alist, an error string, or nil while loading.")
(defvar-local my-weather--satellite nil
  "List of (TIME IMAGE), an error string, or nil while loading.")
(defvar-local my-weather--radar nil
  "List of (TIME IMAGE), an error string, or nil while loading.")
(defvar-local my-weather--air-map nil
  "List of (TIME IMAGE), an error string, or nil while loading.")
(defvar-local my-weather--temperature-map nil
  "List of (TIME IMAGE), an error string, or nil while loading.")
(defvar-local my-weather--moisture-map nil
  "List of (TIME IMAGE), an error string, or nil while loading.")
(defvar-local my-weather--forecast nil
  "List of today's forecast periods, an error string, or nil while loading.")
(defvar-local my-weather--status nil
  "Text shown while the buffer has no data.")
(defvar-local my-weather--view 'table)
(defvar-local my-weather--mode 'current)
(defvar-local my-weather--period 'daily)
(defvar-local my-weather--hours nil
  "Today's `my-weather--report' for each hour so far, oldest first.")

(defun my-weather--mean (numbers)
  "Return the mean of NUMBERS, or nil if there are none."
  (and numbers (/ (apply #'+ 0.0 numbers) (length numbers))))

(defun my-weather--today-date (&optional timezone)
  "Return the date in TIMEZONE, by default the station's."
  (format-time-string "%F" nil (or timezone my-weather-timezone)))

(defun my-weather--convert (inches)
  (if (eq my-weather-units 'metric) (* 25.4 inches) inches))

(defun my-weather--number (inches)
  (if inches
      (format (if (eq my-weather-units 'metric) "%.1f" "%.2f")
              (my-weather--convert inches))
    "-"))

(defun my-weather--inches (day)
  (let ((rain (my-weather--day-rain day)))
    (if (numberp rain) rain 0.0)))

(defun my-weather--amount (rain)
  (pcase rain
    ('nil "-")
    ('trace "T")
    (inches (my-weather--number inches))))

(defun my-weather--rain-row (day)
  (list (list (my-weather--day-date day)
              (my-weather--amount (my-weather--day-rain day))
              (my-weather--number (my-weather--day-average day)))
        (if-let* ((time (my-weather--day-hourly day)))
            (format "  (hourly, through %s)" time)
          "")))

(defun my-weather--rain-total ()
  "Return the total cells.  The average is unknown if any day lacks one."
  (let ((averages (mapcar #'my-weather--day-average my-weather--days)))
    (list (format "%d-day total" (length my-weather--days))
          (my-weather--number
           (apply #'+ 0.0 (mapcar #'my-weather--inches my-weather--days)))
          (my-weather--number
           (unless (memq nil averages) (apply #'+ 0.0 averages))))))

(defun my-weather--fetch-sun (location timezone first last callback errback)
  "Pass CALLBACK the sun entries at LOCATION from date FIRST through LAST.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'.
CALLBACK also gets the table of LAST's sunshine by hour."
  (my-weather--get
   (format "https://archive-api.open-meteo.com/v1/archive?latitude=%s&longitude=%s&start_date=%s&end_date=%s&daily=sunrise,sunset,daylight_duration,sunshine_duration&hourly=sunshine_duration&timezone=%s"
           (car location) (cadr location) first last
           (url-hexify-string timezone))
   (lambda (body)
     (let ((daily (alist-get 'daily (my-weather--json body))))
       (funcall callback
                (seq-mapn (lambda (rise set daylight sunshine)
                            (list (and rise (substring rise 11)) (and set (substring set 11))
                                  daylight sunshine))
                          (alist-get 'sunrise daily) (alist-get 'sunset daily)
                          (alist-get 'daylight_duration daily)
                          (alist-get 'sunshine_duration daily))
                ;; Each sum covers the hour before its time.
                (my-weather--hour-values body 'sunshine_duration last -1))))
   errback))

(defun my-weather--air-stats (body now)
  "Return a table from date to (MEAN MAX MIN) AQI in BODY through time NOW."
  (let ((hourly (alist-get 'hourly (my-weather--json body)))
        (values (make-hash-table :test #'equal)))
    (seq-mapn (lambda (time aqi)
                ;; Later hours are forecasts.
                (when (and aqi (not (string< now time)))
                  (push aqi (gethash (substring time 0 10) values))))
              (alist-get 'time hourly) (alist-get 'us_aqi hourly))
    (my-weather--summarize values)))

(defun my-weather--fetch-air (location timezone first last callback errback)
  "Pass CALLBACK the AQI stats at LOCATION from date FIRST through LAST.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'.
CALLBACK also gets the table of LAST's AQI by hour."
  (my-weather--get
   (format "https://air-quality-api.open-meteo.com/v1/air-quality?latitude=%s&longitude=%s&start_date=%s&end_date=%s&hourly=us_aqi&timezone=%s"
           (car location) (cadr location) first last
           (url-hexify-string timezone))
   (lambda (body)
     (funcall callback
              (my-weather--air-stats
               body (format-time-string "%FT%H:%M" nil timezone))
              (my-weather--hour-values body 'us_aqi last)))
   errback))

(defun my-weather--duration (seconds)
  "Format SECONDS as hours:minutes."
  (if seconds
      (let ((minutes (round seconds 60)))
        (format "%d:%02d" (/ minutes 60) (% minutes 60)))
    "-"))

(defun my-weather--sun-row (day)
  (list (list (my-weather--day-date day)
              (or (my-weather--day-sunrise day) "-")
              (or (my-weather--day-sunset day) "-")
              (my-weather--duration (my-weather--day-daylight day))
              (my-weather--duration (my-weather--day-sunshine day)))
        ;; The model fills in the rest of today with its forecast.
        (if (equal (my-weather--day-date day) (my-weather--today-date))
            "  (includes forecast)"
          "")))

(defun my-weather--sun-total ()
  (let ((total (lambda (field)
                 (let ((known (delq nil (mapcar field my-weather--days))))
                   (my-weather--duration (and known (apply #'+ known)))))))
    (list (format "%d-day total" (length my-weather--days)) "" ""
          (funcall total #'my-weather--day-daylight)
          (funcall total #'my-weather--day-sunshine))))

(defun my-weather--degrees (fahrenheit)
  (if (eq my-weather-units 'metric) (/ (- fahrenheit 32) 1.8) fahrenheit))

(defun my-weather--temperature (fahrenheit)
  (if fahrenheit (format "%.0f" (my-weather--degrees fahrenheit)) "-"))

(defun my-weather--temperature-row (day)
  (list (cons (my-weather--day-date day)
              (mapcar #'my-weather--temperature
                      (list (my-weather--day-max day)
                            (my-weather--day-avgmax day)
                            (my-weather--day-min day)
                            (my-weather--day-avgmin day))))
        (if (my-weather--day-partial day) "  (includes hourly, so far)" "")))

(defun my-weather--mean-cells (formatter values)
  "Return the mean cells, skipping unknown ones.
Average what each of VALUES returns for the days and format with FORMATTER."
  (cons (format "%d-day mean" (length my-weather--days))
        (mapcar (lambda (value)
                  (funcall formatter
                           (my-weather--mean
                            (delq nil (mapcar value my-weather--days)))))
                values)))

(defun my-weather--columns (stats)
  "Return functions reading the mean, maximum and minimum of a day's STATS."
  (mapcar (lambda (column) (lambda (day) (nth column (funcall stats day))))
          '(0 1 2)))

(defun my-weather--whole (value)
  (format "%.0f" value))

(defun my-weather--percent (value)
  (if value (my-weather--whole value) "-"))

(defun my-weather--pressure-value (hpa)
  (if (eq my-weather-units 'metric) hpa (* 0.02953 hpa)))

(defun my-weather--pressure (hpa)
  (if hpa
      (format (if (eq my-weather-units 'metric) "%.1f" "%.2f")
              (my-weather--pressure-value hpa))
    "-"))

(defun my-weather--pressure-label (value)
  (format (if (eq my-weather-units 'metric) "%.0f" "%.2f") value))

;;; modes

(defun my-weather--rain-paint (high)
  (list (cons 0 (car my-weather-rain-colors))
        (cons high (cdr my-weather-rain-colors))))

(defun my-weather--humidity-paint (high)
  (list (cons 0 (car my-weather-humidity-colors))
        (cons high (cdr my-weather-humidity-colors))))

(defun my-weather--temperature-paint (&optional _high)
  (my-weather--stops my-weather-temperature-colors #'my-weather--degrees))

(defun my-weather--pressure-paint (&optional _high)
  (my-weather--stops my-weather-pressure-colors #'my-weather--pressure-value))

(defconst my-weather--modes
  `((current
     :title ,(lambda () "current conditions"))
    (rain
     :title ,(lambda ()
               (format "rainfall (%s)"
                       (if (eq my-weather-units 'metric) "mm" "in")))
     :header ("Date" "Rain" "Average")
     :row my-weather--rain-row
     :total my-weather--rain-total
     :graph my-weather--rain-graph
     :hour-title "Rain"
     :hour my-weather--report-rain
     :format my-weather--amount
     :axis my-weather--number
     :paint my-weather--rain-paint
     :summed t)
    (sun
     :title ,(lambda () "sun (sunshine is an Open-Meteo model estimate)")
     :header ("Date" "Sunrise" "Sunset" "Daylight" "Sunshine")
     ;; The graph's summary leaves out the two times.
     :graph-skip 2
     :row my-weather--sun-row
     :total my-weather--sun-total
     :graph my-weather--sun-graph
     :hour-title "Sunshine"
     :hour my-weather--report-sunshine
     :format my-weather--duration
     :convert ,(lambda (seconds) (/ seconds 60.0))
     :axis my-weather--whole
     :paint ,(lambda (_) 'my-weather-sun)
     :summed t
     :ceiling 60)
    (temperature
     :title ,(lambda ()
               (format "temperature (°%s)"
                       (if (eq my-weather-units 'metric) "C" "F")))
     :header ("Date" "Max" "Avg max" "Min" "Avg min")
     :row my-weather--temperature-row
     :total ,(lambda ()
               (my-weather--mean-cells
                #'my-weather--temperature
                (list #'my-weather--day-max #'my-weather--day-avgmax
                      #'my-weather--day-min #'my-weather--day-avgmin)))
     :graph my-weather--temperature-graph
     :hour-title "Temp"
     :hour my-weather--report-temp
     :format my-weather--temperature
     :convert my-weather--degrees
     :axis my-weather--whole
     :paint my-weather--temperature-paint
     :floating t)
    (humidity
     :title ,(lambda () "relative humidity (%)")
     :stats my-weather--day-humidity
     :hour-title "Humidity"
     :graph my-weather--humidity-graph
     :hour my-weather--report-humidity
     :format my-weather--percent
     :axis my-weather--whole
     :paint my-weather--humidity-paint)
    (pressure
     :title ,(lambda ()
               (format "sea-level pressure (%s)"
                       (if (eq my-weather-units 'metric) "hPa" "inHg")))
     :stats my-weather--day-pressure
     :hour-title "Pressure"
     :hour my-weather--report-pressure
     :format my-weather--pressure
     :convert my-weather--pressure-value
     :axis my-weather--pressure-label
     :paint my-weather--pressure-paint
     :floating t)
    (air
     :title ,(lambda () "air quality (US AQI, Open-Meteo model estimate)")
     :stats my-weather--day-air
     :hour-title "AQI"
     :hour my-weather--report-air
     :format my-weather--percent
     :axis my-weather--whole
     :paint ,(lambda (_) my-weather-air-colors)))
  "Alist of each mode's properties.
A mode with `:stats' shows the mean, maximum and minimum of each day.")

(defun my-weather--get-mode (property)
  "Return PROPERTY of the current mode."
  (plist-get (alist-get my-weather--mode my-weather--modes) property))

(defun my-weather--stats-row (day)
  (list (cons (my-weather--day-date day)
              (mapcar (my-weather--get-mode :format)
                      (or (funcall (my-weather--get-mode :stats) day)
                          '(nil nil nil))))
        (if (equal (my-weather--day-date day) (my-weather--today-date))
            "  (so far)"
          "")))

(defun my-weather--hour-row (report &optional index)
  "Return the grid row for the hour REPORT, tagged with INDEX."
  (list (list (format "%02d:00" (my-weather--report-hour report))
              (funcall (my-weather--get-mode :format)
                       (funcall (my-weather--get-mode :hour) report)))
        "" index))

(defun my-weather--hour-total ()
  (let* ((values (mapcar (my-weather--get-mode :hour) my-weather--hours))
         (known (seq-filter #'numberp values))
         (sum (apply #'+ known))
         (summed (my-weather--get-mode :summed)))
    (list (if summed "Total" "Mean")
          (funcall (my-weather--get-mode :format)
                   (cond ((and (= sum 0) (memq 'trace values)) 'trace)
                         ((null known) nil)
                         (summed sum)
                         (t (my-weather--mean known)))))))

(defun my-weather--row (day &optional index)
  "Return the current mode's grid row for DAY, tagged with INDEX."
  (append (funcall (or (my-weather--get-mode :row) #'my-weather--stats-row) day)
          (list index)))

(defun my-weather--insert-grid (rows &optional graph)
  "Insert a grid of ROWS under the current mode's header.
Each row is (CELLS NOTE INDEX TOTAL); NOTE goes to the right of the grid.
TOTAL is non-nil for a row to shade.  GRAPH drops the sun times."
  (let* ((skip (and graph
                    (eq my-weather--period 'daily)
                    (my-weather--get-mode :graph-skip)))
         (trim (lambda (cells)
                 (if skip
                     (cons (car cells) (nthcdr (1+ skip) cells))
                   cells)))
         (header (funcall
                  trim
                  (cond ((eq my-weather--period 'hourly)
                         (list "Time" (my-weather--get-mode :hour-title)))
                        ((my-weather--get-mode :header))
                        (t '("Date" "Mean" "Max" "Min")))))
         (rows (mapcar (lambda (row) (cons (funcall trim (car row)) (cdr row)))
                       rows))
         (widths (cons 14 (mapcar (lambda (title) (max 7 (length title))) (cdr header))))
         (formats (cons " %-14s " (mapcar (lambda (width) (format " %%%ds " width))
                                          (cdr widths)))))
    (if (display-graphic-p)
        (my-weather--insert-pixel-grid header formats rows)
      (my-weather--insert-text-grid header widths formats rows))))

(defun my-weather--insert-pixel-grid (header formats rows)
  "Draw HEADER and ROWS with face lines, so backgrounds meet them exactly."
  (let* (;; Inverse video keeps the divider visible under `hl-line-mode'.
         (divider (propertize " " 'display '(space :width (1))
                              'face 'my-weather-grid-divider))
         (line (lambda (cells faces)
                 (concat divider
                         (mapconcat (lambda (cell) (propertize cell 'face faces))
                                    (seq-mapn #'format formats cells)
                                    divider)
                         divider))))
    (insert (funcall line header
                     '(my-weather-header my-weather-grid-top my-weather-grid-bottom))
            "\n")
    (pcase-dolist (`(,cells ,note ,index ,total) rows)
      (insert (propertize (concat (funcall line cells
                                           (if total
                                               '(my-weather-total my-weather-grid-bottom)
                                             'my-weather-grid-bottom))
                                  note "\n")
                          'my-weather-day index)))))

(defun my-weather--insert-text-grid (header widths formats rows)
  "Draw HEADER and ROWS with box characters, for terminals."
  (let ((rule (lambda (left middle right)
                (concat left
                        (mapconcat (lambda (width) (make-string (+ width 2) ?─))
                                   widths middle)
                        right "\n")))
        (line (lambda (cells)
                (mapconcat #'identity (seq-mapn #'format formats cells) "│"))))
    (insert (funcall rule "┌" "┬" "┐")
            "│"
            (propertize (funcall line header) 'face 'my-weather-header)
            "│\n")
    (pcase-dolist (`(,cells ,note ,index ,total) rows)
      (insert (funcall rule "├" "┼" "┤")
              (propertize (concat "│"
                                  (if total
                                      (propertize (funcall line cells) 'face 'my-weather-total)
                                    (funcall line cells))
                                  "│" note "\n")
                          'my-weather-day index)))
    (insert (funcall rule "└" "┴" "┘"))))

(defun my-weather--total ()
  "Return the current mode's summary row, flagged for shading."
  (list (cond ((eq my-weather--period 'hourly) (my-weather--hour-total))
              ((my-weather--get-mode :total)
               (funcall (my-weather--get-mode :total)))
              (t (my-weather--mean-cells
                  (my-weather--get-mode :format)
                  (my-weather--columns (my-weather--get-mode :stats)))))
        "" nil t))

(defun my-weather--insert-table ()
  (my-weather--insert-grid
   (append (if (eq my-weather--period 'hourly)
               (seq-map-indexed #'my-weather--hour-row my-weather--hours)
             (seq-map-indexed #'my-weather--row my-weather--days))
           (list (my-weather--total)))))

;;; graph

(defun my-weather--color (face)
  "Return the foreground of FACE as a color SVG understands."
  (let* ((name (face-foreground face nil 'default))
         (rgb (color-name-to-rgb name)))
    (if rgb (apply #'color-rgb-to-hex (append rgb '(2))) name)))

(defun my-weather--svg-p ()
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun my-weather--window-size (window)
  (cons (window-body-width window t) (window-body-height window t)))

(defun my-weather--gradient (svg id stops y)
  "Add to SVG the vertical gradient ID through STOPS, placed by function Y.
STOPS lists (VALUE . COLOR) by ascending VALUE."
  (let ((first (car (car stops)))
        (last (car (car (last stops)))))
    (dom-append-child
     svg
     (apply #'dom-node 'linearGradient
            `((id . ,id) (gradientUnits . "userSpaceOnUse")
              (x1 . 0) (x2 . 0)
              (y1 . ,(funcall y first)) (y2 . ,(funcall y last)))
            (mapcar (lambda (stop)
                      (dom-node 'stop
                                `((offset . ,(/ (- (car stop) first)
                                                (float (- last first))))
                                  (stop-color . ,(cdr stop)))))
                    stops)))))

(defun my-weather--x-axis (text left slot bottom font-size char)
  "Label the days or hours under a chart, drawing each string with TEXT."
  (let* ((hourly (eq my-weather--period 'hourly))
         (count (length (if hourly my-weather--hours my-weather--days)))
         (every (max 1 (ceiling (* 3 char) slot)))
         (first-line (+ bottom (* 1.3 font-size)))
         (second-line (+ bottom (* 2.6 font-size)))
         (label (lambda (string n)
                  ;; Count back from the end so that now is always labeled.
                  (when (= 0 (% (- count 1 n) every))
                    (funcall text string (+ left (* slot (+ n 0.5)))
                             first-line "middle")))))
    (if hourly
        (progn
          (seq-do-indexed
           (lambda (report n)
             (funcall label
                      (format "%02d" (my-weather--report-hour report)) n))
           my-weather--hours)
          (funcall text (my-weather--day-date (car (last my-weather--days)))
                   left second-line "start"))
      (let (months next)
        (seq-do-indexed
         (lambda (day n)
           (let* ((date (my-weather--day-date day))
                  (month (substring date 0 7)))
             (funcall label (substring date 8) n)
             (unless (equal month (caar months))
               (push (cons month (+ left (* slot n))) months))))
         my-weather--days)
        (pcase-dolist (`(,month . ,x) months)
          ;; A sliver of a month gives up its label to the next one.
          (unless (and next (< (- next x) (* 4 char)))
            (funcall text
                     (format-time-string
                      "%b" (encode-time
                            0 0 12 1 (string-to-number (substring month 5))
                            2000))
                     x second-line "start"))
          (setq next x))))))

(defun my-weather--chart (size low high label bars face &optional backgrounds levels)
  "Return an SVG of SIZE (WIDTH . HEIGHT) pixels with one bar per day.
BARS lists a (BOTTOM . TOP) or nil for each day, drawn in FACE on an axis
from LOW to HIGH, whose values LABEL formats.  FACE may instead be a list
of gradient stops for `my-weather--gradient'.  BACKGROUNDS are dimmer bars
behind them, and LEVELS lists for each day values to draw lines at."
  (let* ((width (car size))
         (height (cdr size))
         (font-size (round (* 0.7 (default-font-height))))
         (char (* 0.6 font-size))
         (family (face-attribute 'default :family))
         (ink (my-weather--color 'default))
         (dim (my-weather--color 'shadow))
         (span (max 0.01 (- high low)))
         (ticks 6)
         (labels (mapcar (lambda (i) (funcall label (+ low (/ (* span i) (float ticks)))))
                         (number-sequence 0 ticks)))
         (left (+ (* char (apply #'max (mapcar #'length labels))) char))
         (top font-size)
         (bottom (- height (* 3 font-size)))
         (slot (/ (- width left char) (float (length bars))))
         (y (lambda (value) (- bottom (* (- bottom top) (/ (- value low) span)))))
         (svg (svg-create width height))
         (text (lambda (string x baseline anchor)
                 (svg-text svg string :x x :y baseline :fill ink :text-anchor anchor
                           :font-family family :font-size font-size)))
         (bar (lambda (range n color)
                (when range
                  (let ((upper (funcall y (cdr range))))
                    (svg-rectangle svg (+ left (* slot n) (* 0.1 slot)) upper
                                   (* 0.8 slot) (max 1 (- (funcall y (car range)) upper))
                                   :fill color))))))
    (seq-do-indexed
     (lambda (string i)
       (let ((at (funcall y (+ low (/ (* span i) (float ticks))))))
         (svg-line svg left at (- width char) at :stroke dim :stroke-opacity 0.4)
         (funcall text string (- left (/ char 2)) (+ at (* 0.35 font-size)) "end")))
     labels)
    (seq-do-indexed (lambda (range n) (funcall bar range n dim)) backgrounds)
    (let ((fill (if (consp face)
                    (progn (my-weather--gradient svg "bars" face y)
                           "url(#bars)")
                  (my-weather--color face))))
      (seq-do-indexed (lambda (range n) (funcall bar range n fill)) bars))
    (seq-do-indexed
     (lambda (values n)
       (dolist (value values)
         (let ((at (funcall y value)))
           (svg-line svg (+ left (* slot n)) at (+ left (* slot (1+ n))) at
                     :stroke (my-weather--color 'my-weather-normal) :stroke-width 1.5))))
     levels)
    (my-weather--x-axis text left slot bottom font-size char)
    ;; The default scaling would enlarge the image past the window.
    (svg-image svg :scale 1)))

(defun my-weather--ranges (low high convert)
  "Return (LOW . HIGH) or nil for each day, read by functions LOW and HIGH.
CONVERT maps each value to the displayed unit."
  (mapcar (lambda (day)
            (let ((bottom (funcall low day))
                  (top (funcall high day)))
              (and bottom top
                   (cons (funcall convert bottom) (funcall convert top)))))
          my-weather--days))

(defun my-weather--range-chart (size ranges label face &optional levels)
  "Return a chart of SIZE with a bar in FACE spanning each of RANGES.
LABEL and LEVELS are as for `my-weather--chart'."
  (let* ((known (or (delq nil (copy-sequence ranges)) '((0 . 1))))
         (marks (apply #'append levels))
         (high (apply #'max (append (mapcar #'cdr known) marks)))
         (low (apply #'min (append (mapcar #'car known) marks))))
    ;; Leave room under the lowest value so its bar shows.
    (my-weather--chart size (- low (/ (max 0.01 (- high low)) 12.0)) high
                       label ranges face nil levels)))

(defun my-weather--stops (stops convert)
  "Apply CONVERT to the value of each of the gradient STOPS."
  (mapcar (pcase-lambda (`(,value . ,color))
            (cons (funcall convert value) color))
          stops))

(defun my-weather--hourly-graph (size)
  "Return the current mode's chart of today's hours, SIZE pixels."
  (let* ((field (my-weather--get-mode :hour))
         (convert (or (my-weather--get-mode :convert) #'identity))
         (values (mapcar (lambda (report)
                           (let ((value (funcall field report)))
                             (and (numberp value) (funcall convert value))))
                         my-weather--hours))
         (known (or (delq nil (copy-sequence values)) '(0)))
         (high (cond ((my-weather--get-mode :ceiling))
                     ((my-weather--get-mode :summed) (apply #'max 0.01 known))
                     (t (apply #'max known))))
         (low (if (my-weather--get-mode :floating)
                  (let ((least (apply #'min known)))
                    (- least (/ (max 0.01 (- high least)) 12.0)))
                0)))
    (my-weather--chart
     size low high (my-weather--get-mode :axis)
     (mapcar (lambda (value) (and value (> value low) (cons low value))) values)
     (funcall (my-weather--get-mode :paint) high))))

(defun my-weather--temperature-graph (size)
  (my-weather--range-chart
   size
   (my-weather--ranges #'my-weather--day-min #'my-weather--day-max
                       #'my-weather--degrees)
   #'my-weather--whole
   (my-weather--temperature-paint)
   (mapcar (lambda (day)
             (mapcar #'my-weather--degrees
                     (delq nil (list (my-weather--day-avgmax day)
                                     (my-weather--day-avgmin day)))))
           my-weather--days)))

(defun my-weather--stats-graph (size)
  "Return the chart of SIZE spanning each day's minimum to maximum."
  (pcase-let ((`(,_ ,max ,min)
               (my-weather--columns (my-weather--get-mode :stats))))
    (my-weather--range-chart
     size
     (my-weather--ranges min max
                         (or (my-weather--get-mode :convert) #'identity))
     (my-weather--get-mode :axis)
     (funcall (my-weather--get-mode :paint) nil))))

(defun my-weather--from-zero (values)
  "Return a bar from zero for each positive one of VALUES, else nil."
  (mapcar (lambda (value) (and (> value 0) (cons 0 value))) values))

;; Hourly graphs share one function; daily ones differ in shape by mode.
;; Rain and humidity are both daily bars from zero, so they share this.
(defun my-weather--bar-graph (size value label paint)
  "Return a chart of SIZE with a bar from zero for each day's VALUE.
LABEL formats the axis and PAINT takes the highest value."
  (let* ((values (mapcar value my-weather--days))
         (high (apply #'max 0.01 values)))
    (my-weather--chart size 0 high label
                       (my-weather--from-zero values)
                       (funcall paint high))))

(defun my-weather--rain-graph (size)
  (my-weather--bar-graph size #'my-weather--inches
                         #'my-weather--number #'my-weather--rain-paint))

(defun my-weather--humidity-graph (size)
  (my-weather--bar-graph size
                         (lambda (day)
                           (or (car (my-weather--day-humidity day)) 0))
                         #'my-weather--whole #'my-weather--humidity-paint))

(defun my-weather--sun-graph (size)
  (let* ((hours (lambda (field)
                  (mapcar (lambda (day) (/ (or (funcall field day) 0) 3600.0))
                          my-weather--days)))
         (sunshine (funcall hours #'my-weather--day-sunshine))
         (daylight (funcall hours #'my-weather--day-daylight)))
    (my-weather--chart size 0 (apply #'max 0.01 (append sunshine daylight))
                       (lambda (value) (format "%.1f" value))
                       (my-weather--from-zero sunshine)
                       'my-weather-sun
                       (my-weather--from-zero daylight))))

(defun my-weather--graph-image (size)
  "Return the current mode's chart, SIZE (WIDTH . HEIGHT) pixels."
  (funcall (cond ((eq my-weather--period 'hourly) #'my-weather--hourly-graph)
                 ((my-weather--get-mode :graph))
                 (t #'my-weather--stats-graph))
           size))

(defun my-weather--insert-graph ()
  "Insert the chart and the summary row, sized to fit the window."
  (if (not (my-weather--svg-p))
      (insert "The graph needs a graphical Emacs with SVG support.\n")
    (let ((window (or (get-buffer-window nil t) (selected-window)))
          (start (point)))
      (insert "\n\n")
      (my-weather--insert-grid (list (my-weather--total)) t)
      (setq my-weather--chart-size (my-weather--window-size window))
      (let* ((line (window-default-line-height window))
             ;; One spare line keeps the window from scrolling.
             (text (* line (1+ (count-lines (point-min) (point-max))))))
        (save-excursion
          (goto-char start)
          (insert-image
           (my-weather--graph-image
            (cons (max 200 (- (car my-weather--chart-size) (default-font-width)))
                  (max (* 8 line) (- (cdr my-weather--chart-size) text))))))))))

(defun my-weather--resize (window)
  "Redraw the graph or maps if WINDOW has changed size."
  (with-current-buffer (window-buffer window)
    (when (and my-weather--days
               (if (eq my-weather--mode 'current)
                   (and my-weather--map-width
                        (/= my-weather--map-width
                            (window-body-width window t)))
                 (and (eq my-weather--view 'graph)
                      (not (equal my-weather--chart-size
                                  (my-weather--window-size window))))))
      (with-selected-window window
        (my-weather--rerender)))))

(defun my-weather--rerender ()
  "Render again, keeping point and any window's scroll position by line."
  (let* ((window (and (eq (window-buffer) (current-buffer)) (selected-window)))
         (line (line-number-at-pos))
         (column (current-column))
         (top (and window (line-number-at-pos (window-start window)))))
    (my-weather--render)
    (when top
      (goto-char (point-min))
      (forward-line (1- top))
      (set-window-start window (point) t))
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column column)))

(defun my-weather--check-mode ()
  "Signal an error outside the dashboard, whose text rendering erases."
  (unless (derived-mode-p 'my-weather-mode)
    (user-error "Not in a weather dashboard buffer")))

(defun my-weather--render ()
  (my-weather--check-mode)
  (if my-weather--days
      (my-weather--render-data)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert my-weather--status "\n")
      (when (and (eq my-weather--mode 'current)
                 (or my-weather--observation my-weather--forecast))
        (insert "\n")
        (my-weather--insert-observation)
        (insert "\n")
        (my-weather--insert-forecast))
      (hl-line-mode -1))))

(defun my-weather--value (observation key)
  (alist-get 'value (alist-get key observation)))

(defun my-weather--celsius (value)
  "Format VALUE in degrees Celsius in the current units."
  (if value
      (let ((fahrenheit (+ 32 (* 1.8 value))))
        (my-weather--colored
         (format "%s °%s" (my-weather--temperature fahrenheit)
                 (if (eq my-weather-units 'metric) "C" "F"))
         fahrenheit))
    "-"))

(defun my-weather--speed (kmh)
  (if (eq my-weather-units 'metric)
      (format "%.0f km/h" kmh)
    (format "%.0f mph" (* 0.621371 kmh))))

(defun my-weather--wind (observation)
  (let ((speed (my-weather--value observation 'windSpeed))
        (direction (my-weather--value observation 'windDirection))
        (gust (my-weather--value observation 'windGust)))
    (cond ((not speed) "-")
          ((= speed 0) "Calm")
          (t (concat (if direction
                         (concat (aref ["N" "NE" "E" "SE" "S" "SW" "W" "NW"]
                                       (% (round direction 45) 8))
                                 " ")
                       "")
                     (my-weather--speed speed)
                     (if gust (concat ", gusts " (my-weather--speed gust)) ""))))))

(declare-function nerd-icons-wicon "nerd-icons")

(defun my-weather--conditions (observation)
  "Return OBSERVATION's description, led by a weather glyph if one fits."
  (let* ((text (alist-get 'textDescription observation))
         (night (string-match-p "/night/" (or (alist-get 'icon observation) "")))
         (case-fold-search t)
         ;; The first match wins, so precipitation comes before cloud cover.
         (name (and text
                    (seq-some
                     (pcase-lambda (`(,regexp ,day ,dark))
                       (and (string-match-p regexp text)
                            (if night (or dark day) day)))
                     '(("thunder" "thunderstorm")
                       ("snow\\|blizzard" "snow")
                       ("sleet\\|ice\\|freezing\\|hail" "sleet")
                       ("drizzle" "sprinkle")
                       ("shower" "showers")
                       ("rain" "rain")
                       ("fog\\|mist\\|haze" "fog")
                       ("smoke" "smoke")
                       ("partly\\|mostly clear\\|few clouds" "day_cloudy" "night_alt_cloudy")
                       ("cloud\\|overcast" "cloudy")
                       ("clear\\|fair\\|sunny" "day_sunny" "night_clear")
                       ("wind\\|breezy" "strong_wind"))))))
    (cond ((and name (require 'nerd-icons nil t))
           (concat (nerd-icons-wicon (concat "nf-weather-" name) :height 1.8)
                   " " text))
          (text)
          (t "-"))))

(defun my-weather--today ()
  "Return today's `my-weather--day', or nil."
  (let ((date (my-weather--today-date)))
    (seq-find (lambda (day) (equal (my-weather--day-date day) date))
              my-weather--days)))

(defun my-weather--insert-observation ()
  (pcase my-weather--observation
    ('nil (insert "Loading current conditions...\n"))
    ((and (pred stringp) text) (insert "No observation: " text "\n"))
    (observation
     (let ((humidity (my-weather--value observation 'relativeHumidity))
           (pressure (or (my-weather--value observation 'seaLevelPressure)
                         (my-weather--value observation 'barometricPressure)))
           (visibility (my-weather--value observation 'visibility))
           (time (date-to-time (alist-get 'timestamp observation)))
           (today (my-weather--today)))
       (insert (format "Observed %s\n"
                       (format-time-string "%F %H:%M" time my-weather-timezone)))
       (pcase-dolist
           (`(,label ,value)
            (list (list "Conditions" (my-weather--conditions observation))
                  (list "Temperature"
                        (my-weather--celsius (my-weather--value observation 'temperature)))
                  (list "Dew point"
                        (my-weather--celsius (my-weather--value observation 'dewpoint)))
                  (list "Humidity" (if humidity (format "%.0f %%" humidity) "-"))
                  (list "Wind" (my-weather--wind observation))
                  (list "Pressure"
                        (if pressure
                            (concat (my-weather--pressure (/ pressure 100.0))
                                    (if (eq my-weather-units 'metric) " hPa" " inHg"))
                          "-"))
                  (list "Visibility"
                        (cond ((not visibility) "-")
                              ((eq my-weather-units 'metric)
                               (format "%.0f km" (/ visibility 1000.0)))
                              (t (format "%.0f mi" (/ visibility 1609.344)))))
                  (list "Sunrise"
                        (or (and today (my-weather--day-sunrise today)) "-"))
                  (list "Sunset"
                        (or (and today (my-weather--day-sunset today)) "-"))))
         (insert (format "  %-12s %s\n" label value)))))))

;;; maps

(defun my-weather--frame (location span)
  "Return (BOUNDS WIDTH HEIGHT) for a map SPAN degrees tall around LOCATION.
BOUNDS is (WEST SOUTH EAST NORTH) in degrees."
  (pcase-let* ((`(,lat ,lon) location)
               (shrink (cos (degrees-to-radians lat)))
               (width (* 9 (round (* 80 shrink))))
               (height (* 7 80))
               (across (/ (* span width) (float height) shrink)))
    (list (list (- lon (/ across 2)) (- lat (/ span 2.0))
                (+ lon (/ across 2)) (+ lat (/ span 2.0)))
          width height)))

(defun my-weather--bbox (bounds)
  (mapconcat (lambda (degrees) (format "%.3f" degrees)) bounds ","))

(defun my-weather--wms-url (frame format layers)
  "Return the NASA GIBS address of LAYERS in FRAME as image FORMAT."
  (pcase-let ((`(,bounds ,width ,height) frame))
    (format "https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi?SERVICE=WMS&REQUEST=GetMap&VERSION=1.1.1&SRS=EPSG:4326&STYLES=&BBOX=%s&WIDTH=%d&HEIGHT=%d&FORMAT=%s&LAYERS=%s"
            (my-weather--bbox bounds) width height format layers)))

(defun my-weather--borders-url (frame)
  "Return the address of the US Census state borders crossing FRAME."
  (pcase-let ((`(,(and bounds `(,_ ,south ,_ ,north)) ,_ ,height) frame))
    ;; Detail finer than a pixel is left out.
    (format "https://tigerweb.geo.census.gov/arcgis/rest/services/TIGERweb/State_County/MapServer/0/query?geometry=%s&geometryType=esriGeometryEnvelope&inSR=4326&outSR=4326&outFields=STUSAB&maxAllowableOffset=%.4f&geometryPrecision=3&f=geojson"
            (my-weather--bbox bounds) (/ (- north south) height))))

(defun my-weather--rings (coordinates)
  "Return the point lists in GeoJSON COORDINATES, however deeply nested."
  (if (numberp (caar coordinates))
      (list coordinates)
    (mapcan #'my-weather--rings coordinates)))

(defun my-weather--draw-borders (svg frame geojson)
  "Draw on SVG the state borders of GEOJSON that fall in FRAME."
  (pcase-let* ((`((,west ,south ,east ,north) ,width ,height) frame)
               (reply (my-weather--json geojson)))
    (dolist (feature (or (alist-get 'features reply)
                         (error "No state borders for this map")))
      (dolist (ring (my-weather--rings
                     (alist-get 'coordinates (alist-get 'geometry feature))))
        (let ((points (mapcar
                       (pcase-lambda (`(,lon ,lat))
                         (cons (* width (/ (- lon west) (- east west)))
                               (* height (/ (- north lat) (- north south)))))
                       ring)))
          ;; The white edge shows the line on dark ground.
          (svg-polyline svg points :fill "none" :stroke "white"
                        :stroke-width 2.5 :stroke-opacity 0.7)
          (svg-polyline svg points :fill "none" :stroke "#333333"
                        :stroke-width 1))))))

(defun my-weather--get-all (urls callback errback)
  "Fetch the bytes of URLS in turn, then call CALLBACK with them all."
  (if urls
      (my-weather--get
       (car urls)
       (lambda (body)
         (my-weather--get-all (cdr urls)
                              (lambda (rest) (funcall callback (cons body rest)))
                              errback))
       errback t)
    (funcall callback nil)))

(defun my-weather--embed (svg data type width height)
  "Cover SVG of WIDTH by HEIGHT with the image DATA of TYPE."
  ;; The map servers report some errors as a successful text reply.
  (unless (eq (image-type-from-data data) type)
    (error "Map server sent no %s image" type))
  (svg-embed svg data (format "image/%s" type) t
             :x 0 :y 0 :width width :height height))

(defun my-weather--gradient-color (value stops)
  "Return the color of VALUE on the gradient STOPS."
  (while (and (cdr stops) (> value (car (cadr stops))))
    (setq stops (cdr stops)))
  (pcase-let ((`((,low . ,from) . ,rest) stops))
    (if (or (null rest) (<= value low))
        from
      (pcase-let* ((`(,high . ,to) (car rest))
                   (part (/ (- value low) (float (- high low))))
                   ;; `color-values' alone is approximate on terminals.
                   (values (lambda (color)
                             (or (color-values-from-color-spec color)
                                 (color-values color)))))
        (apply #'color-rgb-to-hex
               (append (seq-mapn (lambda (a b) (/ (+ a (* part (- b a))) 65535.0))
                                 (funcall values from)
                                 (funcall values to))
                       '(2)))))))

(defun my-weather--colored (text fahrenheit)
  "Return TEXT in the temperature graph's color for FAHRENHEIT."
  (propertize text 'face
              (list :foreground (my-weather--gradient-color
                                 fahrenheit my-weather-temperature-colors))))

(defun my-weather--draw-wind (svg x y from speed)
  "Draw on SVG at X, Y an arrow for wind of SPEED km/h out of FROM degrees."
  (let* ((angle (degrees-to-radians (+ from 180)))
         (half (/ (min 36 (+ 12 (/ speed 3.0))) 2))
         (east (sin angle))
         (south (- (cos angle)))
         (at (lambda (along aside)
               (cons (+ x (* along east) (* aside (- south)))
                     (+ y (* along south) (* aside east))))))
    (dolist (paint '(("white" . 4) ("black" . 1.5)))
      (svg-polyline svg (list (funcall at (- half) 0) (funcall at half 0))
                    :stroke (car paint) :stroke-width (cdr paint))
      (svg-polyline svg (list (funcall at (- half 6) 4) (funcall at half 0)
                              (funcall at (- half 6) -4))
                    :fill "none" :stroke (car paint)
                    :stroke-width (cdr paint)))))

(defun my-weather--grid-image (frame cells coast borders)
  "Return the map of CELLS in FRAME under COAST and BORDERS outlines.
Each cell is (TEXT COLOR WIND), row by row from the northwest.  WIND is
nil or (FROM SPEED)."
  (pcase-let* ((`(,_ ,width ,height) frame)
               (svg (svg-create width height))
               (cell (/ width 9))
               (x (lambda (n) (* cell (% n 9))))
               (y (lambda (n) (* 80 (/ n 9)))))
    (seq-do-indexed
     (pcase-lambda (`(,_ ,color) n)
       (svg-rectangle svg (funcall x n) (funcall y n) cell 80 :fill color))
     cells)
    (my-weather--embed svg coast 'png width height)
    (my-weather--draw-borders svg frame borders)
    (svg-circle svg (/ width 2) (/ height 2) 20
                :fill "none" :stroke "black" :stroke-width 2)
    (seq-do-indexed
     (pcase-lambda (`(,text ,_ ,wind) n)
       (let ((middle (+ (funcall x n) (/ cell 2))))
         ;; A white halo keeps the number readable over the outlines.
         (dolist (paint '(("white" . 4) ("black" . 0)))
           (svg-text svg text
                     :x middle :y (+ (funcall y n) (if wind 30 45))
                     :text-anchor "middle" :font-size 15 :font-family "sans-serif"
                     :fill (car paint) :stroke (car paint)
                     :stroke-width (cdr paint)))
         (when wind
           (apply #'my-weather--draw-wind
                  svg middle (+ (funcall y n) 55) wind))))
     cells)
    (svg-image svg :scale 1)))

(defun my-weather--fetch-grid-map
    (location timezone span address cell callback errback)
  "Pass CALLBACK (TIME IMAGE) of a map SPAN degrees tall around LOCATION.
ADDRESS is an Open-Meteo query without coordinates.  CELL turns the current
values at a point into a cell of `my-weather--grid-image'.  TIMEZONE is the
location's.  ERRBACK is as for `my-weather--get'."
  (pcase-let* ((`(,lat ,lon) location)
               (frame (my-weather--frame location span))
               (`((,west ,_ ,east ,_) ,_ ,_) frame)
               (lats nil)
               (lons nil))
    ;; One point per square, row by row from the northwest.
    (dotimes (row 7)
      (dotimes (column 9)
        (push (format "%.2f" (+ lat (* (/ span 7.0) (- 3 row)))) lats)
        (push (format "%.2f" (+ lon (* (/ (- east west) 9) (- column 4)))) lons)))
    (my-weather--get-all
     (list (format "%s&latitude=%s&longitude=%s&timezone=%s"
                   address
                   (string-join (nreverse lats) ",")
                   (string-join (nreverse lons) ",")
                   (url-hexify-string timezone))
           (my-weather--wms-url frame "image/png" "Coastlines_15m&TRANSPARENT=TRUE")
           (my-weather--borders-url frame))
     (pcase-lambda (`(,body ,coast ,borders))
       (let ((points (mapcar (lambda (point) (alist-get 'current point))
                             (my-weather--json body))))
         (funcall callback
                  (list (substring (alist-get 'time (car points)) 11)
                        (my-weather--grid-image
                         frame (mapcar cell points) coast borders)))))
     errback)))

(defun my-weather--value-color (value stops)
  "Return the color of VALUE on the gradient STOPS, gray if VALUE is nil."
  (if value (my-weather--gradient-color value stops) "#999999"))

(defun my-weather--fetch-air-map (location timezone callback errback)
  "Pass CALLBACK (TIME IMAGE) of current air quality around LOCATION.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (my-weather--fetch-grid-map
   location timezone 2.8
   "https://air-quality-api.open-meteo.com/v1/air-quality?current=us_aqi"
   (lambda (point)
     (let ((aqi (alist-get 'us_aqi point)))
       (list (if aqi (format "%d" aqi) "-")
             (my-weather--value-color aqi my-weather-air-colors))))
   callback errback))

(defun my-weather--fetch-temperature-map (location timezone callback errback)
  "Pass CALLBACK (TIME IMAGE) of current temperatures around LOCATION.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (my-weather--fetch-grid-map
   location timezone 2.8
   "https://api.open-meteo.com/v1/forecast?current=temperature_2m&temperature_unit=fahrenheit"
   (lambda (point)
     (let ((degrees (alist-get 'temperature_2m point)))
       (list (if degrees (my-weather--temperature degrees) "-")
             (my-weather--value-color degrees my-weather-temperature-colors))))
   callback errback))

(defun my-weather--fetch-moisture-map (location timezone callback errback)
  "Pass CALLBACK (TIME IMAGE) of moisture and wind around LOCATION.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (my-weather--fetch-grid-map
   ;; Wide enough to show what is on its way.
   location timezone 10
   "https://api.open-meteo.com/v1/forecast?current=total_column_integrated_water_vapour,wind_speed_850hPa,wind_direction_850hPa"
   (lambda (point)
     (let-alist point
       (let ((water .total_column_integrated_water_vapour))
         (list (cond ((not water) "-")
                     ((eq my-weather-units 'metric) (format "%.0f" water))
                     (t (format "%.1f" (/ water 25.4))))
               (my-weather--value-color water my-weather-moisture-colors)
               (and .wind_direction_850hPa .wind_speed_850hPa
                    (list .wind_direction_850hPa .wind_speed_850hPa))))))
   callback errback))

(defun my-weather--radar-image (frame ground rain coast borders)
  "Return the radar picture RAIN of FRAME over the map GROUND.
COAST and BORDERS are outlines drawn on top."
  (pcase-let* ((`(,_ ,width ,height) frame)
               (svg (svg-create width height)))
    (my-weather--embed svg ground 'jpeg width height)
    (my-weather--embed svg rain 'png width height)
    (my-weather--embed svg coast 'png width height)
    (my-weather--draw-borders svg frame borders)
    (svg-circle svg (/ width 2) (/ height 2) 6
                :fill "red" :stroke "white" :stroke-width 2)
    (svg-image svg :scale 1)))

(defun my-weather--fetch-radar (location timezone callback errback)
  "Pass CALLBACK (TIME IMAGE) of the latest weather radar around LOCATION.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (pcase-let ((`(,lat ,lon) location)
              (frame (my-weather--frame location 2.8)))
    ;; Elsewhere the composite is blank, which would look like dry weather.
    (if (not (and (< 23 lat 50) (< -126 lon -65)))
        (funcall errback "no radar coverage for this station")
      (my-weather--get
       "https://mesonet.agron.iastate.edu/data/gis/images/4326/USCOMP/n0q_0.json"
       (lambda (info)
         (let ((time (date-to-time
                      (alist-get 'valid
                                 (alist-get 'meta (my-weather--json info))))))
           (my-weather--get-all
            (list (my-weather--wms-url frame "image/jpeg" "OSM_Land_Water_Map")
                  (format "https://mesonet.agron.iastate.edu/cgi-bin/wms/nexrad/n0q.cgi?SERVICE=WMS&VERSION=1.1.1&REQUEST=GetMap&LAYERS=nexrad-n0q&STYLES=&SRS=EPSG:4326&BBOX=%s&WIDTH=%d&HEIGHT=%d&FORMAT=image/png&TRANSPARENT=TRUE"
                          (my-weather--bbox (car frame))
                          (nth 1 frame) (nth 2 frame))
                  (my-weather--wms-url frame "image/png"
                                       "Coastlines_15m&TRANSPARENT=TRUE")
                  (my-weather--borders-url frame))
            (pcase-lambda (`(,ground ,rain ,coast ,borders))
              (funcall callback
                       (list (format-time-string "%H:%M" time timezone)
                             (my-weather--radar-image
                              frame ground rain coast borders))))
            errback)))
       errback))))

(defun my-weather--latest-frame (domains)
  "Return the newest time in the GIBS DOMAINS reply, or signal an error."
  (if (string-match "\\([0-9-]+T[0-9:]+Z\\)\\(?:/PT[0-9A-Z]+\\)?</Domain>" domains)
      (match-string 1 domains)
    (error "No recent satellite image")))

(defun my-weather--satellite-layer (location)
  "Return the GIBS layer of the GOES satellite that sees LOCATION, or nil."
  (let ((longitude (cadr location)))
    (cond ((> longitude 0) nil)
          ((< longitude -105) "GOES-West_ABI_GeoColor")
          (t "GOES-East_ABI_GeoColor"))))

(defun my-weather--fetch-picture (frame layer time tries callback errback)
  "Pass CALLBACK the newest GIBS picture of LAYER in FRAME, and its time.
Start at TIME and step back ten minutes, up to TRIES times."
  (my-weather--get
   (my-weather--wms-url
    frame "image/jpeg"
    (concat layer (format-time-string "&TIME=%FT%H:%M:00Z" time t)))
   (lambda (picture)
     (pcase-let ((`(,_ ,width ,height) frame))
       ;; A frame still being processed comes back black, and tiny.
       (cond ((> (length picture) (/ (* width height) 100))
              (funcall callback picture time))
             ((> tries 1)
              (my-weather--fetch-picture frame layer (time-subtract time 600)
                                         (1- tries) callback errback))
             (t (funcall errback "no recent satellite image")))))
   errback t))

(defun my-weather--satellite-image (frame picture coast borders)
  "Return the satellite PICTURE of FRAME under COAST and BORDERS outlines."
  (pcase-let* ((`(,_ ,width ,height) frame)
               (svg (svg-create width height)))
    (my-weather--embed svg picture 'jpeg width height)
    (my-weather--embed svg coast 'png width height)
    (my-weather--draw-borders svg frame borders)
    (svg-circle svg (/ width 2) (/ height 2) 6
                :fill "red" :stroke "white" :stroke-width 2)
    (svg-image svg :scale 1)))

(defun my-weather--fetch-satellite (location timezone callback errback)
  "Pass CALLBACK (TIME IMAGE) of the latest satellite view around LOCATION.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (let ((layer (my-weather--satellite-layer location))
        (frame (my-weather--frame location 10))
        (day (lambda (offset)
               (format-time-string "%F" (time-add nil (* offset 86400)) t))))
    (if (not layer)
        (funcall errback "no GOES coverage for this station")
      (my-weather--get
       (format "https://gibs.earthdata.nasa.gov/wmts/epsg4326/best/1.0.0/%s/default/1km/all/%s--%s.xml"
               layer (funcall day -1) (funcall day 1))
       (lambda (domains)
         (my-weather--fetch-picture
          frame layer (date-to-time (my-weather--latest-frame domains)) 7
          (lambda (picture time)
            (my-weather--get-all
             (list (my-weather--wms-url frame "image/png"
                                        "Coastlines_15m&TRANSPARENT=TRUE")
                   (my-weather--borders-url frame))
             (pcase-lambda (`(,coast ,borders))
               (funcall callback
                        (list (format-time-string "%H:%M" time timezone)
                              (my-weather--satellite-image
                               frame picture coast borders))))
             errback))
          errback))
       errback))))

(defun my-weather--map-cell (title map max-width)
  "Return (HEADING IMAGE PIXELS) for TITLE and MAP, at most MAX-WIDTH wide.
MAP is a value like that of `my-weather--air-map'."
  (pcase map
    (`(,time ,image)
     (let ((heading (format "%s, %s" title time))
           (image (append image (list :max-width max-width))))
       (list heading image (max (string-pixel-width heading)
                                (ceiling (car (image-size image t)))))))
    (_ (let ((heading (concat title ": " (or map "loading..."))))
         (list heading nil (string-pixel-width heading))))))

(defun my-weather--insert-map-row (row)
  "Insert ROW, a list of (LEFT HEADING IMAGE PIXELS): headings over images."
  (insert "\n")
  (pcase-dolist (`(,left ,heading . ,_) row)
    (insert (propertize " " 'display `(space :align-to (,left))) heading))
  (insert "\n")
  (my-weather--insert-slices
   (seq-keep (pcase-lambda (`(,left ,_ ,image ,_))
               (and image (list left image)))
             row)))

(defun my-weather--fit-lines (image line)
  "Return IMAGE resized to a whole number of LINE pixel rows.
A short last strip would sit low on its line, leaving a gap above it."
  (let ((properties (copy-sequence (cdr image)))
        (rows (max 1 (floor (cdr (image-size image t)) line))))
    (setq properties (plist-put properties :height (* rows line)))
    ;; `center' keeps a slice from making its line any taller.
    (cons 'image (plist-put properties :ascent 'center))))

(defun my-weather--insert-slices (images)
  "Insert IMAGES, a list of (LEFT IMAGE), in strips one line tall.
Scrolling and the scroll bar then work by lines rather than whole images."
  (let* ((line (window-default-line-height
                (or (get-buffer-window nil t) (selected-window))))
         (images (mapcar (pcase-lambda (`(,left ,image))
                           (let ((image (my-weather--fit-lines image line)))
                             (list left image
                                   (round (cdr (image-size image t))))))
                         images))
         (bottom (apply #'max 0 (mapcar #'caddr images))))
    (dolist (top (number-sequence 0 (1- bottom) line))
      (pcase-dolist (`(,left ,image ,height) images)
        (when (< top height)
          (insert (propertize " " 'display `(space :align-to (,left)))
                  (propertize " "
                              'display (list (list 'slice 0 top 1.0 line) image)
                              'keymap image-map))))
      (insert (propertize "\n" 'line-height t)))))

(defun my-weather--even-lines ()
  "Pad every line with invisible text to the length of the longest.
The scroll bar is sized by characters, so this keeps its size steady."
  (save-excursion
    (let ((longest 0))
      (goto-char (point-min))
      (while (not (eobp))
        (setq longest (max longest (- (line-end-position) (point))))
        (forward-line))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((short (- longest (- (line-end-position) (point)))))
          (end-of-line)
          (insert (propertize (make-string short ?\s) 'invisible t)))
        (forward-line)))))

(defun my-weather--insert-maps (maps)
  "Insert MAPS, a list of (TITLE MAP), side by side where they fit."
  (let ((width (window-body-width nil t))
        (gap (* 2 (default-font-width)))
        (left 0)
        (row nil))
    (setq my-weather--map-width width)
    (pcase-dolist (`(,title ,map) maps)
      (let* ((cell (my-weather--map-cell title map width))
             (pixels (nth 2 cell)))
        (when (and row (> (+ left pixels) width))
          (my-weather--insert-map-row (nreverse row))
          (setq row nil left 0))
        (push (cons left cell) row)
        (setq left (+ left pixels gap))))
    (my-weather--insert-map-row (nreverse row))))

(defun my-weather--insert-forecast ()
  (insert "Today's forecast (National Weather Service)\n")
  (pcase my-weather--forecast
    ('nil (insert "\nLoading forecast...\n"))
    ((and (pred stringp) text) (insert "\nNo forecast: " text "\n"))
    (periods
     (dolist (period periods)
       (let-alist period
         (insert (format "\n%s: %s, %s\n"
                         .name
                         (my-weather--colored
                          (format "%s °%s" .temperature .temperatureUnit)
                          (if (equal .temperatureUnit "C")
                              (+ 32 (* 1.8 .temperature))
                            .temperature))
                         .shortForecast))
         (let ((start (point))
               (fill-column 72)
               (fill-prefix "  "))
           (insert fill-prefix .detailedForecast "\n")
           (fill-region start (point))))))))

(defun my-weather--render-data ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (format "%s (%s) %s%s\n\n"
                    my-weather--name my-weather-station
                    (funcall (my-weather--get-mode :title))
                    (if (and (eq my-weather--period 'hourly)
                             (not (eq my-weather--mode 'current)))
                        ", today by hour"
                      "")))
    (cond
     ((eq my-weather--mode 'current)
      (my-weather--insert-observation)
      (insert "\n")
      (my-weather--insert-forecast)
      (when (my-weather--svg-p)
        (my-weather--insert-maps
         `(("Radar (NOAA NEXRAD via Iowa Environmental Mesonet)" ,my-weather--radar)
           ("Temperature (Open-Meteo model)" ,my-weather--temperature-map)
           (,(format "Precipitable water (%s) and 850 hPa wind (Open-Meteo model)"
                     (if (eq my-weather-units 'metric) "mm" "in"))
            ,my-weather--moisture-map)
           ("US air quality index (Open-Meteo model)" ,my-weather--air-map)
           ("Satellite (NOAA GOES via NASA GIBS)" ,my-weather--satellite)))
        (my-weather--even-lines))
      (goto-char (point-min)))
     ((eq my-weather--view 'table)
      (my-weather--insert-table)
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward
                          'my-weather-day
                          ;; The hourly table starts on the latest hour.
                          (if (eq my-weather--period 'hourly)
                              (1- (length my-weather--hours))
                            my-weather--selected)
                          #'eql)))
        (goto-char (prop-match-beginning match))))
     (t
      (my-weather--insert-graph)
      (goto-char (point-min))))
    ;; In the table the highlight starts on today and follows the cursor.
    (hl-line-mode (if (and (eq my-weather--view 'table)
                           (not (eq my-weather--mode 'current)))
                      1 -1))))

(defun my-weather--remember-day ()
  "Keep the daily table row under point as the selected day."
  (when (eq my-weather--period 'daily)
    (when-let* ((day (get-text-property (point) 'my-weather-day)))
      (setq my-weather--selected day))))

(defun my-weather--set-mode (mode)
  "Show MODE."
  (my-weather--remember-day)
  (setq my-weather--mode mode)
  (my-weather--render)
  (when (eq mode 'current)
    (my-weather--fetch-current)))

(defun my-weather-show-current ()
  "Show current conditions and today's forecast."
  (interactive)
  (my-weather--set-mode 'current))

(defun my-weather-show-rain ()
  "Show rainfall."
  (interactive)
  (my-weather--set-mode 'rain))

(defun my-weather-show-sun ()
  "Show sunrise, sunset and hours of daylight and sunshine."
  (interactive)
  (my-weather--set-mode 'sun))

(defun my-weather-show-temperature ()
  "Show maximum and minimum temperatures."
  (interactive)
  (my-weather--set-mode 'temperature))

(defun my-weather-show-humidity ()
  "Show relative humidity."
  (interactive)
  (my-weather--set-mode 'humidity))

(defun my-weather-show-pressure ()
  "Show barometric pressure."
  (interactive)
  (my-weather--set-mode 'pressure))

(defun my-weather-show-air ()
  "Show the US air quality index."
  (interactive)
  (my-weather--set-mode 'air))

(defun my-weather-toggle-view ()
  "Switch between the table and the graph."
  (interactive)
  (when (eq my-weather--mode 'current)
    (user-error "Current conditions have no graph"))
  (my-weather--remember-day)
  (setq my-weather--view (if (eq my-weather--view 'table) 'graph 'table))
  (my-weather--render))

(defun my-weather-toggle-period ()
  "Switch between daily data and today's hourly data."
  (interactive)
  (when (eq my-weather--mode 'current)
    (user-error "Current conditions have no hourly view"))
  (my-weather--remember-day)
  (setq my-weather--period (if (eq my-weather--period 'daily) 'hourly 'daily))
  (my-weather--render))

(defun my-weather-toggle-units ()
  "Switch between imperial and metric measures."
  (interactive)
  (my-weather--check-mode)
  (my-weather--remember-day)
  (setq my-weather-units (if (eq my-weather-units 'metric) 'imperial 'metric))
  (my-weather--render)
  ;; The forecast text comes in one unit system.
  (when (eq my-weather--mode 'current)
    (my-weather--fetch-current)))

(transient-define-prefix my-weather-menu ()
  "Menu for the weather dashboard."
  [["Mode"
    ("c" "Current" my-weather-show-current :transient t)
    ("r" "Rain" my-weather-show-rain :transient t)
    ("s" "Sun" my-weather-show-sun :transient t)
    ("t" "Temperature" my-weather-show-temperature :transient t)
    ("h" "Humidity" my-weather-show-humidity :transient t)
    ("b" "Barometer" my-weather-show-pressure :transient t)
    ("a" "Air quality" my-weather-show-air :transient t)]
   ["Show"
    ("v" (lambda () (if (eq my-weather--view 'table) "Graph" "Table"))
     my-weather-toggle-view :transient t
     :if-not (lambda () (eq my-weather--mode 'current)))
    ("H" (lambda () (if (eq my-weather--period 'daily) "Hourly (today)" "Daily"))
     my-weather-toggle-period :transient t
     :if-not (lambda () (eq my-weather--mode 'current)))
    ("u" (lambda () (if (eq my-weather-units 'metric) "Imperial units" "Metric units"))
     my-weather-toggle-units :transient t
     :if-not (lambda () (memq my-weather--mode '(sun humidity air))))]
   ["Data"
    ("d" "Range" my-weather-set-range)
    ("l" "Station" my-weather-set-station)
    ("q" "Quit" transient-quit-one)]])

(defvar my-weather-mode-map (make-sparse-keymap))

;; Outside the `defvar' so that reloading updates an existing map.
(pcase-dolist (`(,key ,command)
               '(("?" my-weather-menu)
                 ("c" my-weather-show-current)
                 ("r" my-weather-show-rain)
                 ("s" my-weather-show-sun)
                 ("t" my-weather-show-temperature)
                 ("h" my-weather-show-humidity)
                 ("b" my-weather-show-pressure)
                 ("a" my-weather-show-air)
                 ("v" my-weather-toggle-view)
                 ("H" my-weather-toggle-period)
                 ("u" my-weather-toggle-units)
                 ("d" my-weather-set-range)
                 ("l" my-weather-set-station)))
  (keymap-set my-weather-mode-map key command))

(easy-menu-define my-weather-menu-bar my-weather-mode-map
  "Menu bar entry for the weather dashboard."
  '("Weather"
    ["Current Conditions" my-weather-show-current
     :style radio :selected (eq my-weather--mode 'current)]
    ["Rain" my-weather-show-rain
     :style radio :selected (eq my-weather--mode 'rain)]
    ["Sun" my-weather-show-sun
     :style radio :selected (eq my-weather--mode 'sun)]
    ["Temperature" my-weather-show-temperature
     :style radio :selected (eq my-weather--mode 'temperature)]
    ["Humidity" my-weather-show-humidity
     :style radio :selected (eq my-weather--mode 'humidity)]
    ["Barometric Pressure" my-weather-show-pressure
     :style radio :selected (eq my-weather--mode 'pressure)]
    ["Air Quality" my-weather-show-air
     :style radio :selected (eq my-weather--mode 'air)]
    "---"
    ["Graph View" my-weather-toggle-view
     :style toggle :selected (eq my-weather--view 'graph)]
    ["Hourly (Today)" my-weather-toggle-period
     :style toggle :selected (eq my-weather--period 'hourly)]
    ["Metric Units" my-weather-toggle-units
     :style toggle :selected (eq my-weather-units 'metric)]
    "---"
    ["Set Range..." my-weather-set-range]
    ["Choose Station..." my-weather-set-station]))

(define-derived-mode my-weather-mode special-mode "Weather"
  "Major mode for the weather dashboard."
  (setq truncate-lines t)
  ;; Line spacing would leave gaps between the strips of a map.
  (setq-local line-spacing 0)
  (add-hook 'window-size-change-functions #'my-weather--resize nil t)
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (my-weather--load my-weather-station my-weather-timezone
                                  (my-weather--shown-days)))))

;; Set by `define-derived-mode' below.
(declare-function my-weather-mode "weather-dash")

(defun my-weather--entry (row reports humidity pressure)
  "Return the day for ACIS ROW, filling gaps from hourly REPORTS.
HUMIDITY and PRESSURE are tables from `my-weather--hourly-stats'."
  (pcase-let* ((`(,date ,rain ,normal ,max ,avgmax ,min ,avgmin) row)
               (hourly (and (equal rain "M")
                            (my-weather--hourly-total reports date)))
               (range (and (or (equal max "M") (equal min "M"))
                           (my-weather--hourly-range reports date)))
               (number (lambda (value)
                         (unless (equal value "M") (string-to-number value)))))
    (make-my-weather--day
     :date date
     :rain (cond (hourly (car hourly))
                 ((equal rain "T") 'trace)
                 (t (funcall number rain)))
     :average (funcall number normal)
     :hourly (cdr hourly)
     :max (or (funcall number max) (car range))
     :avgmax (funcall number avgmax)
     :min (or (funcall number min) (cadr range))
     :avgmin (funcall number avgmin)
     :partial (and range t)
     :humidity (gethash date humidity)
     :pressure (gethash date pressure))))

(defun my-weather--fetch (station timezone days callback errback)
  "Fetch the last DAYS days at STATION in TIMEZONE.
Call CALLBACK with the station name, day entries, (LATITUDE LONGITUDE) and
hourly reports.
ERRBACK is as for `my-weather--get'."
  (let ((params (json-serialize
                 `((sid . ,station)
                   (sdate . ,(format-time-string
                              "%F" (time-subtract nil (* (1- days) 86400)) timezone))
                   (edate . ,(my-weather--today-date timezone))
                   (elems . [((name . "pcpn")) ((name . "pcpn") (normal . "1"))
                             ((name . "maxt")) ((name . "maxt") (normal . "1"))
                             ((name . "mint")) ((name . "mint") (normal . "1"))])))))
    (my-weather--get
     (concat "https://data.rcc-acis.org/StnData?params=" (url-hexify-string params))
     (lambda (body)
       (let* ((reply (my-weather--json body))
              (rows (or (alist-get 'data reply)
                        (error "No data for %s: %s" station (alist-get 'error reply))))
              (meta (alist-get 'meta reply))
              (finish
               (my-weather--guard
                (lambda (csv)
                  (let* ((reports (my-weather--parse-reports csv))
                         (humidity (my-weather--hourly-stats
                                    reports #'my-weather--report-humidity))
                         (pressure (my-weather--hourly-stats
                                    reports #'my-weather--report-pressure)))
                    (funcall callback
                             (alist-get 'name meta)
                             (mapcar (lambda (row)
                                       (my-weather--entry
                                        row reports humidity pressure))
                                     rows)
                             ;; ACIS lists longitude first.
                             (reverse (alist-get 'll meta))
                             reports)))
                errback)))
         (my-weather--hourly-reports
          station timezone (car (car rows)) (car (car (last rows)))
          finish
          ;; Daily rain and temperatures still work without the hourly reports.
          (lambda (text)
            (funcall finish nil)
            (my-weather--complain (concat "no hourly data: " text))))))
     errback)))

(defvar my-weather--request 0
  "Number of the latest load; replies to older ones are dropped.")

(defun my-weather--update (buffer request function)
  "Call FUNCTION in BUFFER, unless REQUEST has been superseded."
  (when (and (= request my-weather--request) (buffer-live-p buffer))
    ;; Selecting the window keeps its point in step with the redrawn table.
    (if-let* ((window (get-buffer-window buffer t)))
        (with-selected-window window (funcall function))
      (with-current-buffer buffer (funcall function)))))

(defun my-weather--receive (buffer request station variable value)
  "Set VARIABLE to VALUE in BUFFER, unless REQUEST or STATION is out of date.
An error string does not replace data already there."
  (my-weather--update
   buffer request
   (lambda ()
     (when (equal station my-weather-station)
       (if (and (stringp value) (consp (symbol-value variable)))
           (my-weather--complain value)
         (set variable value)
         (when (eq my-weather--mode 'current)
           ;; Replies arrive one by one; don't scroll back to the top.
           (my-weather--rerender)))))))

(defun my-weather--fetch-observation (station callback errback)
  "Pass CALLBACK the observation at STATION and its (LATITUDE LONGITUDE)."
  (my-weather--get
   (format "https://api.weather.gov/stations/%s/observations/latest" station)
   (lambda (body)
     (let ((reply (my-weather--json body)))
       (funcall callback
                (alist-get 'properties reply)
                ;; GeoJSON lists longitude first.
                (reverse (alist-get 'coordinates (alist-get 'geometry reply))))))
   errback))

(defun my-weather--fetch-forecast (location timezone callback errback)
  "Pass CALLBACK today's forecast periods at LOCATION in TIMEZONE."
  (let ((units (if (eq my-weather-units 'metric) "si" "us"))
        (parse (lambda (body)
                 (alist-get 'properties (my-weather--json body)))))
    ;; The forecast address for a location has to be looked up first.
    (my-weather--get
     (format "https://api.weather.gov/points/%.4f,%.4f"
             (car location) (cadr location))
     (lambda (body)
       (my-weather--get
        (concat (alist-get 'forecast (funcall parse body)) "?units=" units)
        (lambda (body)
          (let ((periods (alist-get 'periods (funcall parse body)))
                (today (my-weather--today-date timezone)))
            (funcall callback
                     (or (seq-filter (lambda (period)
                                       (string-prefix-p
                                        today (alist-get 'startTime period)))
                                     periods)
                         (seq-take periods 1)))))
        errback))
     errback)))

(defun my-weather--fetch-conditions (buffer request station timezone)
  "Fetch the observation and forecast ahead of the daily data.
Return a list (OBSERVATION FORECAST), filled in as replies arrive."
  (let* ((replies (list nil nil))
         (observed (lambda (value)
                     (setcar replies value)
                     (my-weather--receive
                      buffer request station 'my-weather--observation value)))
         (forecast (lambda (value)
                     (setcar (cdr replies) value)
                     (my-weather--receive
                      buffer request station 'my-weather--forecast value))))
    (my-weather--fetch-observation
     station
     (lambda (value location)
       (funcall observed value)
       (if location
           (my-weather--fetch-forecast location timezone forecast forecast)
         (funcall forecast "no station location")))
     (lambda (text)
       (funcall observed text)
       (funcall forecast text)))
    replies))

(defun my-weather--fetch-current (&optional skip-conditions)
  "Fetch the latest observation, forecast and maps for this buffer.
SKIP-CONDITIONS non-nil fetches only the maps."
  (when my-weather--location
    (let* ((buffer (current-buffer))
           (request my-weather--request)
           (station my-weather-station)
           (timezone my-weather-timezone)
           (observed (lambda (value)
                       (my-weather--receive
                        buffer request station 'my-weather--observation value)))
           (forecast (lambda (value)
                       (my-weather--receive
                        buffer request station 'my-weather--forecast value))))
      (unless skip-conditions
        (my-weather--fetch-observation
         station (lambda (value _) (funcall observed value)) observed)
        (my-weather--fetch-forecast
         my-weather--location timezone forecast forecast))
      (when (my-weather--svg-p)
        (let ((satellite (lambda (value)
                           (my-weather--receive
                            buffer request station 'my-weather--satellite value)))
              (air (lambda (value)
                     (my-weather--receive
                      buffer request station 'my-weather--air-map value)))
              (temperature (lambda (value)
                             (my-weather--receive
                              buffer request station
                              'my-weather--temperature-map value)))
              (radar (lambda (value)
                       (my-weather--receive
                        buffer request station 'my-weather--radar value)))
              (moisture (lambda (value)
                          (my-weather--receive
                           buffer request station
                           'my-weather--moisture-map value))))
          (my-weather--fetch-radar
           my-weather--location timezone radar radar)
          (my-weather--fetch-satellite
           my-weather--location timezone satellite satellite)
          (my-weather--fetch-air-map
           my-weather--location timezone air air)
          (my-weather--fetch-temperature-map
           my-weather--location timezone temperature temperature)
          (my-weather--fetch-moisture-map
           my-weather--location timezone moisture moisture))))))

(defun my-weather--display (buffer)
  "Select BUFFER, in a centered popup if `my-weather-popup' is non-nil."
  (if (not (and my-weather-popup
                (or (display-graphic-p) (featurep 'tty-child-frames))))
      (pop-to-buffer buffer)
    (pop-to-buffer
     buffer
     `((display-buffer-reuse-window display-buffer-in-child-frame)
       (reusable-frames . visible)
       (child-frame-parameters
        . ((width . 0.8) (height . 0.8) (left . 0.5) (top . 0.5)
           ;; Its own minibuffer keeps prompts inside the popup.
           (minibuffer . t) (undecorated . t) (fullscreen . nil)
           (child-frame-border-width . 2)
           (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)))))
    (when (frame-parent)
      (let ((frame (selected-frame)))
        (set-face-background 'child-frame-border
                             (face-foreground 'shadow nil t) frame)
        ;; `frame-auto-hide-function' may iconify, which leaves a child frame.
        (set-frame-parameter frame 'auto-hide-function
                             (lambda () (delete-frame frame)))))))

(defun my-weather--load (station timezone days)
  "Show DAYS days of weather at STATION in TIMEZONE once fetched.
Data already shown stays if the fetch fails."
  (let ((buffer (get-buffer-create "*weather*"))
        (request (setq my-weather--request (1+ my-weather--request)))
        (units my-weather-units)
        replies)
    (my-weather--display buffer)
    (unless (derived-mode-p 'my-weather-mode)
      (my-weather-mode))
    (unless my-weather--days
      (setq my-weather--status (format "Loading %s..." station)
            my-weather--observation nil
            my-weather--forecast nil)
      (my-weather--render))
    (when (eq my-weather--mode 'current)
      (setq replies (my-weather--fetch-conditions
                     buffer request station timezone)))
    (message "Fetching weather for %s..." station)
    (let ((fail (lambda (text)
                  (my-weather--update
                   buffer request
                   (lambda ()
                     (my-weather--complain text)
                     (cond ((not my-weather--days)
                            (setq my-weather--status
                                  (concat "Could not load: " text))
                            (my-weather--render))
                           ;; This load dropped any replies still pending.
                           ((eq my-weather--mode 'current)
                            (my-weather--fetch-current))))))))
      (my-weather--fetch
       station timezone days
       (lambda (name entries location reports)
         (let* ((first (my-weather--day-date (car entries)))
                (last (my-weather--day-date (car (last entries))))
                (show (my-weather--guard
                       (lambda (sun sunshine air air-hours)
                         (my-weather--update
                          buffer request
                          (lambda ()
                            (dolist (day entries)
                              (setf (my-weather--day-air day)
                                    (gethash (my-weather--day-date day) air)))
                            (seq-mapn
                             (lambda (day sun)
                               (pcase-let ((`(,rise ,set ,daylight ,sunshine) sun))
                                 (setf (my-weather--day-sunrise day) rise
                                       (my-weather--day-sunset day) set
                                       (my-weather--day-daylight day) daylight
                                       (my-weather--day-sunshine day) sunshine)))
                             entries sun)
                            (setq my-weather-station station
                                  my-weather-timezone timezone
                                  my-weather--name name
                                  my-weather--days entries
                                  my-weather--hours
                                  (my-weather--day-hours
                                   reports last
                                   (string-to-number
                                    (format-time-string "%H" nil timezone))
                                   air-hours sunshine)
                                  my-weather--location location
                                  my-weather--observation
                                  (and (consp (car replies)) (car replies))
                                  my-weather--forecast
                                  (and (consp (cadr replies)) (cadr replies))
                                  my-weather--satellite nil
                                  my-weather--air-map nil
                                  my-weather--radar nil
                                  my-weather--temperature-map nil
                                  my-weather--moisture-map nil
                                  my-weather--selected (1- (length entries)))
                            (my-weather--render)
                            (when (eq my-weather--mode 'current)
                              ;; Refetch what failed or has the wrong units.
                              (my-weather--fetch-current
                               (and replies
                                    (eq units my-weather-units)
                                    (not (seq-some #'stringp replies)))))
                            ;; Leave any error reported meanwhile on screen.
                            (when (string-prefix-p "Fetching weather"
                                                   (or (current-message) ""))
                              (message nil)))))
                       fail))
                (with-air
                 (lambda (sun sunshine)
                   (my-weather--fetch-air
                    location timezone first last
                    (lambda (air air-hours)
                      (funcall show sun sunshine air air-hours))
                    ;; The other modes still work without the air data.
                    (lambda (text)
                      (funcall show sun sunshine
                               (make-hash-table) (make-hash-table))
                      (my-weather--complain (concat "no air data: " text)))))))
           (my-weather--fetch-sun
            location timezone first last
            with-air
            ;; The other modes still work without the sun data.
            (lambda (text)
              (funcall with-air (make-list (length entries) nil) (make-hash-table))
              (my-weather--complain (concat "no sun data: " text))))))
       fail))))

(defun my-weather ()
  "Show daily weather for the last `my-weather-days' days.
Daily rainfall totals, temperatures and 1991-2020 averages come from
NOAA's ACIS service; T means a trace amount.  Days it lacks, such as
today, are filled from hourly airport reports, which also give humidity
and sea-level pressure.  The current mode shows the latest observation and
today's National Weather Service forecast, plus radar, temperature,
moisture, air quality and satellite maps in graphical Emacs.  The sun mode shows
sunrise, sunset, daylight and Open-Meteo's modeled hours of sunshine.
The air mode shows Open-Meteo's modeled US air quality index.
\\<my-weather-mode-map>\\[my-weather-toggle-period] switches to today's hourly data."
  (interactive)
  (my-weather--fetch-stations)
  (my-weather--load my-weather-station my-weather-timezone my-weather-days))

(defun my-weather--shown-days ()
  (if my-weather--days (length my-weather--days) my-weather-days))

(defun my-weather-set-range (days)
  "Show the last DAYS days."
  (interactive (list (read-number "Days to show: " (my-weather--shown-days))))
  (unless (and (integerp days) (> days 0))
    (user-error "Days must be a positive whole number"))
  (my-weather--load my-weather-station my-weather-timezone days))

(defvar my-weather--stations nil
  "Alist of (LABEL CODE TIMEZONE) for US stations, fetched once.")

(defun my-weather--code (id)
  "Return the airport code for Mesonet station ID, or nil."
  (let ((case-fold-search nil))
    (cond ((string-match-p "\\`[A-Z]\\{3\\}\\'" id) (concat "K" id))
          ((string-match-p "\\`[PT][A-Z]\\{3\\}\\'" id) id))))

(defvar my-weather--stations-process nil)

(defun my-weather--parse-stations (body)
  "Set `my-weather--stations' from the GeoJSON BODY."
  (let ((reply (my-weather--json body)))
    (setq my-weather--stations
          (delq nil
                (mapcar
                 (lambda (feature)
                   (let-alist (alist-get 'properties feature)
                     (when-let* (((member .country '("US" "PR" "GU" "VI")))
                                 (.online)
                                 (code (my-weather--code .sid)))
                       (list (format "%s  %s, %s" code .sname .state) code .tzname))))
                 (alist-get 'features reply))))))

(defun my-weather--fetch-stations ()
  "Fetch the station list unless it is known or already on its way."
  (unless (or my-weather--stations (process-live-p my-weather--stations-process))
    (setq my-weather--stations-process
          (my-weather--get "https://mesonet.agron.iastate.edu/geojson/network/AZOS.geojson"
                           #'my-weather--parse-stations))))

(defun my-weather-set-station ()
  "Choose a station by name or airport code."
  (interactive)
  (unless my-weather--stations
    (my-weather--fetch-stations)
    (user-error "Still fetching the station list; try again shortly"))
  (let* ((completion-ignore-case t)
         (completion-styles (cons 'substring completion-styles))
         (choice (completing-read "Station (name or code): " my-weather--stations nil t)))
    (pcase-let ((`(,_ ,code ,timezone)
                 (or (assoc choice my-weather--stations)
                     (user-error "No station chosen"))))
      (my-weather--load code timezone (my-weather--shown-days)))))

(provide 'weather-dash)
;;; weather-dash.el ends here
