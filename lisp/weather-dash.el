;;; weather-dash.el --- Weather dashboard  -*- lexical-binding: t; -*-

;;; Commentary:

;; `M-x my-weather' shows current conditions, rain, sun, temperature,
;; humidity and pressure for a US airport weather station.

;;; Code:

(require 'color)
(require 'svg)
(require 'transient)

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

(defun my-weather--get (url callback &optional errback)
  "Fetch URL in the background, then call CALLBACK with its body.
If curl or CALLBACK fails, call ERRBACK with a description.
Return the curl process, or nil if it could not start."
  (let ((output (generate-new-buffer " *weather-fetch*" t))
        (fail (or errback #'my-weather--complain)))
    (condition-case err
        (make-process
         :name "weather-fetch"
         :buffer output
         :command (list "curl" "-q" "-sS" "-f" "-L" "--max-time" "30"
                        "--retry" "3" "--retry-max-time" "60" url)
         :coding 'utf-8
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

(defun my-weather--hourly-range (reports date)
  "Return (MAX MIN) temperature in REPORTS for DATE, or nil."
  (let ((start 0)
        (temps nil))
    (while (string-match (concat "^[A-Z0-9]+," date " [0-9:]+,[^,\n]*,\\(-?[0-9.]+\\)")
                         reports start)
      (push (string-to-number (match-string 1 reports)) temps)
      (setq start (match-end 0)))
    (when temps
      (list (apply #'max temps) (apply #'min temps)))))

(defun my-weather--hourly-stats (reports column)
  "Return a table from date to (MEAN MAX MIN) of COLUMN in REPORTS."
  (let ((values (make-hash-table :test #'equal))
        (stats (make-hash-table :test #'equal)))
    (dolist (line (split-string (or reports "") "\n" t))
      (let* ((fields (split-string line ","))
             (value (nth column fields)))
        (when (and value (string-match-p "\\`-?[0-9.]+\\'" value))
          (push (string-to-number value)
                (gethash (car (split-string (nth 1 fields))) values)))))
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
  (let ((start 0)
        (total 0.0)
        (measured nil)
        (trace nil)
        (last-time nil))
    (while (string-match (concat "^[A-Z0-9]+," date " \\([0-9:]+\\),\\([0-9.]+\\|[TM]\\)")
                         reports start)
      (setq last-time (match-string 1 reports)
            start (match-end 0))
      (pcase (match-string 2 reports)
        ("M")
        ("T" (setq measured t trace t))
        (inches (setq measured t
                      total (+ total (string-to-number inches))))))
    (when measured
      (cons (if (and trace (= total 0)) 'trace total) last-time))))

;;; weather dashboard

(defcustom my-weather-units 'imperial
  "Units for the weather dashboard."
  :type '(choice (const imperial) (const metric))
  :group 'applications)

(defcustom my-weather-rain-colors '("#1e3a8a" . "#93c5fd")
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

(defface my-weather-humidity
  '((t :foreground "medium sea green"))
  "Range bars in the humidity graph."
  :group 'applications)

(defcustom my-weather-pressure-colors
  '((995 . "#4338ca")
    (1013 . "#9370db")
    (1030 . "#f472b6"))
  "Gradient of the pressure graph's bars, lowest first.
Each element is (HPA . COLOR)."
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
  "List of (DATE RAIN AVERAGE HOURLY TEMPS HUMIDITY PRESSURE), oldest first.
RAIN is inches, `trace' or nil if unknown.  AVERAGE is inches or nil.
HOURLY is the time of the last hourly report when RAIN was summed from them.
TEMPS is (MAX AVGMAX MIN AVGMIN PARTIAL); temperatures are Fahrenheit or
nil, and PARTIAL is non-nil if MAX or MIN came from hourly reports.
HUMIDITY (percent) and PRESSURE (hPa) are (MEAN MAX MIN) or nil.")
(defvar-local my-weather--selected 0
  "Index of the day under point in the table.")
(defvar-local my-weather--chart-size nil
  "Window (WIDTH . HEIGHT) in pixels that the graph was drawn for.")
(defvar-local my-weather--location nil
  "(LATITUDE LONGITUDE) of the station.")
(defvar-local my-weather--observation nil
  "Latest observation alist, an error string, or nil while loading.")
(defvar-local my-weather--forecast nil
  "List of today's forecast periods, an error string, or nil while loading.")
(defvar-local my-weather--status nil
  "Text shown while the buffer has no data.")
(defvar-local my-weather--view 'table)
(defvar-local my-weather--mode 'current)
(defvar-local my-weather--sun nil
  "List of (SUNRISE SUNSET DAYLIGHT SUNSHINE) parallel to `my-weather--days'.
The times are strings and the durations seconds; any may be nil.")

(defun my-weather--unit ()
  (if (eq my-weather-units 'metric) "mm" "in"))

(defun my-weather--convert (inches)
  (if (eq my-weather-units 'metric) (* 25.4 inches) inches))

(defun my-weather--number (inches)
  (format (if (eq my-weather-units 'metric) "%.1f" "%.2f")
          (my-weather--convert inches)))

(defun my-weather--average (inches)
  (if inches (my-weather--number inches) "-"))

(defun my-weather--inches (day)
  (if (numberp (nth 1 day)) (nth 1 day) 0.0))

(defun my-weather--amount (day)
  (pcase (nth 1 day)
    ('nil "-")
    ('trace "T")
    (inches (my-weather--number inches))))

(defun my-weather--note (day)
  (if (nth 3 day) (format "  (hourly, through %s)" (nth 3 day)) ""))

(defun my-weather--totals ()
  "Return (RAIN AVERAGE) in inches over all days.
AVERAGE is nil if any day lacks one."
  (let ((averages (mapcar (lambda (day) (nth 2 day)) my-weather--days)))
    (list (apply #'+ 0.0 (mapcar #'my-weather--inches my-weather--days))
          (unless (memq nil averages) (apply #'+ 0.0 averages)))))

(defun my-weather--day-row (day &optional index)
  "Return the grid row for DAY, tagged with its INDEX."
  (list (list (car day)
              (my-weather--amount day)
              (my-weather--average (nth 2 day)))
        (my-weather--note day)
        index))

(defun my-weather--total-row ()
  (pcase-let ((`(,rain ,average) (my-weather--totals)))
    (list (list (format "%d-day total" (length my-weather--days))
                (my-weather--number rain)
                (my-weather--average average))
          "")))

(defun my-weather--fetch-sun (location timezone first last callback errback)
  "Pass CALLBACK the sun entries at LOCATION from date FIRST through LAST.
TIMEZONE is the location's.  ERRBACK is as for `my-weather--get'."
  (my-weather--get
   (format "https://archive-api.open-meteo.com/v1/archive?latitude=%s&longitude=%s&start_date=%s&end_date=%s&daily=sunrise,sunset,daylight_duration,sunshine_duration&timezone=%s"
           (car location) (cadr location) first last
           (url-hexify-string timezone))
   (lambda (body)
     (let ((daily (alist-get 'daily (json-parse-string body
                                                       :object-type 'alist :array-type 'list
                                                       :null-object nil))))
       (funcall callback
                (seq-mapn (lambda (rise set daylight sunshine)
                            (list (and rise (substring rise 11)) (and set (substring set 11))
                                  daylight sunshine))
                          (alist-get 'sunrise daily) (alist-get 'sunset daily)
                          (alist-get 'daylight_duration daily)
                          (alist-get 'sunshine_duration daily)))))
   errback))

(defun my-weather--duration (seconds)
  "Format SECONDS as hours:minutes."
  (if seconds
      (let ((minutes (round seconds 60)))
        (format "%d:%02d" (/ minutes 60) (% minutes 60)))
    "-"))

(defun my-weather--sun-row (day sun &optional index)
  "Return the grid row for DAY and its SUN entry, tagged with INDEX."
  (pcase-let ((`(,rise ,set ,daylight ,sunshine) sun))
    (list (list (car day) (or rise "-") (or set "-")
                (my-weather--duration daylight)
                (my-weather--duration sunshine))
          ;; The model fills in the rest of today with its forecast.
          (if (equal (car day) (format-time-string "%F" nil my-weather-timezone))
              "  (includes forecast)"
            "")
          index)))

(defun my-weather--sun-total-row ()
  (let ((total (lambda (field)
                 (let ((known (delq nil (mapcar field my-weather--sun))))
                   (my-weather--duration (and known (apply #'+ known)))))))
    (list (list (format "%d-day total" (length my-weather--days)) "" ""
                (funcall total #'caddr)
                (funcall total #'cadddr))
          "")))

(defun my-weather--degrees (fahrenheit)
  (if (eq my-weather-units 'metric) (/ (- fahrenheit 32) 1.8) fahrenheit))

(defun my-weather--temperature (fahrenheit)
  (if fahrenheit (format "%.0f" (my-weather--degrees fahrenheit)) "-"))

(defun my-weather--temperature-row (day &optional index)
  "Return the grid row for the temperatures of DAY, tagged with INDEX."
  (pcase-let ((`(,max ,avgmax ,min ,avgmin ,partial) (nth 4 day)))
    (list (cons (car day)
                (mapcar #'my-weather--temperature (list max avgmax min avgmin)))
          (if partial "  (includes hourly, so far)" "")
          index)))

(defun my-weather--mean-row (field columns formatter)
  "Return the row of mean values, skipping unknown ones.
Average each of COLUMNS of day element FIELD and format with FORMATTER."
  (list (cons (format "%d-day mean" (length my-weather--days))
              (mapcar (lambda (column)
                        (let ((known (delq nil (mapcar (lambda (day)
                                                         (nth column (nth field day)))
                                                       my-weather--days))))
                          (funcall formatter
                                   (and known (/ (apply #'+ 0.0 known) (length known))))))
                      columns))
        ""))

(defun my-weather--percent (value)
  (if value (format "%.0f" value) "-"))

(defun my-weather--pressure-value (hpa)
  (if (eq my-weather-units 'metric) hpa (* 0.02953 hpa)))

(defun my-weather--pressure (hpa)
  (if hpa
      (format (if (eq my-weather-units 'metric) "%.1f" "%.2f")
              (my-weather--pressure-value hpa))
    "-"))

(defun my-weather--stats-row (day field formatter &optional index)
  "Return the grid row for element FIELD of DAY, tagged with INDEX.
FORMATTER formats each of the mean, maximum and minimum."
  (list (cons (car day)
              (mapcar (lambda (column) (funcall formatter (nth column (nth field day))))
                      '(0 1 2)))
        (if (equal (car day) (format-time-string "%F" nil my-weather-timezone))
            "  (so far)"
          "")
        index))

(defun my-weather--row (n &optional index)
  "Return the current mode's grid row for day N, tagged with INDEX."
  (let ((day (nth n my-weather--days)))
    (pcase my-weather--mode
      ('sun (my-weather--sun-row day (nth n my-weather--sun) index))
      ('temperature (my-weather--temperature-row day index))
      ('humidity (my-weather--stats-row day 5 #'my-weather--percent index))
      ('pressure (my-weather--stats-row day 6 #'my-weather--pressure index))
      (_ (my-weather--day-row day index)))))

(defun my-weather--insert-grid (rows &optional graph)
  "Insert a grid of ROWS under the current mode's header.
Each row is (CELLS NOTE INDEX TOTAL); NOTE goes to the right of the grid.
TOTAL is non-nil for a row to shade.  GRAPH drops the sun times."
  (let* ((trim (lambda (cells)
                 (if (and graph (eq my-weather--mode 'sun))
                     (cons (car cells) (nthcdr 3 cells))
                   cells)))
         (header (funcall
                  trim
                  (pcase my-weather--mode
                    ('sun '("Date" "Sunrise" "Sunset" "Daylight" "Sunshine"))
                    ('temperature '("Date" "Max" "Avg max" "Min" "Avg min"))
                    ((or 'humidity 'pressure) '("Date" "Mean" "Max" "Min"))
                    (_ '("Date" "Rain" "Average")))))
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
  (append (pcase my-weather--mode
            ('sun (my-weather--sun-total-row))
            ('temperature (my-weather--mean-row 4 '(0 1 2 3) #'my-weather--temperature))
            ('humidity (my-weather--mean-row 5 '(0 1 2) #'my-weather--percent))
            ('pressure (my-weather--mean-row 6 '(0 1 2) #'my-weather--pressure))
            (_ (my-weather--total-row)))
          '(nil t)))

(defun my-weather--insert-table ()
  (my-weather--insert-grid
   (append (mapcar (lambda (n) (my-weather--row n n))
                   (number-sequence 0 (1- (length my-weather--days))))
           (list (my-weather--total)))))

;;; graph

(defun my-weather--color (face)
  "Return the foreground of FACE as a color SVG understands."
  (let* ((name (face-foreground face nil 'default))
         (rgb (color-name-to-rgb name)))
    (if rgb (apply #'color-rgb-to-hex (append rgb '(2))) name)))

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
         (every (max 1 (ceiling (* 3 char) slot)))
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
    (let ((count (length my-weather--days))
          months)
      (seq-do-indexed
       (lambda (day n)
         (let ((x (+ left (* slot (+ n 0.5))))
               (month (substring (car day) 0 7)))
           ;; Count back from the end so that today is always labeled.
           (when (= 0 (% (- count 1 n) every))
             (funcall text (substring (car day) 8) x (+ bottom (* 1.3 font-size)) "middle"))
           (unless (equal month (caar months))
             (push (cons month (+ left (* slot n))) months))))
       my-weather--days)
      (let (next)
        (pcase-dolist (`(,month . ,x) months)
          ;; A sliver of a month gives up its label to the next one.
          (unless (and next (< (- next x) (* 4 char)))
            (funcall text (format-time-string
                           "%b" (encode-time 0 0 12 1 (string-to-number (substring month 5)) 2000))
                     x (+ bottom (* 2.6 font-size)) "start"))
          (setq next x))))
    ;; The default scaling would enlarge the image past the window.
    (svg-image svg :scale 1)))

(defun my-weather--ranges (field low high convert)
  "Return (LOW . HIGH) or nil for each day, from columns of element FIELD.
CONVERT maps each value to the displayed unit."
  (mapcar (lambda (day)
            (let ((bottom (nth low (nth field day)))
                  (top (nth high (nth field day))))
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

(defun my-weather--graph-image (size)
  "Return the current mode's chart, SIZE (WIDTH . HEIGHT) pixels."
  (pcase my-weather--mode
    ('temperature
     (my-weather--range-chart
      size (my-weather--ranges 4 2 0 #'my-weather--degrees)
      (lambda (value) (format "%.0f" value))
      (mapcar (pcase-lambda (`(,degrees . ,color))
                (cons (my-weather--degrees degrees) color))
              my-weather-temperature-colors)
      (mapcar (lambda (day)
                (pcase-let ((`(,_ ,avgmax ,_ ,avgmin) (nth 4 day)))
                  (mapcar #'my-weather--degrees
                          (delq nil (list avgmax avgmin)))))
              my-weather--days)))
    ('humidity
     (my-weather--range-chart
      size (my-weather--ranges 5 2 1 #'identity)
      #'my-weather--percent 'my-weather-humidity))
    ('pressure
     (my-weather--range-chart
      size (my-weather--ranges 6 2 1 #'my-weather--pressure-value)
      (lambda (value) (format (if (eq my-weather-units 'metric) "%.0f" "%.2f") value))
      (mapcar (pcase-lambda (`(,hpa . ,color))
                (cons (my-weather--pressure-value hpa) color))
              my-weather-pressure-colors)))
    (_
     (let* ((sun (eq my-weather--mode 'sun))
            (hours (lambda (field)
                     (mapcar (lambda (entry) (/ (or (nth field entry) 0) 3600.0))
                             my-weather--sun)))
            (values (if sun
                        (funcall hours 3)
                      (mapcar #'my-weather--inches my-weather--days)))
            (daylight (and sun (funcall hours 2)))
            (from-zero (lambda (value) (and (> value 0) (cons 0 value))))
           (high (apply #'max 0.01 (append values daylight))))
       (my-weather--chart
        size 0 high
        (if sun
            (lambda (value) (format "%.1f" value))
          #'my-weather--number)
        (mapcar from-zero values)
        (if sun
            'my-weather-sun
          (list (cons 0 (car my-weather-rain-colors))
                (cons high (cdr my-weather-rain-colors))))
        (mapcar from-zero daylight))))))

(defun my-weather--insert-graph ()
  "Insert the chart and the summary row, sized to fit the window."
  (if (not (and (display-graphic-p) (image-type-available-p 'svg)))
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
  "Redraw the graph if WINDOW has changed size."
  (with-current-buffer (window-buffer window)
    (when (and my-weather--days
               (eq my-weather--view 'graph)
               (not (eq my-weather--mode 'current))
               (not (equal my-weather--chart-size (my-weather--window-size window))))
      (with-selected-window window
        (my-weather--render)))))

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
      (hl-line-mode -1))))

(defun my-weather--value (observation key)
  (alist-get 'value (alist-get key observation)))

(defun my-weather--celsius (value)
  "Format VALUE in degrees Celsius in the current units."
  (if value
      (format "%s °%s" (my-weather--temperature (+ 32 (* 1.8 value)))
              (if (eq my-weather-units 'metric) "C" "F"))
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
           (concat (nerd-icons-wicon (concat "nf-weather-" name)) " " text))
          (text)
          (t "-"))))

(defun my-weather--insert-observation ()
  (pcase my-weather--observation
    ('nil (insert "Loading current conditions...\n"))
    ((and (pred stringp) text) (insert "No observation: " text "\n"))
    (observation
     (let ((humidity (my-weather--value observation 'relativeHumidity))
           (pressure (or (my-weather--value observation 'seaLevelPressure)
                         (my-weather--value observation 'barometricPressure)))
           (visibility (my-weather--value observation 'visibility))
           (time (date-to-time (alist-get 'timestamp observation))))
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
                              (t (format "%.0f mi" (/ visibility 1609.344)))))))
         (insert (format "  %-12s %s\n" label value)))))))

(defun my-weather--insert-forecast ()
  (insert "Today's forecast (National Weather Service)\n")
  (pcase my-weather--forecast
    ('nil (insert "\nLoading forecast...\n"))
    ((and (pred stringp) text) (insert "\nNo forecast: " text "\n"))
    (periods
     (dolist (period periods)
       (let-alist period
         (insert (format "\n%s: %s °%s, %s\n"
                         .name .temperature .temperatureUnit .shortForecast))
         (let ((start (point))
               (fill-column 72)
               (fill-prefix "  "))
           (insert fill-prefix .detailedForecast "\n")
           (fill-region start (point))))))))

(defun my-weather--render-data ()
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (format "%s (%s) %s\n\n"
                    my-weather--name my-weather-station
                    (pcase my-weather--mode
                      ('current "current conditions")
                      ('sun "sun (sunshine is an Open-Meteo model estimate)")
                      ('temperature (format "temperature (°%s)"
                                            (if (eq my-weather-units 'metric) "C" "F")))
                      ('humidity "relative humidity (%)")
                      ('pressure (format "sea-level pressure (%s)"
                                         (if (eq my-weather-units 'metric) "hPa" "inHg")))
                      (_ (format "rainfall (%s)" (my-weather--unit))))))
    (cond
     ((eq my-weather--mode 'current)
      (my-weather--insert-observation)
      (insert "\n")
      (my-weather--insert-forecast)
      (goto-char (point-min)))
     ((eq my-weather--view 'table)
          (my-weather--insert-table)
          (goto-char (point-min))
          (when-let* ((match (text-property-search-forward
                              'my-weather-day my-weather--selected #'eql)))
            (goto-char (prop-match-beginning match))))
     (t
      (my-weather--insert-graph)
      (goto-char (point-min))))
    ;; In the table the highlight starts on today and follows the cursor.
    (hl-line-mode (if (and (eq my-weather--view 'table)
                           (not (eq my-weather--mode 'current)))
                      1 -1))))

(defun my-weather--set-mode (mode)
  "Show MODE."
  (when-let* ((day (get-text-property (point) 'my-weather-day)))
    (setq my-weather--selected day))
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

(defun my-weather-toggle-view ()
  "Switch between the table and the graph."
  (interactive)
  (when (eq my-weather--mode 'current)
    (user-error "Current conditions have no graph"))
  ;; Keep the table row under point as the selected day.
  (when-let* ((day (get-text-property (point) 'my-weather-day)))
    (setq my-weather--selected day))
  (setq my-weather--view (if (eq my-weather--view 'table) 'graph 'table))
  (my-weather--render))

(defun my-weather-toggle-units ()
  "Switch between imperial and metric measures."
  (interactive)
  (my-weather--check-mode)
  (when-let* ((day (get-text-property (point) 'my-weather-day)))
    (setq my-weather--selected day))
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
    ("b" "Barometer" my-weather-show-pressure :transient t)]
   ["Show"
    ("v" (lambda () (if (eq my-weather--view 'table) "Graph" "Table"))
     my-weather-toggle-view :transient t
     :if-not (lambda () (eq my-weather--mode 'current)))
    ("u" (lambda () (if (eq my-weather-units 'metric) "Imperial units" "Metric units"))
     my-weather-toggle-units :transient t
     :if-not (lambda () (memq my-weather--mode '(sun humidity))))]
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
                 ("v" my-weather-toggle-view)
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
    "---"
    ["Graph View" my-weather-toggle-view
     :style toggle :selected (eq my-weather--view 'graph)]
    ["Metric Units" my-weather-toggle-units
     :style toggle :selected (eq my-weather-units 'metric)]
    "---"
    ["Set Range..." my-weather-set-range]
    ["Choose Station..." my-weather-set-station]))

(define-derived-mode my-weather-mode special-mode "Weather"
  "Major mode for the weather dashboard."
  (setq truncate-lines t)
  (add-hook 'window-size-change-functions #'my-weather--resize nil t)
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (my-weather--load my-weather-station my-weather-timezone
                                  (my-weather--shown-days)))))

;; Set by `define-derived-mode' below.
(declare-function my-weather-mode "weather-dash")

(defun my-weather--entry (row reports humidity pressure)
  "Return the day entry for ACIS ROW, filling gaps from hourly REPORTS.
HUMIDITY and PRESSURE are tables from `my-weather--hourly-stats'."
  (pcase-let* ((`(,date ,rain ,normal ,max ,avgmax ,min ,avgmin) row)
               (hourly (and (equal rain "M") (my-weather--hourly-total reports date)))
               (range (and (or (equal max "M") (equal min "M"))
                           (my-weather--hourly-range reports date)))
               (number (lambda (value)
                         (unless (equal value "M") (string-to-number value)))))
    (list date
          (cond (hourly (car hourly))
                ((equal rain "M") nil)
                ((equal rain "T") 'trace)
                (t (string-to-number rain)))
          (funcall number normal)
          (cdr hourly)
          (list (or (funcall number max) (car range))
                (funcall number avgmax)
                (or (funcall number min) (cadr range))
                (funcall number avgmin)
                (and range t))
          (gethash date humidity)
          (gethash date pressure))))

(defun my-weather--fetch (station timezone days callback errback)
  "Fetch the last DAYS days at STATION in TIMEZONE.
Call CALLBACK with the station name, day entries and (LATITUDE LONGITUDE).
ERRBACK is as for `my-weather--get'."
  (let ((params (json-serialize
                 `((sid . ,station)
                   (sdate . ,(format-time-string
                              "%F" (time-subtract nil (* (1- days) 86400)) timezone))
                   (edate . ,(format-time-string "%F" nil timezone))
                   (elems . [((name . "pcpn")) ((name . "pcpn") (normal . "1"))
                             ((name . "maxt")) ((name . "maxt") (normal . "1"))
                             ((name . "mint")) ((name . "mint") (normal . "1"))])))))
    (my-weather--get
     (concat "https://data.rcc-acis.org/StnData?params=" (url-hexify-string params))
     (lambda (body)
       (let* ((reply (json-parse-string body :object-type 'alist :array-type 'list))
              (rows (or (alist-get 'data reply)
                        (error "No data for %s: %s" station (alist-get 'error reply))))
              (meta (alist-get 'meta reply))
              (finish (lambda (reports)
                        (let ((humidity (my-weather--hourly-stats reports 4))
                              (pressure (my-weather--hourly-stats reports 5)))
                          (funcall callback
                                   (alist-get 'name meta)
                                   (mapcar (lambda (row)
                                             (my-weather--entry row reports humidity pressure))
                                           rows)
                                   ;; ACIS lists longitude first.
                                   (reverse (alist-get 'll meta)))))))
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
           (my-weather--render)))))))

(defun my-weather--fetch-current ()
  "Fetch the latest observation and today's forecast for this buffer."
  (when my-weather--location
    (let* ((buffer (current-buffer))
           (request my-weather--request)
           (station my-weather-station)
           (timezone my-weather-timezone)
           (units (if (eq my-weather-units 'metric) "si" "us"))
           (parse (lambda (body)
                    (alist-get 'properties
                               (json-parse-string body :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))))
           (observed (lambda (value)
                       (my-weather--receive
                        buffer request station 'my-weather--observation value)))
           (forecast (lambda (value)
                       (my-weather--receive
                        buffer request station 'my-weather--forecast value))))
      (my-weather--get
       (format "https://api.weather.gov/stations/%s/observations/latest" station)
       (lambda (body) (funcall observed (funcall parse body)))
       observed)
      ;; The forecast address for a location has to be looked up first.
      (my-weather--get
       (format "https://api.weather.gov/points/%.4f,%.4f"
               (car my-weather--location) (cadr my-weather--location))
       (lambda (body)
         (my-weather--get
          (concat (alist-get 'forecast (funcall parse body)) "?units=" units)
          (lambda (body)
            (let* ((periods (alist-get 'periods (funcall parse body)))
                   (today (format-time-string "%F" nil timezone)))
              (funcall forecast
                       (or (seq-filter (lambda (period)
                                         (string-prefix-p today (alist-get 'startTime period)))
                                       periods)
                           (seq-take periods 1)))))
          forecast))
       forecast))))

(defun my-weather--load (station timezone days)
  "Show DAYS days of weather at STATION in TIMEZONE once fetched.
Data already shown stays if the fetch fails."
  (let ((buffer (get-buffer-create "*weather*"))
        (request (setq my-weather--request (1+ my-weather--request))))
    (pop-to-buffer buffer)
    (unless (derived-mode-p 'my-weather-mode)
      (my-weather-mode))
    (unless my-weather--days
      (setq my-weather--status (format "Loading %s..." station))
      (my-weather--render))
    (message "Fetching weather for %s..." station)
    (let ((fail (lambda (text)
                  (my-weather--update
                   buffer request
                   (lambda ()
                     (my-weather--complain text)
                     (unless my-weather--days
                       (setq my-weather--status (concat "Could not load: " text))
                       (my-weather--render)))))))
      (my-weather--fetch
       station timezone days
       (lambda (name entries location)
         (let ((show (lambda (sun)
                       (my-weather--update
                        buffer request
                        (lambda ()
                          (setq my-weather-station station
                                my-weather-timezone timezone
                                my-weather--name name
                                my-weather--days entries
                                my-weather--location location
                                my-weather--observation nil
                                my-weather--forecast nil
                                my-weather--sun sun
                                my-weather--selected (1- (length entries)))
                          (my-weather--render)
                          (when (eq my-weather--mode 'current)
                            (my-weather--fetch-current))
                          ;; Leave any error reported meanwhile on screen.
                          (when (string-prefix-p "Fetching weather"
                                                 (or (current-message) ""))
                            (message nil)))))))
           (my-weather--fetch-sun
            location timezone (car (car entries)) (car (car (last entries)))
            show
            ;; The other modes still work without the sun data.
            (lambda (text)
              (funcall show (make-list (length entries) nil))
              (my-weather--complain (concat "no sun data: " text))))))
       fail))))

(defun my-weather ()
  "Show daily weather for the last `my-weather-days' days.
Daily rainfall totals, temperatures and 1991-2020 averages come from
NOAA's ACIS service; T means a trace amount.  Days it lacks, such as
today, are filled from hourly airport reports, which also give humidity
and sea-level pressure.  The current mode shows the latest observation and
today's National Weather Service forecast.  The sun mode shows
sunrise, sunset, daylight and Open-Meteo's modeled hours of sunshine."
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
  (let ((reply (json-parse-string body :object-type 'alist :array-type 'list
                                  :null-object nil :false-object nil)))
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
