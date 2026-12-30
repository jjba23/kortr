;;; build_demo_gif.scm -- rebuild docs/demo.gif and docs/demo.png.
;;;
;;; Renders the Europe demo with the kortr binary at setup and after every
;;; tick, draws the caption band of each frame with ImageMagick, assembles the
;;; animation with gifsicle and writes the still of the last tick.  The tick
;;; count, the realms and the claims in the captions all come from the command
;;; log kortr writes, so the GIF follows whatever rules.scm does.
;;;
;;; Needs the release binary (cargo build --release), ImageMagick 7 (magick)
;;; and gifsicle.  The script itself uses only GNU Guile 3 and its bundled
;;; modules.  See docs/contributing.org for the recipe.
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

(use-modules (ice-9 popen)
             (ice-9 textual-ports)
             (srfi srfi-1)
             (srfi srfi-13))

;; Captions hold a middle dot and province names hold diacritics, so switch to
;; a UTF-8 locale before any string crosses to ImageMagick or the terminal.
;; The source itself stays ASCII so it reads the same in any locale.
(define (use-utf8-locale!)
  (for-each (lambda (name) (false-if-exception (setlocale LC_ALL name)))
            '("C.UTF-8" "en_US.UTF-8" "C.utf8"))
  (false-if-exception (set-port-encoding! (current-output-port) "UTF-8")))

(use-utf8-locale!)

(define separator (string (integer->char #xB7)))       ; the middle dot in captions

;;; --- where things live ---

(define repo-root
  ;; The script may be started from any directory, so resolve the checkout
  ;; relative to this file.
  (let* ((script (car (command-line)))
         (dir (dirname script)))
    (canonicalize-path (string-append (if (string=? dir "") "." dir) "/.."))))

(define scenario-dir (string-append repo-root "/examples/demo"))
(define map-path (string-append scenario-dir "/map.scm"))
(define gif-path (string-append repo-root "/docs/demo.gif"))
(define still-path (string-append repo-root "/docs/demo.png"))
(define kortr (or (getenv "KORTR") (string-append repo-root "/target/release/kortr")))

;;; --- frame geometry and caption style ---
;;;
;;; The map area of a frame is one tenth of the map canvas (668x934 for the
;;; 6680x9340 Europe map), rendered at twice that size and scaled down so the
;;; borders stay smooth.  The caption band under it is 44 pixels tall, in
;;; DejaVu Sans, light grey on near-black, and shrinks to fit the band.

(define band-height 44)
(define frame-delay 30)                 ; centiseconds per frame
(define caption-background "#10141B")
(define caption-foreground "#DCDCDC")
(define caption-font "DejaVu-Sans")
(define caption-pointsize 15)
(define caption-min-pointsize 11)
(define caption-padding 24)
(define still-scale 5/2)

(define map-width 668)
(define map-height 934)

;;; --- running external commands ---

(define (run command . args)
  ;; Run COMMAND with ARGS, discarding its standard output, and fail on a
  ;; non-zero exit status.  The arguments are positional parameters of a shell
  ;; that only execs them, so nothing is split or expanded.
  (let ((status (apply system* "/bin/sh" "-c" "exec \"$@\" >/dev/null" "sh"
                       command args)))
    (unless (eqv? status 0)
      (error "command failed" command args status))))

(define (capture command . args)
  ;; Run COMMAND with ARGS and return its standard output.
  (let* ((port (apply open-pipe* OPEN_READ command args))
         (text (get-string-all port)))
    (unless (eqv? (close-pipe port) 0)
      (error "command failed" command args))
    text))

;;; --- the map: canvas size and province names ---

(define (read-lines path)
  (call-with-input-file path
    (lambda (port)
      (set-port-encoding! port "UTF-8")
      (string-split (get-string-all port) #\newline))))

(define (after line prefix)
  ;; The rest of LINE after PREFIX, or #f when LINE does not start with it.
  (and (string-prefix? prefix line)
       (substring line (string-length prefix))))

(define (trim text)
  (string-trim-both text (char-set #\space #\tab)))

(define (unquote text)
  ;; The contents of the Scheme string literal TEXT: drop the quotes and
  ;; unescape \" and \\.
  (let loop ((chars (string->list (string-trim-both text (char-set #\"))))
             (out '()))
    (cond
     ((null? chars) (list->string (reverse out)))
     ((and (char=? (car chars) #\\) (pair? (cdr chars)))
      (loop (cddr chars) (cons (cadr chars) out)))
     (else (loop (cdr chars) (cons (car chars) out))))))

(define (field entry key)
  (cdr (assq key entry)))

(define (read-map-source path)
  ;; Return (size . provinces): the canvas size and, for every province, its
  ;; key, default name and kind, read from the generated map program.
  (define size #f)
  (define provinces '())
  (define current #f)
  (define (finish!)
    (when (and current (assq 'key current))
      (set! provinces
            (cons (list (field current 'key)
                        (field current 'name)
                        (field current 'kind))
                  provinces))))
  (for-each
   (lambda (line)
     (cond
      ((after line "          '(size ")
       (let* ((body (car (string-split (after line "          '(size ") #\))))
              (numbers (string-split (trim body) #\space)))
         (set! size (cons (string->number (first numbers))
                          (string->number (second numbers))))))
      ((after line "    (province-form")
       (finish!)
       (set! current '()))
      ((and current (after line "      #:key '"))
       (set! current (cons (cons 'key (trim (after line "      #:key '"))) current)))
      ((and current (after line "      #:name "))
       (set! current (cons (cons 'name (unquote (after line "      #:name "))) current)))
      ((and current (after line "      #:kind '"))
       (set! current (cons (cons 'kind (trim (after line "      #:kind '"))) current)))))
   (read-lines path))
  (finish!)
  (cons size (reverse provinces)))

(define (province-name provinces key)
  (let ((entry (assoc key (map (lambda (p) (cons (first p) (second p))) provinces))))
    (if entry (cdr entry) key)))

(define (land-count provinces)
  (count (lambda (entry) (string=? (third entry) "land")) provinces))

;;; --- the command log: realms and what each tick claimed ---

(define (read-log path)
  ;; Return (realms . claims): the realm keys in declaration order and one
  ;; (tick realm province) claim for every province the rules gave away.
  (define realms '())
  (define claims '())
  (define tick 0)
  (for-each
   (lambda (line)
     (cond
      ((after line "realm-color ")
       (set! realms (append realms (list (first (string-split line #\space))))))
      ((after line "tick ")
       (set! tick (string->number (trim (after line "tick ")))))
      ((after line "owner ")
       (let ((parts (string-split line #\space)))
         (set! claims (cons (list tick (third parts) (second parts)) claims))))))
   (read-lines path))
  (cons realms (reverse claims)))

(define (realm-display key)
  ;; "frisia" -> "Frisia", "holland" -> "Holland".
  (string-append (string-upcase (substring key 0 1)) (substring key 1)))

(define (claims-at claims tick)
  (filter (lambda (claim) (= (first claim) tick)) claims))

(define (last-claim-tick claims)
  (reduce max 0 (map first claims)))

;;; --- captions ---

(define (text-width text size)
  (string->number
   (trim (capture "magick" "-font" caption-font
                  "-pointsize" (number->string size)
                  (string-append "label:" text)
                  "-format" "%w" "info:"))))

(define (fits? text size)
  (<= (text-width text size) (- map-width (* 2 caption-padding))))

(define (caption-size text)
  (let loop ((size caption-pointsize))
    (if (or (<= size caption-min-pointsize) (fits? text size))
        size
        (loop (- size 1)))))

(define (caption-for claims realms provinces tick)
  ;; Setup says how many realms and provinces there are.  Every later tick
  ;; names its claims in realm order, dropping trailing claims for "+N more"
  ;; when the band would overflow.
  (if (= tick 0)
      (string-append "Setup " separator " " (number->string (length realms))
                     " realms hold "
                     (number->string (length (claims-at claims 0))) " provinces")
      (let* ((items (map (lambda (claim)
                           (string-append (realm-display (second claim)) ": "
                                          (province-name provinces (third claim))))
                         (sort (claims-at claims tick)
                               (lambda (a b)
                                 (< (index (second a) realms) (index (second b) realms))))))
             (head (string-append "Tick " (number->string tick))))
        (let loop ((shown (length items)))
          (let* ((dropped (- (length items) shown))
                 (text (string-append
                        head
                        (if (null? items)
                            (string-append " " separator " nothing claimed")
                            (string-append " " separator " "))
                        (string-join (take items shown) (string-append " " separator " "))
                        (if (> dropped 0)
                            (string-append " " separator " +"
                                           (number->string dropped) " more")
                            ""))))
            (if (or (<= shown 0) (fits? text caption-min-pointsize))
                text
                (loop (- shown 1))))))))

(define (index item items)
  (let loop ((rest items) (at 0))
    (cond ((null? rest) (length items))
          ((equal? (car rest) item) at)
          (else (loop (cdr rest) (+ at 1))))))

;;; --- frames ---

(define (frame-path dir tick suffix)
  (string-append dir "/frame" (number->string tick) suffix))

(define (render! dir tick width height)
  ;; Render the scenario at TICK into a BMP of WIDTH x HEIGHT; return the path.
  (let ((bmp (frame-path dir tick ".bmp")))
    (run kortr scenario-dir
         "--ticks" (number->string tick)
         "--out" bmp
         "--size" (string-append (number->string width) "x" (number->string height)))
    bmp))

(define (caption-strip! dir tick caption)
  ;; Draw the caption band as a PNG of its own.
  (let ((path (frame-path dir tick ".caption.png")))
    (run "magick" "-size" (string-append (number->string map-width) "x"
                                         (number->string band-height))
         (string-append "xc:" caption-background)
         "-fill" caption-foreground "-font" caption-font
         "-pointsize" (number->string (caption-size caption))
         "-gravity" "center" "-annotate" "+0+0" caption path)
    path))

(define (frame! dir claims realms provinces tick)
  ;; Render one finished frame: the map scaled down with its caption band.
  (let* ((bmp (render! dir tick (* 2 map-width) (* 2 map-height)))
         (caption (caption-for claims realms provinces tick))
         (strip (caption-strip! dir tick caption))
         (png (frame-path dir tick ".png")))
    (run "magick" bmp "-filter" "Lanczos"
         "-resize" (string-append (number->string map-width) "x" (number->string map-height))
         strip "-append" png)
    (run "rm" "-f" bmp)
    png))

(define (assemble! dir frames)
  ;; Put every frame on one shared 64-colour palette without dithering, so
  ;; gifsicle can store each tick as a small delta, then write the animation.
  (let* ((palette (string-append dir "/palette.png"))
         (raw (string-append dir "/demo-raw.gif")))
    (run "magick" (first frames)
         (list-ref frames (quotient (length frames) 2))
         (last frames)
         "-append" "-colors" "64" "-dither" "None" "-unique-colors" palette)
    (let ((remapped
           (map (lambda (frame)
                  (let ((path (string-append frame ".remapped.png")))
                    (run "magick" frame "-dither" "None" "-remap" palette path)
                    path))
                frames)))
      (apply run "magick" "-delay" (number->string frame-delay) "-loop" "0"
             (append remapped (list raw))))
    (run "gifsicle" "-O3" raw "-o" gif-path)))

(define (main)
  (define source (read-map-source map-path))
  (define size (car source))
  (define provinces (cdr source))
  (set! map-width (quotient (car size) 10))
  (set! map-height (quotient (cdr size) 10))
  (define dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/kortr-demo-gif-" (number->string (getpid))))
  (run "mkdir" "-p" dir)
  (define log (string-append dir "/demo.log"))
  (run kortr scenario-dir "--ticks" "400"
       "--out" (string-append dir "/probe.bmp")
       "--size" (string-append (number->string map-width) "x" (number->string map-height))
       "--log" log)
  (define parsed (read-log log))
  (define realms (car parsed))
  (define claims (cdr parsed))
  (define final (last-claim-tick claims))
  (define claimed (length (delete-duplicates (map third claims))))
  (unless (= claimed (land-count provinces))
    (error "the rules left land provinces unclaimed" claimed (land-count provinces)))
  (display (string-append "rendering setup and ticks 1 to " (number->string final)
                          " with " (number->string (length realms)) " realms and "
                          (number->string claimed) " land provinces\n"))
  (let ((frames (map (lambda (tick)
                       (when (zero? (modulo tick 10))
                         (display (string-append "  tick " (number->string tick) "\n"))
                         (force-output))
                       (frame! dir claims realms provinces tick))
                     (iota (+ final 1)))))
    (assemble! dir frames)
    (display (string-append "wrote docs/demo.gif: " (number->string (length frames))
                            " frames at " (number->string map-width) "x"
                            (number->string (+ map-height band-height)) "\n"))
    (force-output))
  (let* ((width (inexact->exact (round (* map-width still-scale))))
         (height (inexact->exact (round (* map-height still-scale))))
         (bmp (render! dir final width height)))
    ;; -strip keeps the file byte-identical between runs: ImageMagick would
    ;; otherwise record the creation date in the PNG metadata.
    (run "magick" bmp "-strip" still-path)
    (display (string-append "wrote docs/demo.png: " (number->string width) "x"
                            (number->string height) " at tick "
                            (number->string final) "\n")))
  (run "rm" "-rf" dir))

(main)
