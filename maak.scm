;; kortr
;;
;; SPDX-License-Identifier: MIT
;; Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

;; The tasks a Kortr checkout keeps: the suite, the linter, the formatter and
;; the documentation; the generated Europe demo, its GIF and its still; the
;; interactive window on the example map; and the release ritual every
;; repository of this project shares.
;;
;;   maak window              open the interactive window on examples/demo
;;   maak demo-map            rebuild examples/demo/map.scm from the bundled data
;;   maak check               what CI runs: the map rebuild, fmt, lints, docs, tests
;;   maak gif                 rebuild docs/demo.gif and docs/demo.png
;;   maak release 0.18.0      the whole release: versions, notes, gate, tag, push

(define-module (maak)
  #:declarative? #t
  #:export (default
            build test lint fmt doc check
            demo-map check-map demo gif window
            version version-check sync-version release)
  #:use-module (maak maak)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13))

;; ====== What this repository calls things ======

(define package-name "kortr")

;; The release binary every demo task and the window run.
(define kortr-binary "target/release/kortr")

;; The scenario directory the demo tasks open.
(define demo-directory "examples/demo")

;; The generated files.  `demo-map' writes the first from the bundled GeoJSON;
;; the `gif' task writes the other two from the scenario.
(define demo-map-file "examples/demo/map.scm")
(define demo-gif-file "docs/demo.gif")
(define demo-still-file "docs/demo.png")

;; ====== Cargo ======

(define (release-build)
  "Build the release binary the demo and the window run."
  (run (list "cargo" "build" "--release" "--locked") #:verbose? #t))

(define (build)
  "Build the release binary."
  (release-build))

(define (test)
  "Run the suite: the unit tests and the six integration processes."
  (run (list "cargo" "test" "--locked") #:verbose? #t))

(define (lint)
  "Read the tree with clippy, warnings fatal."
  (run (list "cargo" "clippy" "--all-targets" "--locked" "--" "-D" "warnings")
       #:verbose? #t))

(define (fmt)
  "Format the tree."
  (run (list "cargo" "fmt" "--all") #:verbose? #t))

(define (doc)
  "Build the API docs, warnings fatal."
  (run (list "cargo" "doc" "--no-deps" "--locked")
       #:env '("RUSTDOCFLAGS=-D warnings")
       #:verbose? #t))

;; ====== The Europe demo ======
;;
;; `examples/demo/map.scm` is generated from the bundled GeoJSON by
;; `tools/build_demo_map.scm`; the rebuild is deterministic, so a tree whose map
;; is up to date is left byte for byte the same.  The tasks that read the map
;; build the release binary first, so each one works in a fresh checkout.

(define (demo-map)
  "Rebuild examples/demo/map.scm, and fail when the committed one differs."
  (run (list "guile" "--no-auto-compile" "-s" "tools/build_demo_map.scm")
       #:verbose? #t)
  (unless (run (list "git" "diff" "--quiet" "--" demo-map-file)
               #:allow-failure? #t)
    (task-error "~a is generated and the rebuild changed it"
                #:args (list demo-map-file)
                #:hint "Commit the rebuilt map, or fix the metadata it was built from.")))

(task-metadata! demo-map #:example "maak demo-map")

(define (check-map)
  "Check the demo scenario: gaps, overlaps, neighbours, unreachable provinces."
  (release-build)
  (run (list kortr-binary demo-directory "--check") #:verbose? #t))

(task-metadata! check-map #:example "maak check-map")

(define* (demo #:optional (out "/tmp/kortr-demo.bmp"))
  "Render the demo after two ticks to OUT as a BMP."
  (release-build)
  (run (list kortr-binary demo-directory "--ticks" "2" "--out" out)
       #:verbose? #t))

(task-metadata! demo #:example "maak demo /tmp/europe.bmp")

(define (gif)
  "Regenerate docs/demo.gif and docs/demo.png from the demo scenario."
  (release-build)
  (run (list "guile" "--no-auto-compile" "-s" "tools/build_demo_gif.scm")
       #:verbose? #t)
  (unless (dry-run?)
    (for-each (lambda (file)
                (unless (file-exists? file)
                  (task-error "the gif builder wrote no ~a" #:args (list file)
                              #:hint "Read its output for the frame that failed.")))
              (list demo-gif-file demo-still-file))
    (log-info "wrote ~a and ~a" demo-gif-file demo-still-file)))

(task-metadata! gif #:example "maak gif")

;; ====== The interactive window ======
;;
;; The quickest way to look at the map: build the binary if it is not there and
;; open the window on the example map at setup.  The scenario's own
;; `window.conf' supplies the controls and the theme, and the window reports
;; the keys it answers to as it opens.

(define* (window #:optional (size "1280x720"))
  "Open the interactive window on the example map at SIZE.

Args:
  size  WIDTHxHEIGHT for the window, as the --size option spells it
        (default 1280x720).

The window stays open until it is closed: drag or use the arrow keys or WASD to
pan, scroll or use +/- to zoom, F fits the map, 1-5 or M switch map modes,
Space advances a tick, a click selects a province and shows its name, Tab and
Enter work the on-screen buttons, and Q or Escape closes it."
  (release-build)
  (log-info "kortr window on ~a at ~a -- Q or Escape closes it" demo-directory size)
  (run (list kortr-binary demo-directory "--window" "--ticks" "0" "--size" size)))

(task-metadata! window #:example "maak window 1600x1000")

;; ====== The gate ======
;;
;; Exactly what .github/workflows/ci.yml runs: the map rebuild, formatting,
;; lints, rustdoc with warnings denied, and the suite.

(define (check)
  "The gate a release passes: the map, formatting, lints, docs and the suite."
  (demo-map)
  (run (list "cargo" "fmt" "--all" "--" "--check") #:verbose? #t)
  (lint)
  (doc)
  (test))

;; ====== Releases ======
;;
;; One ritual, the same in every repository that keeps this block:
;;
;;   maak version        the version this checkout would be released as
;;   maak version-check  do the files that name the version name the same one?
;;   maak sync-version   write the version source's version into its copies
;;   maak release [X.Y.Z] [NOTES]
;;                       the whole ritual: the copies, the notes, the gate, the
;;                       commit, the tag, the push, and the release on the forge
;;
;; The version is written by hand once, in the version source.  Every other
;; place that cannot read it carries a copy, found by the words around it
;; rather than by a line number, and only the version itself is ever rewritten,
;; so each file keeps its own wording, quoting and alignment.  A copy whose
;; site cannot be found is reported instead of silently checking nothing.

(define version-source "Cargo.toml")

;; The version in the source itself: the crate's own `version` line, between the
;; two quotes.  Cargo's `rust-version` is the same word with another value, and
;; the reader skips it because a minimum toolchain is not a version.
(define version-source-site
  (list version-source "version = \"" "\""))

;; Every other file that carries the version, as (FILE BEFORE AFTER): the text
;; that comes right before the version and the text that comes right after it.
;; The documentation names the version in prose, so each of those sites is
;; anchored on its own sentence: the historical version numbers the guide and
;; the changelog mention are not copies and are never touched.
(define version-copies
  (list
   (list "Cargo.lock" "name = \"kortr\"\nversion = \"" "\"")
   (list "docs/guide.org" "option the " " release provides")
   (list "docs/guide.org" "# kortr " "\n")
   (list "docs/guide.org" "Prints =kortr " "=")
   (list "docs/guide.org" "No GPU backend is implemented in " " |")
   (list "docs/faq.org" "not implemented in " " yet")
   (list "docs/faq.org" "Not in " ".")
   (list "docs/faq.org" "native backend is built in " ".")
   (list "docs/index.org" "  " "; the other two are contracts")
   (list "docs/rendering.org" "* Status in " "\n")))

;; The file the release notes are kept in and the level its release headings are
;; written at.  Kortr writes its release headings the way its changelog has
;; always written them -- `* 0.17.0 — 2027-01-01', an em dash between the
;; version and the date.
(define changelog-file "NEWS.org")
(define changelog-level "*")
(define em-dash (string (integer->char #x2014)))

;; What has to pass before the release commit is made, as tasks of this file.
(define release-gate '("check" "check-map"))

;; A file that records the version and has to be regenerated rather than
;; written -- the lock file naming the package's own version -- is refreshed by
;; this command once the copies are written.
(define version-refresh '("cargo" "update" "--workspace" "--offline"))

;; The library's own helpers, bound under names of this block's making: a
;; repository is free to name a task `run' or `git', and such a task would
;; otherwise be what this ritual called.
(define release-run (@ (maak maak) run))
(define release-capture (@ (maak maak) capture))
(define release-read (@ (maak maak) read-file))
(define release-write (@ (maak maak) write-file))
(define release-git (@ (maak maak) git))
(define release-git-output (@ (maak maak) git-output))
(define release-git-tags (@ (maak maak) git-tags))
(define release-git-tag (@ (maak maak) git-tag))
(define release-git-describe-tag (@ (maak maak) git-describe-tag))
(define release-git-dirty? (@ (maak maak) git-dirty?))

;; ---- Reading and writing the version --------------------------------------
;;
;; A copy site is the text that comes right before a version and the text that
;; comes right after it, so only a version in exactly that place counts as the
;; copy and the version in the middle is read and written with plain string
;; operations.  Guile's regexp engine reports byte offsets into multibyte
;; strings, and these files are written in a language rather than in ASCII.

(define (release-text file)
  "Return the whole of FILE, or #f when the checkout does not keep it."
  (and file (file-exists? file) (release-read file)))

(define (release-version-shape? text)
  "Whether TEXT is a version: three dot-separated runs of digits."
  (let ((parts (string-split text #\.)))
    (and (= 3 (length parts))
         (every (lambda (part)
                  (and (not (string-null? part))
                       (string-every char-numeric? part)))
                parts))))

(define (release-version-end text start)
  "Return where the version token that starts at START ends, or #f.

A run of digits and dots is only a version when it has the three-part shape,
so a year or a minimum toolchain is not one."
  (let loop ((at start))
    (cond ((and (< at (string-length text))
                (or (char-numeric? (string-ref text at))
                    (char=? (string-ref text at) #\.)))
           (loop (+ at 1)))
          ;; A sentence that ends in a full stop after a version -- "Not in
          ;; 0.17.0." -- reads as one run of digits and dots, so the dots the
          ;; sentence added are given back before the shape is asked.
          (else
           (let trim ((end at))
             (cond ((<= end start) #f)
                   ((char=? (string-ref text (1- end)) #\.) (trim (1- end)))
                   ((release-version-shape? (substring text start end)) end)
                   (else #f)))))))

(define (release-version-of-site text site)
  "Return (START . END) of SITE's version in TEXT, or #f.

SITE is (FILE BEFORE AFTER): the version stands between BEFORE and AFTER."
  (let ((before (cadr site))
        (after (caddr site)))
    (let loop ((from 0))
      (let ((at (string-contains text before from)))
        (if (not at)
            #f
            (let* ((start (+ at (string-length before)))
                   (end (release-version-end text start))
                   (tail (and end (+ end (string-length after)))))
              (if (and tail
                       (<= tail (string-length text))
                       (string=? after (substring text end tail)))
                  (cons start end)
                  (loop (+ at 1)))))))))

(define (release-version-in text site)
  "Return the version SITE's copy in TEXT says, or #f."
  (let ((found (and text (release-version-of-site text site))))
    (and found (substring text (car found) (cdr found)))))

(define (release-rewrite text site version)
  "Return TEXT with SITE's version replaced by VERSION."
  (let ((found (release-version-of-site text site)))
    (if (not found)
        text
        (~ "~a~a~a"
           (substring text 0 (car found))
           version
           (substring text (cdr found))))))

(define (release-version)
  "Return the version this checkout would be released as.

The version source answers, and a repository that keeps none is released as
the newest tag says."
  (let ((said (release-version-in (release-text version-source) version-source-site)))
    (or said
        (let ((tag (release-git-describe-tag)))
          (if (and tag (not (string=? tag "")))
              (let ((bare (if (string-prefix? "v" tag) (substring tag 1) tag)))
                (or (and (release-version-shape? bare) bare)
                    (task-error "release: the newest tag (~a) names no version"
                                #:args (list tag)
                                #:hint "Name the version source, or tag a version.")))
              (task-error "release: this checkout names no version"
                          #:hint "Write one in the version source, or tag one."))))))

(define (release-disagreements version)
  "Return the copies that do not say VERSION, as (FILE . WHAT IT SAYS)."
  (let loop ((sites version-copies) (found '()))
    (if (null? sites)
        (reverse found)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file))
               (said (release-version-in text site)))
          (cond ((not text)
                 (loop (cdr sites)
                       (cons (cons file "is not in the working tree") found)))
                ((not said)
                 (loop (cdr sites)
                       (cons (cons file "has no version this task can find") found)))
                ((string=? said version) (loop (cdr sites) found))
                (else (loop (cdr sites) (cons (cons file said) found))))))))

(define (release-sync! version)
  "Write VERSION into every copy, and return the files that changed."
  (let loop ((sites version-copies) (changed '()))
    (if (null? sites)
        (reverse changed)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file)))
          (if (not text)
              (loop (cdr sites) changed)
              (let ((rewritten (release-rewrite text site version)))
                (if (string=? text rewritten)
                    (loop (cdr sites) changed)
                    (begin
                      (release-write file rewritten)
                      (loop (cdr sites)
                            (if (member file changed)
                                changed
                                (cons file changed)))))))))))

;; ---- The words a release carries ------------------------------------------

(define (release-refresh!)
  "Regenerate the files that record the version rather than carry a copy."
  (unless (null? version-refresh)
    (release-run version-refresh #:verbose? #t)))

(define (release-indent text)
  "Return TEXT as the body of an Org bullet, its later lines indented."
  (let ((lines (string-split (string-trim-both text) #\newline)))
    (string-join
     (cons (car lines) (map (lambda (line) (~ "  ~a" line)) (cdr lines)))
     "\n")))

(define (release-day) (string-trim-both (release-capture "date +%Y-%m-%d")))

;; A release heading is `* 0.17.0 — 2027-01-01': the level this file says its
;; releases are written at, the version, and the date after the em dash.

(define (release-headings text)
  "Return (START . VERSION) for every release heading in TEXT, in file order.

A heading is read rather than matched: each line that starts with the changelog
level is asked for a version token and the em dash after it, which keeps the
reading exact on a file written in more than ASCII."
  (let ((prefix (string-append changelog-level " ")))
    (let loop ((from 0) (found '()))
      (if (>= from (string-length text))
          (reverse found)
          (let* ((newline (string-index text #\newline from))
                 (end (if newline newline (string-length text)))
                 (next (if newline (+ newline 1) (string-length text))))
            (if (and (<= (+ from (string-length prefix)) end)
                     (string=? prefix (substring text from (+ from (string-length prefix)))))
                (let* ((start (+ from (string-length prefix)))
                       (version-end (release-version-end text start))
                       (dash (and version-end (+ version-end 2)))
                       (after (and dash (+ dash 1))))
                  (if (and dash
                           (<= (+ after 4) end)
                           (char=? (string-ref text version-end) #\space)
                           (string=? em-dash
                                     (substring text (+ version-end 1) dash))
                           (char=? (string-ref text dash) #\space))
                      (loop next
                            (cons (cons from (substring text start version-end)) found))
                      (loop next found)))
                (loop next found)))))))

(define (release-changelog-heading text)
  "Return the offset of the first release heading in TEXT, or #f."
  (let ((headings (release-headings text)))
    (and (pair? headings) (caar headings))))

(define (release-entry-for version)
  "Return the changelog entry written for VERSION, trimmed, or #f.

The entry runs from its heading to the next release heading, so it is what the
file already says about that release and nothing else."
  (let ((text (release-text changelog-file)))
    (and text
         (let loop ((rest (release-headings text)))
           (cond ((null? rest) #f)
                 ((string=? (cdar rest) version)
                  (let* ((line-end (string-index text #\newline (caar rest)))
                         (begin (if line-end (+ line-end 1) (string-length text)))
                         (end (if (null? (cdr rest))
                                  (string-length text)
                                  (caadr rest))))
                    (string-trim-both (substring text begin end))))
                 (else (loop (cdr rest))))))))

(define (release-changelog! version notes)
  "Write the entry for VERSION into the changelog, where the releases begin.

An entry that is already there is the author's, written with its own Added,
Changed, Limits and Verified sections, and is left exactly as it is.  Returns
the file when it wrote one, and #f when the file already had the entry."
  (let ((text (release-text changelog-file)))
    (if (not text)
        #f
        (if (release-entry-for version)
            #f
            (let ((heading (release-changelog-heading text)))
              (if (not heading)
                  (task-error "release: ~a has no release heading this task can find"
                              #:args (list changelog-file)
                              #:hint "Write one as (* 0.0.1 — 2026-01-01).")
                  (let ((entry (~ "~a ~a ~a ~a\n\n~a~a Changed\n\n- ~a\n\n"
                                  changelog-level version em-dash (release-day)
                                  changelog-level changelog-level
                                  (release-indent notes))))
                    (release-write changelog-file
                                   (~ "~a~a~a"
                                      (substring text 0 heading)
                                      entry
                                      (substring text heading)))
                    changelog-file)))))))

(define (release-notes-text notes)
  "Return the notes a release carries: NOTES, or a sentence when it is empty."
  (let ((notes (and notes (string-trim-both notes))))
    (cond ((not notes) "A version bump; nothing else changed.")
          ((file-exists? notes) (string-trim-both (release-read notes)))
          (else notes))))

;; ---- The gate, the commit, the tag, the push, the release -----------------

(define (release-gate!)
  "Run every task the release has to pass, in the order they are named."
  (for-each (lambda (task) (release-run (list "maak" task) #:verbose? #t))
            release-gate))

(define (release-commit! version)
  "Commit the release VERSION, and return the message it was committed with."
  (let ((message (~ "chore: Release v~a\n\nWrite ~a into the files that carry the version: the crate, the\nlock file and the pages that name the release."
                    version version)))
    (release-git (list "commit" "--allow-empty" "--all" "-m" message) #:verbose? #t)
    message))

(define (release-tag! version)
  "Tag the release commit, and return the tag."
  (let ((tag (~ "v~a" version)))
    (if (member tag (release-git-tags))
        (task-error "release: ~a is already a tag; bump the version first"
                    #:args (list tag)
                    #:hint "Write the next version into the version source.")
        (begin
          (release-git-tag tag #:message (~ "~a ~a" package-name version))
          tag))))

(define (release-publish! version notes)
  "Push the release, and open it on the forge with the notes from the changelog.

The release body is the changelog entry when the file has one -- the Added,
Changed, Limits and Verified sections a reader wants -- and the sentence the
task was given otherwise."
  (let* ((tag (~ "v~a" version))
         (branch (string-trim-both
                  (release-git-output (list "rev-parse" "--abbrev-ref" "HEAD"))))
         (entry (or (release-entry-for version) notes))
         (notes-file (~ "~a/kortr-~a-notes.md" (tmp-dir) version)))
    (release-write notes-file (~ "~a\n" (string-trim-both entry)))
    (release-git (list "push" "origin" branch) #:verbose? #t)
    (release-git (list "push" "origin" tag) #:verbose? #t)
    (release-run (list "gh" "release" "create" tag
                       "--title" (~ "~a ~a" package-name version)
                       "--notes-file" notes-file)
                 #:verbose? #t)
    (release-run (list "rm" "-f" notes-file))
    (log-info "Released ~a ~a." package-name version)))

;; ---- The tasks ------------------------------------------------------------

(define (version)
  "Print the version this checkout would be released as."
  (log-info "~a ~a" package-name (release-version)))

(define (version-check)
  "Check that every file that names the version names the same one.

This is the reading half of `sync-version': a copy that drifted is a release
that would ship two answers to what it is."
  (let* ((version (release-version))
         (wrong (release-disagreements version)))
    (if (null? wrong)
        (log-info "Every file that names the version says ~a (~a copies)."
                  version (length version-copies))
        (begin
          (for-each (lambda (each)
                      (log-error "~a says ~a" (car each) (cdr each)))
                    wrong)
          (task-error "version-check: ~a copy(s) disagree with ~a"
                      #:args (list (length wrong) version)
                      #:hint "Run `maak sync-version' to write the copies.")))))

(define (sync-version)
  "Write the version source's version into every file that carries a copy."
  (let* ((version (release-version))
         (changed (release-sync! version)))
    (release-refresh!)
    (when (null? changed)
      (log-info "Every copy already says ~a." version))
    (for-each (lambda (file) (log-info "Wrote ~a into ~a." version file))
              changed)))

(define* (release #:optional version notes)
  "Cut a release: the copies, the notes, the gate, the commit, the tag, the push.

With VERSION, the version moves to it first -- written into the version source
-- and without one the version already written is released.  NOTES is what the
release says about itself when the changelog has no entry for the version yet:
a sentence, or the name of a file that holds it.  A changelog entry already
written for the version is the release's notes, on the forge and in the tag.

The worktree has to be clean before this runs, so that the release commit is
the release and not everything a reader had in progress.  A version whose tag
already exists is refused rather than retagged, and a release whose gate fails
is not committed at all."
  (when (release-git-dirty?)
    (task-error "release: the worktree is not clean"
                #:hint "Commit or stash what is in progress, then run it again."))
  (let* ((version (if version
                      (begin
                        (unless (release-version-shape? version)
                          (task-error "release: ~a does not look like a version"
                                      #:args (list version)
                                      #:hint "Name one as X.Y.Z."))
                        (let ((text (release-text version-source)))
                          (unless text
                            (task-error "release: no ~a in the working tree"
                                        #:args (list version-source)))
                          (release-write version-source
                                         (release-rewrite text version-source-site version)))
                        version)
                      (release-version)))
         (tag (~ "v~a" version))
         (notes (release-notes-text notes)))
    (when (member tag (release-git-tags))
      (task-error "release: ~a is already a tag; bump the version first"
                  #:args (list tag)
                  #:hint "Run `maak release X.Y.Z' with the next version."))
    (log-info "Releasing ~a ~a." package-name version)
    (release-sync! version)
    (release-refresh!)
    (release-changelog! version notes)
    (let ((wrong (release-disagreements version)))
      (unless (null? wrong)
        (for-each (lambda (each) (log-error "~a says ~a" (car each) (cdr each)))
                  wrong)
        (task-error "release: the copies do not agree on ~a" #:args (list version))))
    (release-gate!)
    (release-commit! version)
    (release-tag! version)
    (release-publish! version notes)))

;; ====== The menu ======

(define (default)
  "List the tasks this checkout keeps."
  (list-tasks))
