;;; agent-transcript-test.el --- Tests for agent-transcript -*- lexical-binding: t -*-

;;; Commentary:

;; Every log here is invented.  Expected results come from what a reader
;; should see, not from what any earlier reader did.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'agent-transcript)

;;;; Helpers

(defmacro agent-transcript-test--with-file (content &rest body)
  "Bind `file' to a temporary file holding the bytes of CONTENT, and run BODY.
Text outside ASCII is written as UTF-8; unibyte CONTENT as it is."
  (declare (indent 1))
  `(let ((file (make-temp-file "agent-transcript-" nil ".jsonl")))
     (unwind-protect
         (progn (agent-transcript-test--write file ,content) ,@body)
       (delete-file file))))

(defun agent-transcript-test--write (file content &optional append)
  "Write the bytes of CONTENT to FILE, after what it holds when APPEND."
  (let ((coding-system-for-write 'no-conversion))
    (write-region (if (multibyte-string-p content)
                      (encode-coding-string content 'utf-8-unix)
                    content)
                  nil file append 'silent)))

(defun agent-transcript-test--record (text)
  "Return the line of a record holding TEXT."
  (concat (json-encode (list :n text)) "\n"))

(defun agent-transcript-test--read (file &rest keys)
  "Read FILE with KEYS, as `agent-transcript-read' takes them.
The items are the texts of the records."
  (apply #'agent-transcript-read file
         (lambda (entry) (list (plist-get entry :n))) keys))

(defun agent-transcript-test--pages (file bytes)
  "Return the records of FILE read in stretches of BYTES bytes from its end."
  (let ((before nil) (seen nil))
    (while (not (eql before 0))
      (let ((read (agent-transcript-test--read
                   file :bytes bytes :before before)))
        (should (< (plist-get read :before)
                   (or before (plist-get read :size))))
        (setq seen (append (plist-get read :items) seen)
              before (plist-get read :before))))
    seen))

(defun agent-transcript-test--lines (file &optional start)
  "Return the records of FILE from START, as (TEXT START END), and the offset."
  (let* (lines
         (end (agent-transcript-map-lines
               file (lambda (line from to)
                      (push (list (plist-get (agent-transcript-parse-line line)
                                             :n)
                                  from to)
                            lines))
               :start start)))
    (cons end (nreverse lines))))

(defun agent-transcript-test--parts (backend entry)
  "Return the parts of ENTRY of BACKEND, given as a plist for JSON.
Each is a list of its kind and its text, name or content, then whichever
of its source, sender, task and skill name it has."
  (mapcar
   (lambda (part)
     (append (list (plist-get part :kind)
                   (or (plist-get part :text) (plist-get part :content)
                       (plist-get part :name)))
             (delq nil (list (plist-get part :source) (plist-get part :sender)
                             (plist-get part :task)
                             (and (plist-get part :source)
                                  (plist-get part :name))))))
   (agent-transcript-parts
    backend (agent-transcript-parse-line (json-encode entry)))))

(defun agent-transcript-test--claude (content &rest labels)
  "Return the parts of a Claude user record with CONTENT and LABELS."
  (agent-transcript-test--parts
   'claude-code (append (list :type "user" :message (list :content content))
                        labels)))

(defun agent-transcript-test--codex (texts &optional labels)
  "Return the parts of a Codex user message of TEXTS with LABELS."
  (agent-transcript-test--parts
   'codex
   (list :type "response_item"
         :payload (append
                   (list :type "message" :role "user"
                         :content (vconcat
                                   (mapcar (lambda (text)
                                             (list :type "input_text"
                                                   :text text))
                                           texts)))
                   (and labels
                        (list :internal_chat_message_metadata_passthrough
                              (list :content_item_kinds
                                    (vconcat labels))))))))

(defun agent-transcript-test--codex-item (&rest payload)
  "Return the parts of a Codex response item with PAYLOAD."
  (agent-transcript-test--parts
   'codex (list :type "response_item" :payload payload)))

;;;; Parsing

(ert-deftest agent-transcript-test-parse-keeps-false-and-null-apart ()
  "False, null and a missing key are told apart, and arrays are lists."
  (let ((object (agent-transcript-parse-line
                 "{\"a\":false,\"b\":null,\"c\":[1,2],\"d\":true}")))
    (should (eq (plist-get object :a) :false))
    (should (eq (plist-get object :b) :null))
    (should (equal (plist-get object :c) '(1 2)))
    (should (eq (plist-get object :d) t))
    (should-not (plist-get object :e))))

(ert-deftest agent-transcript-test-parse-refuses-what-is-no-object ()
  "Only a whole JSON object parses."
  (dolist (line '("" " " "not json" "7" "[1,2]" "[null]" "[{\"a\":1}]" "null"
                  "{\"a\":1" "{\"a\":1} x" "{}"))
    (should-not (agent-transcript-parse-line line)))
  (should (equal (agent-transcript-parse-line " {\"a\":1}\t\r") '(:a 1))))

;;;; Bounded reading

(ert-deftest agent-transcript-test-read-at-record-boundaries ()
  "A stretch that starts on a record includes it, and one past it does not."
  (let* ((records (mapcar #'agent-transcript-test--record '("a" "b" "c")))
         (size (length (car records))))
    (agent-transcript-test--with-file (apply #'concat records)
      (pcase-dolist (`(,bytes ,items ,before)
                     `((,size ("c") ,(* 2 size))
                       (,(1- size) nil ,(1+ (* 2 size)))
                       (,(1+ size) ("c") ,(* 2 size))
                       (,(* 2 size) ("b" "c") ,size)
                       (,(* 3 size) ("a" "b" "c") 0)
                       (,(* 9 size) ("a" "b" "c") 0)
                       (nil ("a" "b" "c") 0)))
        (let ((read (agent-transcript-test--read file :bytes bytes)))
          (should (equal (plist-get read :items) items))
          (should-not (plist-get read :gap))
          (should (= (plist-get read :before) before))
          (should (= (plist-get read :after) (* 3 size))))))))

(ert-deftest agent-transcript-test-read-back-reads-once-what-fits ()
  "Going back reads each record once, unless it is longer than the stretch.
So it does beside a record that is longer, or still being written."
  (let* ((long (make-string 90 ?x))
         (files `(("ñandú 🙂 uno" "日本語のテキスト" "x" "cuatro é" "fin")
                  ("a" ,long "b" "c") (,long "a" ,long) ("a" "b" ,long)))
         (ends (list "" "{\"n\":" (concat "{\"n\":\"" long))))
    (dolist (texts files)
      (dolist (end ends)
        (let ((content (concat (mapconcat #'agent-transcript-test--record
                                          texts "")
                               end)))
          (agent-transcript-test--with-file content
            (dolist (bytes (number-sequence 1 (1+ (string-bytes content))))
              (should (equal (agent-transcript-test--pages file bytes)
                             (seq-filter
                              (lambda (text)
                                (<= (string-bytes
                                     (agent-transcript-test--record text))
                                    bytes))
                              texts))))))))))

(ert-deftest agent-transcript-test-read-forward ()
  "AFTER gives what was added, and `:gap' says when some was passed over."
  (let ((old (agent-transcript-test--record "old"))
        (new (agent-transcript-test--record "new")))
    (agent-transcript-test--with-file old
      (let ((after (plist-get (agent-transcript-test--read file) :after)))
        (should (= after (length old)))
        (let ((read (agent-transcript-test--read file :bytes 999 :after after)))
          (should-not (plist-get read :items))
          (should-not (plist-get read :gap))
          (should (= (plist-get read :after) after)))
        (agent-transcript-test--write file (concat new "{\"n\":") t)
        (let ((read (agent-transcript-test--read file :bytes 999 :after after)))
          (should (equal (plist-get read :items) '("new")))
          (should-not (plist-get read :gap))
          (should (= (plist-get read :after) (+ after (length new)))))
        (let ((read (agent-transcript-test--read
                     file :bytes (+ 5 (length new)) :after 0)))
          (should (equal (plist-get read :items) '("new")))
          (should (plist-get read :gap))
          (should (= (plist-get read :before) (length old))))))))

(ert-deftest agent-transcript-test-read-as-it-grows ()
  "Read on from each `:after', a growing file gives each record once."
  (let ((content (encode-coding-string
                  (mapconcat #'agent-transcript-test--record
                             '("ñ" "two" "日本" "four") "")
                  'utf-8-unix)))
    (dolist (piece '(1 2 5 13 40))
      (agent-transcript-test--with-file ""
        (let ((after 0) (seen nil) (written 0))
          (while (< written (length content))
            (let ((next (min (+ written piece) (length content))))
              (agent-transcript-test--write
               file (substring content written next) t)
              (setq written next))
            (let ((read (agent-transcript-test--read file :after after)))
              (should-not (plist-get read :gap))
              (setq seen (append seen (plist-get read :items))
                    after (plist-get read :after))))
          (should (equal seen '("ñ" "two" "日本" "four")))
          (should (= after (length content))))))))

(ert-deftest agent-transcript-test-read-amid-a-record ()
  "With no newline in the stretch, nothing in it has been read."
  (agent-transcript-test--with-file
      (concat (agent-transcript-test--record "a") "{\"n\":\"" (make-string 50 ?x))
    (let* ((size (file-attribute-size (file-attributes file)))
           (read (agent-transcript-test--read file :bytes 20)))
      (should-not (plist-get read :items))
      (should (= (plist-get read :before) (- size 20)))
      (should (= (plist-get read :after) (- size 20))))))

(ert-deftest agent-transcript-test-read-nothing ()
  "Asked for no bytes, it opens no file, but gives its size and time."
  (agent-transcript-test--with-file (agent-transcript-test--record "a")
    (set-file-times file (seconds-to-time 1700000000))
    (cl-letf (((symbol-function 'insert-file-contents-literally)
               (lambda (&rest _) (error "Read the file"))))
      (let ((read (agent-transcript-test--read file :bytes 0)))
        (should-not (plist-get read :items))
        (should (= (plist-get read :modified) 1700000000))
        (should (= (plist-get read :size)
                   (length (agent-transcript-test--record "a"))))
        (should (= (plist-get read :before) (plist-get read :size)))))))

(ert-deftest agent-transcript-test-read-empty-file ()
  "An empty file has no items and starts and ends at 0."
  (agent-transcript-test--with-file ""
    (let ((read (agent-transcript-test--read file :bytes 10)))
      (should-not (plist-get read :items))
      (should (equal (list (plist-get read :before) (plist-get read :after)
                           (plist-get read :size))
                     '(0 0 0))))))

(ert-deftest agent-transcript-test-read-is-bounded ()
  "A long file costs one read of the stretch and the byte before it."
  (agent-transcript-test--with-file
      (mapconcat #'agent-transcript-test--record (make-list 5000 "some text") "")
    (let ((reads nil)
          (original (symbol-function 'insert-file-contents-literally)))
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (filename &optional visit beg end replace)
                   (push (- end beg) reads)
                   (funcall original filename visit beg end replace))))
        (agent-transcript-test--read file :bytes 1000))
      (should (equal reads '(1001))))))

(ert-deftest agent-transcript-test-read-follows-symlink ()
  "A linked file is measured and read through its target."
  (agent-transcript-test--with-file (agent-transcript-test--record "a")
    (let ((link (concat file ".link")))
      (unwind-protect
          (progn (make-symbolic-link file link)
                 (let ((read (agent-transcript-test--read link :bytes 99)))
                   (should (equal (plist-get read :items) '("a")))
                   (should (= (plist-get read :size)
                              (file-attribute-size (file-attributes file))))))
        (delete-file link)))))

(ert-deftest agent-transcript-test-read-survives-bad-lines ()
  "Lines that are no JSON, no UTF-8 or that FUNCTION fails on are skipped."
  (agent-transcript-test--with-file
      (concat "not json\n\n[1]\n{\"n\":\"\xff\"}\n{\"n\":\"fail\"}\n{\"n\":\"ok\"}\n")
    (with-current-buffer (messages-buffer)
      (let ((inhibit-read-only t)) (erase-buffer)))
    (should (equal (plist-get (agent-transcript-read
                               file (lambda (entry)
                                      (if (equal (plist-get entry :n) "fail")
                                          (error "Invented failure")
                                        (list (plist-get entry :n)))))
                              :items)
                   '("ok")))
    (with-current-buffer (messages-buffer)
      (should (string-search "Invented failure" (buffer-string))))))

(ert-deftest agent-transcript-test-read-keeps-the-order-of-items ()
  "A record can give several items, or none."
  (agent-transcript-test--with-file
      (mapconcat #'agent-transcript-test--record '("ab" "" "cde") "")
    (should (equal (plist-get (agent-transcript-read
                               file (lambda (entry)
                                      (string-to-list (plist-get entry :n))))
                              :items)
                   '(?a ?b ?c ?d ?e)))))

(ert-deftest agent-transcript-test-read-missing-file ()
  "A file that is not there is the error it is anywhere else."
  (should-error (agent-transcript-read "/nowhere/log.jsonl" #'list)
                :type 'file-missing)
  (should-error (agent-transcript-map-lines "/nowhere/log.jsonl" #'ignore)
                :type 'file-missing))

(ert-deftest agent-transcript-test-functions-run-in-the-caller-s-buffer ()
  "What the functions do to buffers changes nothing in what is read."
  (agent-transcript-test--with-file
      (mapconcat #'agent-transcript-test--record '("a" "b" "c") "")
    (dolist (act (list #'ignore #'erase-buffer
                       (lambda () (goto-char (point-max)) (insert "x\ny"))
                       (lambda () (set-buffer (messages-buffer)))))
      (with-temp-buffer
        (insert "kept\nhere")
        (let* ((buffer (current-buffer)) (seen nil) (asked 0)
               (note (lambda (entry)
                       (should (eq (current-buffer) buffer))
                       (push (plist-get entry :n) seen)
                       (funcall act)
                       (list (plist-get entry :n)))))
          (should (equal (plist-get (agent-transcript-read file note) :items)
                         '("a" "b" "c")))
          (should (equal seen '("c" "b" "a")))
          (agent-transcript-map-lines
           file (lambda (line &rest _)
                  (funcall note (agent-transcript-parse-line line)))
           :continue-p (lambda ()
                         (should (eq (current-buffer) buffer))
                         (funcall act)
                         (cl-incf asked)))
          (should (equal seen '("c" "b" "a" "c" "b" "a")))
          (should (>= asked 3))
          (should (eq (current-buffer) buffer)))))))

(ert-deftest agent-transcript-test-read-takes-whole-lines-only ()
  "A line counts when all of it is one object, as `parse-line' has it."
  (let ((lines '("{\"n\":1}" " {\"n\":2}\t \r" "{\"n\":3} x" "{\"n\":4}{\"n\":5}"
                 "{\"n\":" "6}" "" " " "{\"n\":7," "\"n\":8}" "[{\"n\":9}]" "{}"
                 "{\"n\":\"\xe9\"}" "{\"n\":\"a\u2028b\"}" "{\"n\":10}")))
    (agent-transcript-test--with-file (concat (string-join lines "\n") "\n")
      (should (equal (plist-get (agent-transcript-test--read file) :items)
                     '(1 2 "a\u2028b" 10)))
      (should (equal (plist-get (agent-transcript-test--read file) :items)
                     (delq nil (mapcar (lambda (line)
                                         (plist-get (agent-transcript-parse-line
                                                     line)
                                                    :n))
                                       lines)))))))

;;;; Walking a whole file

(ert-deftest agent-transcript-test-map-lines-gives-offsets ()
  "Each line comes with where it starts and where the next one does."
  (let* ((a (agent-transcript-test--record "ñ"))
         (b (agent-transcript-test--record "b"))
         (one (string-bytes a))
         (two (+ one 1 (string-bytes b))))
    (agent-transcript-test--with-file (concat a "\n" b)
      (should (equal (agent-transcript-test--lines file)
                     `(,two ("ñ" 0 ,one) ("b" ,(1+ one) ,two))))
      (should (equal (agent-transcript-test--lines file one)
                     `(,two ("b" ,(1+ one) ,two))))
      (should (equal (agent-transcript-test--lines file two) (list two))))))

(ert-deftest agent-transcript-test-map-lines-last-line ()
  "A last line with no newline counts once it is whole, and only once."
  (let* ((a (agent-transcript-test--record "a"))
         (b (string-trim-right (agent-transcript-test--record "b")))
         (half (substring b 0 4))
         (end (+ (length a) (length b))))
    (agent-transcript-test--with-file (concat a half)
      (should (equal (agent-transcript-test--lines file)
                     `(,(length a) ("a" 0 ,(length a)))))
      (agent-transcript-test--write file (substring b 4) t)
      (should (equal (agent-transcript-test--lines file (length a))
                     `(,end ("b" ,(length a) ,end))))
      (agent-transcript-test--write file "\n" t)
      (should (equal (agent-transcript-test--lines file end)
                     (list (1+ end)))))))

(ert-deftest agent-transcript-test-map-lines-across-pieces ()
  "Records spanning several pieces, and characters cut by one, stay whole."
  (let ((agent-transcript--chunk-size 7)
        (texts (list "é" (make-string 40 ?日) "🙂🙂🙂" "end")))
    (agent-transcript-test--with-file
        (mapconcat #'agent-transcript-test--record texts "")
      (dolist (size '(1 2 3 4 5 7 11 64))
        (let ((agent-transcript--chunk-size size))
          (should (equal (mapcar #'car (cdr (agent-transcript-test--lines file)))
                         texts)))))))

(ert-deftest agent-transcript-test-map-lines-stops ()
  "It stops before the next line, and says where to go on from."
  (let ((record (length (agent-transcript-test--record "a"))))
    (agent-transcript-test--with-file
        (mapconcat #'agent-transcript-test--record '("a" "b" "c") "")
      (let* ((seen 0)
             (end (agent-transcript-map-lines
                   file (lambda (&rest _) (cl-incf seen))
                   :continue-p (lambda () (< seen 2)))))
        (should (= seen 2))
        (should (= end (* 2 record)))
        (should (equal (mapcar #'car (cdr (agent-transcript-test--lines file end)))
                       '("c")))))))

(ert-deftest agent-transcript-test-map-lines-lets-errors-out ()
  "An error in FUNCTION ends the walk."
  (agent-transcript-test--with-file (agent-transcript-test--record "a")
    (should-error (agent-transcript-map-lines
                   file (lambda (&rest _) (error "Invented failure"))))))

(ert-deftest agent-transcript-test-map-lines-past-the-end ()
  "From past the end there is nothing, and the offset stays."
  (agent-transcript-test--with-file (agent-transcript-test--record "a")
    (should (equal (agent-transcript-test--lines file 999) '(999)))))

;;;; Claude Code

(ert-deftest agent-transcript-test-claude-labels-decide ()
  "What the record says it is wins over what its text looks like."
  (should (equal (agent-transcript-test--claude
                  "<system-reminder>quoted</system-reminder>"
                  :origin '(:kind "human"))
                 '((prompt "<system-reminder>quoted</system-reminder>"))))
  (should (equal (agent-transcript-test--claude
                  "mine" :isMeta t :origin '(:kind "human"))
                 '((prompt "mine"))))
  (should (equal (agent-transcript-test--claude "plain" :isMeta t)
                 '((inserted "plain" "Claude Code"))))
  (should (equal (agent-transcript-test--claude "plain" :isCompactSummary t)
                 '((inserted "plain" "compaction summary"))))
  (dolist (kind '("auto-continuation" "task-notification"))
    (should (equal (agent-transcript-test--claude
                    "go on" :origin (list :kind kind))
                   '((inserted "go on" "Claude Code")))))
  (should (equal (agent-transcript-test--claude
                  "<system-reminder>x</system-reminder>"
                  :isMeta t :origin '(:kind "unclassified"))
                 '((inserted "<system-reminder>x</system-reminder>"
                             "reminder"))))
  (dolist (kind '("unclassified" "something new"))
    (should (equal (agent-transcript-test--claude
                    "new" :origin (list :kind kind))
                   '((prompt "new"))))))

(ert-deftest agent-transcript-test-claude-peers ()
  "Text from another session or agent names its sender as best it can."
  (should (equal (agent-transcript-test--claude
                  "hi" :isMeta t :origin '(:kind "peer" :name "bob" :from "x"))
                 '((peer "hi" "bob"))))
  (should (equal (agent-transcript-test--claude
                  "hi" :origin '(:kind "peer" :from "x"))
                 '((peer "hi" "x"))))
  (should (equal (agent-transcript-test--claude "hi" :origin '(:kind "peer"))
                 '((peer "hi"))))
  (should (equal (agent-transcript-test--claude
                  "go on" :isMeta t :origin '(:kind "coordinator"))
                 '((peer "go on" "coordinator"))))
  (let ((late (concat "<agent-message " (make-string 1000 ?x) " from=\"ann\">")))
    (should (equal (agent-transcript-test--claude late)
                   `((peer ,late))))))

(ert-deftest agent-transcript-test-claude-false-and-null-labels-are-none ()
  "A flag that is false or null marks nothing."
  (dolist (value (list json-false nil))
    (let ((json-null nil))
      (should (equal (agent-transcript-test--claude
                      "typed" :isMeta value :isCompactSummary value
                      :isSidechain value :origin value)
                     '((prompt "typed")))))))

(ert-deftest agent-transcript-test-claude-unlabelled-text ()
  "With no label, only a closed list of openings is not a prompt."
  (pcase-dolist
      (`(,text . ,part)
       '(("<system-reminder>x</system-reminder>" inserted "reminder")
         ("\n <task-notification>x" inserted "notification")
         ("[SYSTEM NOTIFICATION - x" inserted "notification")
         ("<local-command-stdout>x" inserted "command output")
         ("<local-command-stderr>x" inserted "command output")
         ("<local-command-caveat>x" inserted "reminder")
         ("<user-prompt-submit-hook>x" inserted "hook")
         ("Stop hook feedback:\nx" inserted "hook")
         ("Base directory for this skill: /x/tidy\n\n# Tidy"
          inserted "skill" "tidy")
         ("This session is being continued from a previous conversation that"
          inserted "compaction summary")
         ("Another Claude session sent a message:\n<agent-message from=\"ann\">x"
          peer "ann")
         ("<teammate-message teammate_id=\"lead\" color=\"red\">x" peer "lead")
         ("<cross-session-message from=\"bo\">x" peer "bo")
         ("<agent-message id=\"1\" from=\"ann\">x" peer "ann")
         ("<unfamiliar-tag>typed</unfamiliar-tag>" prompt)
         ("<System-Reminder>typed" prompt)
         ("<div> typed" prompt)
         ("I saw <system-reminder> in a log" prompt)))
    (dolist (case-fold-search '(t nil))
      (should (equal (agent-transcript-test--claude text)
                     `((,(car part) ,text ,@(cdr part))))))))

(ert-deftest agent-transcript-test-claude-skill ()
  "A skill's text is named for the skill."
  (let ((text "Base directory for this skill: /x/skills/tidy-up\n\n# Tidy"))
    (should (equal (agent-transcript-test--claude
                    (vector (list :type "text" :text text)) :isMeta t)
                   `((inserted ,text "skill" "tidy-up"))))))

(ert-deftest agent-transcript-test-claude-command ()
  "A slash command is given as typed, whoever wrote the record."
  (dolist (labels '(nil (:origin (:kind "human"))))
    (should (equal (apply #'agent-transcript-test--claude
                          (concat "<command-message>fix</command-message>\n"
                                  "<command-name>/fix</command-name>\n"
                                  "<command-args>the bug</command-args>")
                          labels)
                   '((command "/fix the bug"))))
    (dolist (typed '("Why <command-name>/fix</command-name>?"
                     "I ran <command-name>/fix</command-name>"
                     "<command-name>/fix</command-name> does nothing"))
      (should (equal (apply #'agent-transcript-test--claude typed labels)
                     `((prompt ,typed))))))
  (should (equal (agent-transcript-test--claude
                  (concat "<command-name>/clear</command-name>\n"
                          "<command-args></command-args>"))
                 '((command "/clear")))))

(ert-deftest agent-transcript-test-claude-local-command ()
  "A command that Claude Code carried out can be in a system record."
  (cl-flet ((local (content &optional subtype)
              (agent-transcript-test--parts
               'claude-code (list :type "system" :content content
                                  :subtype (or subtype "local_command")
                                  :isMeta json-false))))
    (should (equal (local (concat "<command-name>/login</command-name>\n"
                                  "<command-message>login</command-message>\n"
                                  "<command-args></command-args>"))
                   '((command "/login"))))
    (should (equal (local "<local-command-stdout>Done</local-command-stdout>")
                   '((inserted "<local-command-stdout>Done</local-command-stdout>"
                               "command output"))))
    (should-not (local "anything else"))
    (should-not (local "<command-name>/x</command-name>" "informational"))))

(ert-deftest agent-transcript-test-claude-shell ()
  "A \"!\" command and what it printed are told apart."
  (should (equal (agent-transcript-test--claude "<bash-input>ls</bash-input>")
                 '((shell "ls"))))
  (should (equal (agent-transcript-test--claude
                  (concat "<bash-stdout>a\n</bash-stdout>"
                          "<bash-stderr>b</bash-stderr>"))
                 '((shell-output "a\nb"))))
  (let ((typed "<bash-input>ls</bash-input> is what I ran"))
    (should (equal (agent-transcript-test--claude typed) `((prompt ,typed))))))

(ert-deftest agent-transcript-test-claude-shell-output-as-printed ()
  "The entities in what a \"!\" command printed are undone, once."
  (pcase-dolist (`(,written . ,printed)
                 '(("a &lt;b&gt; &amp;&amp; c" . "a <b> && c")
                   ("&amp;lt; &quot;" . "&lt; &quot;")
                   ("<persisted-output>a &amp;amp;</persisted-output>"
                    . "<persisted-output>a &amp;amp;</persisted-output>")))
    (should (equal (agent-transcript-test--claude
                    (concat "<bash-stdout>" written "</bash-stdout>"
                            "<bash-stderr></bash-stderr>"))
                   `((shell-output ,printed))))))

(ert-deftest agent-transcript-test-claude-queued ()
  "A prompt queued mid-turn is classified by the attachment's own labels."
  (cl-flet ((queued (mode prompt &rest labels)
              (agent-transcript-test--parts
               'claude-code
               (list :type "attachment"
                     :attachment
                     (append (list :type "queued_command" :prompt prompt)
                             (and mode (list :commandMode mode))
                             labels)))))
    (should (equal (queued "prompt" "typed") '((prompt "typed"))))
    (should (equal (queued "prompt" [(:type "text" :text "typed")
                                     (:type "image")])
                   '((prompt "typed") (prompt "[image]"))))
    (should (equal (queued "prompt" "x" :isMeta t
                           :origin '(:kind "peer" :from "ann"))
                   '((peer "x" "ann"))))
    (should (equal (queued "prompt" "x" :origin '(:kind "auto-continuation"))
                   '((inserted "x" "Claude Code"))))
    (should (equal (queued "task-notification" "done")
                   '((inserted "done" "notification"))))
    (should-not (queued "unknown mode" "x"))
    (should-not (agent-transcript-test--parts
                 'claude-code '(:type "attachment"
                                :attachment (:type "file" :commandMode "prompt"
                                             :prompt "x"))))))

(ert-deftest agent-transcript-test-claude-queued-for-a-subagent ()
  "With no mode, the meta flag is on all of them and says nothing."
  (pcase-dolist (`(,origin ,prompt . ,parts)
                 '(((:kind "peer" :from "ann") "x" (peer "x" "ann"))
                   ((:kind "coordinator") "x" (peer "x" "coordinator"))
                   ((:kind "human") "x" (prompt "x"))
                   ((:kind "unclassified") "x" (prompt "x"))
                   (nil "x" (prompt "x"))
                   ((:kind "task-notification") "x"
                    (inserted "x" "Claude Code"))
                   ((:kind "unclassified") "<system-reminder>x"
                    (inserted "<system-reminder>x" "reminder"))
                   ((:kind "unclassified") [(:type "image")]
                    (prompt "[image]"))))
    (should (equal (agent-transcript-test--parts
                    'claude-code
                    (list :type "attachment"
                          :attachment
                          (append (list :type "queued_command" :isMeta t
                                        :prompt prompt)
                                  (and origin (list :origin origin)))))
                   parts))))

(ert-deftest agent-transcript-test-claude-blocks ()
  "Images, tool results and the model's blocks each have their kind."
  (should (equal (agent-transcript-test--claude
                  [(:type "text" :text "see") (:type "image")
                   (:type "text" :text " ") (:type "other" :text "x")])
                 '((prompt "see") (prompt "[image]"))))
  (should (equal (agent-transcript-test--claude
                  [(:type "tool_result" :content "out")])
                 '((tool-result "out"))))
  (should (equal (agent-transcript-test--claude
                  [(:type "tool_result"
                    :content [(:type "text" :text "out")])])
                 '((tool-result ((:type "text" :text "out"))))))
  (should (equal (agent-transcript-test--parts
                  'claude-code
                  '(:type "assistant"
                    :message (:content [(:type "thinking" :thinking "hm")
                                        (:type "thinking" :thinking "")
                                        (:type "text" :text "Done.")
                                        (:type "text" :text "")
                                        (:type "tool_use" :name "Bash"
                                         :input (:command "ls"))])))
                 '((thinking "hm") (thinking "") (reply "Done.")
                   (tool-call "Bash"))))
  (should (equal (agent-transcript-test--parts
                  'claude-code '(:type "assistant" :isMeta t
                                 :message (:content [(:type "text" :text "x")])))
                 '((inserted "x" "Claude Code")))))

(ert-deftest agent-transcript-test-claude-image-of-another ()
  "An image follows the labels of its record, as text does."
  (pcase-dolist (`(,part . ,labels)
                 '(((prompt "[image]"))
                   ((prompt "[image]") :origin (:kind "human"))
                   ((inserted "[image]" "image") :isMeta t)
                   ((peer "[image]" "ann") :origin (:kind "peer" :name "ann"))))
    (should (equal (apply #'agent-transcript-test--claude
                          [(:type "image")] labels)
                   (list part)))))

(ert-deftest agent-transcript-test-claude-tool-input ()
  "A tool call's input is the plist that was recorded, or nil."
  (cl-flet ((call (name input)
              (let ((part (car (agent-transcript-parts
                                'claude-code
                                (agent-transcript-parse-line
                                 (json-encode
                                  (list :type "assistant"
                                        :message
                                        (list :content
                                              (vector
                                               (list :type "tool_use" :name name
                                                     :input input))))))))))
                (list (plist-get part :name) (plist-get part :input)))))
    (should (equal (call "Edit" '(:path "/x" :lines [1 2]))
                   '("Edit" (:path "/x" :lines (1 2)))))
    (should (equal (call "Edit" "odd") '("Edit" nil)))
    (should (equal (call 7 nil) '("unknown" nil)))))

(ert-deftest agent-transcript-test-claude-odd-shapes ()
  "Records of an unexpected shape hold nothing."
  (dolist (entry '((:type "user" :message "text")
                   (:type "user" :message (:content 7))
                   (:type "user" :message (:content [7 nil]))
                   (:type "user")
                   (:type "system" :content "text")
                   (:type "summary" :summary "text")
                   (:other 1)))
    (should-not (agent-transcript-test--parts 'claude-code entry))))

(ert-deftest agent-transcript-test-claude-sidechain-and-time ()
  "The subagent flag and the time are on the part, not its kind."
  (pcase-dolist (`(,flag . ,sidechain) '((t . t) (:false) (nil)))
    (let ((part (car (agent-transcript-parts
                      'claude-code
                      `(:type "user" :isSidechain ,flag :timestamp "T"
                        :message (:content "task"))))))
      (should (eq (plist-get part :kind) 'prompt))
      (should (eq (plist-get part :sidechain) sidechain))
      (should (equal (plist-get part :time) "T")))))

;;;; Codex

(ert-deftest agent-transcript-test-codex-labels-decide-part-by-part ()
  "One message can hold both inserted and submitted parts."
  (should (equal (agent-transcript-test--codex
                  '("context" "<environment_context>mine</environment_context>"
                    "more")
                  '("environments.environment_context" "user.text" "user.text"))
                 '((inserted "context" "environment")
                   (prompt "<environment_context>mine</environment_context>")
                   (prompt "more"))))
  (pcase-dolist (`(,label . ,part)
                 '(("user.text" prompt "# AGENTS.md instructions")
                   ("agents_md.instructions" inserted "x"
                    "project instructions")
                   ("environments.environment_context" inserted "x"
                    "environment")
                   ("skills.selected_skill_instructions" inserted
                    "<name>tidy</name>" "skill" "tidy")
                   ("generic.turn_aborted" inserted "x" "notice")
                   ("images.preparation_error" inserted "x" "notice")
                   ("new.kind" prompt "x")
                   ("new.kind" inserted "<skill>x</skill>" "skill")))
    (should (equal (agent-transcript-test--codex (list (nth 1 part))
                                                 (list label))
                   (list part)))))

(ert-deftest agent-transcript-test-codex-misaligned-labels-are-none ()
  "Labels that do not match the parts one to one are ignored."
  (dolist (labels '(("user.text") ("user.text" "user.text" "user.text")))
    (should (equal (agent-transcript-test--codex
                    '("<turn_aborted>x</turn_aborted>" "typed") labels)
                   '((inserted "<turn_aborted>x</turn_aborted>" "notice")
                     (prompt "typed")))))
  (dolist (content '("typed" [(:type "input_text" :text "typed") 7]))
    (should (equal (agent-transcript-test--codex-item
                    :type "message" :role "user" :content content
                    :internal_chat_message_metadata_passthrough
                    '(:content_item_kinds
                      ["generic.turn_aborted" "generic.turn_aborted"]))
                   '((prompt "typed")))))
  (dolist (labels '("user.text" 7 [] [7] (:a 1)))
    (should (equal (agent-transcript-test--codex-item
                    :type "message" :role "user"
                    :content [(:type "input_text" :text "typed")]
                    :internal_chat_message_metadata_passthrough
                    (list :content_item_kinds labels))
                   '((prompt "typed"))))))

(ert-deftest agent-transcript-test-codex-unlabelled-text ()
  "With no label, only known elements, whole, are not a prompt."
  (pcase-dolist
      (`(,text . ,part)
       '(("# AGENTS.md instructions for /x" inserted "project instructions")
         ("<user_instructions>x</user_instructions>"
          inserted "project instructions")
         ("<INSTRUCTIONS>x</INSTRUCTIONS>" inserted "project instructions")
         ("<environment_context>\n<cwd>/x</cwd>\n</environment_context>\n"
          inserted "environment")
         ("<skill>\n<name>tidy</name>\nx</skill>" inserted "skill" "tidy")
         ("<skill>x</skill>" inserted "skill")
         ("<subagent_notification>x</subagent_notification>"
          inserted "notification")
         ("<hook_prompt id=\"1\">x</hook_prompt>" inserted "hook")
         ("<turn_aborted>x</turn_aborted>" inserted "notice")
         ("image content omitted because it could not be processed"
          inserted "notice")
         ("<permissions instructions>x</permissions instructions>"
          inserted "Codex")
         ("<recommended_plugins>x</recommended_plugins>" inserted "Codex")
         ("<collaboration_mode>x</collaboration_mode>" inserted "Codex")
         ("<codex_internal_context source=\"x\">x</codex_internal_context>"
          inserted "Codex")
         ("<goal_context>x</goal_context>" inserted "Codex")
         ("<unknown_tag>typed</unknown_tag>" prompt)
         ("<instructions>typed</instructions>" prompt)
         ("<skill> is a word I typed" prompt)
         ("<skills>typed</skill>" prompt)
         ("<turn_aborted>x</turn_aborted> is what I saw" prompt)
         ("# AGENTS.md says no" prompt)
         ("plain" prompt)))
    (dolist (case-fold-search '(t nil))
      (should (equal (agent-transcript-test--codex (list text))
                     `((,(car part) ,text ,@(cdr part))))))))

(ert-deftest agent-transcript-test-codex-image ()
  "An image is one part, without the tags Codex puts around it."
  (cl-flet* ((text (text) (list :type "input_text" :text text))
             (parts (&rest blocks)
               (agent-transcript-test--codex-item
                :type "message" :role "user" :content (vconcat blocks)
                :internal_chat_message_metadata_passthrough
                (list :content_item_kinds
                      (make-vector (length blocks) "user.text")))))
    (let ((image (list :type "input_image" :image_url "data:")))
      (dolist (open '("<image>" "<image name=[Image #1]>"
                      "<image name=[Image #1] path=\"/x/a > b.png\">"))
        (should (equal (parts (text open) image (text "</image>") (text "see"))
                       '((prompt "[image]") (prompt "see"))))
        (should (equal (parts (text "</image>") (text "see") (text open))
                       `((prompt "</image>") (prompt "see") (prompt ,open)))))
      (dolist (typed '("<image> of a cat" "<image name=[1] of a cat"
                       "<image name=[1]>\nand <b>"
                       "<images>"))
        (should (equal (parts (text typed) image)
                       `((prompt ,typed) (prompt "[image]"))))))))

(ert-deftest agent-transcript-test-codex-lost-image ()
  "The tags around an image that Codex could not read are not typed either."
  (let ((lost "image content omitted because it could not be processed"))
    (dolist (labels '(nil ("user.text" "images.preparation_error" "user.text"
                           "user.text")))
      (should (equal (agent-transcript-test--codex
                      (list "<image name=[Image #1]>" lost "</image>" "see")
                      labels)
                     `((inserted ,lost "notice") (prompt "see")))))))

(ert-deftest agent-transcript-test-codex-shell ()
  "A command the user ran is split from what it printed."
  (pcase-dolist
      (`(,text . ,parts)
       '(("<command>\nls -l\n</command>\n<result>\nExit code: 0\n</result>"
          (shell "ls -l") (shell-output "Exit code: 0"))
         ("<command>\ncat x\n</command>\n<result>\n<result>a</result>\nb\n</result>"
          (shell "cat x") (shell-output "<result>a</result>\nb"))
         ("<command>\necho '<result>'\n</command>\n<result>\n\n</result>"
          (shell "echo '<result>'") (shell-output ""))
         ("<command>ls</command>" (shell "ls"))))
    (let ((whole (concat "<user_shell_command>\n" text
                         "\n</user_shell_command>")))
      (dolist (labels '(nil ("shell.user_command")))
        (should (equal (agent-transcript-test--codex (list whole) labels)
                       parts)))))
  (should (equal (agent-transcript-test--codex '("ls") '("shell.user_command"))
                 '((shell "ls")))))

(ert-deftest agent-transcript-test-codex-agent-messages ()
  "A task from another agent is a peer's; the event that echoes a reply is not."
  (cl-flet ((message (text &rest blocks)
              (agent-transcript-test--codex-item
               :type "agent_message" :author "/root" :recipient "/root/a"
               :content (vconcat (list (list :type "input_text" :text text))
                                 blocks))))
    (should (equal (message (concat "Message Type: NEW_TASK\n"
                                    "Task name: /root/a\nSender: /root\n"
                                    "Payload:\n")
                            '(:type "encrypted_content" :text "SECRET"
                              :encrypted_content "SECRET"))
                   '((peer "" "/root" "/root/a"))))
    (should (equal (message "Message Type: ANSWER\nPayload:\nTask name: none\nOK")
                   '((peer "Task name: none\nOK" "/root"))))
    (should (equal (message "I saw this.\nPayload:\nabc")
                   '((peer "I saw this.\nPayload:\nabc" "/root")))))
  (should-not (agent-transcript-test--parts
               'codex '(:type "event_msg"
                        :payload (:type "agent_message" :message "Done.")))))

(ert-deftest agent-transcript-test-codex-items ()
  "Replies, reasoning, tool calls and results each have their kind."
  (should (equal (agent-transcript-test--codex-item
                  :type "message" :role "assistant"
                  :content [(:type "output_text" :text "Done.")])
                 '((reply "Done."))))
  (should-not (agent-transcript-test--codex-item
               :type "message" :role "developer"
               :content [(:type "input_text" :text "rules")]))
  (should (equal (agent-transcript-test--codex-item
                  :type "reasoning" :summary [(:type "summary_text" :text "hm")])
                 '((thinking "hm"))))
  (should (equal (agent-transcript-test--codex-item
                  :type "function_call_output" :output "out")
                 '((tool-result "out"))))
  (should (equal (mapcar (lambda (payload)
                           (apply #'agent-transcript-test--codex-item payload))
                         '((:type "function_call" :name "exec" :arguments "{}")
                           (:type "custom_tool_call" :name "patch" :input "x")
                           (:type "local_shell_call")
                           (:type "web_search_call" :action (:query "q"))
                           (:type "a_new_call" :name "x")))
                 '(((tool-call "exec")) ((tool-call "patch"))
                   ((tool-call "shell")) ((tool-call "WebSearch")) nil))))

(ert-deftest agent-transcript-test-codex-tool-input ()
  "A tool call's input is a plist, whatever form Codex gave it."
  (cl-flet ((input (&rest payload)
              (plist-get (car (agent-transcript-parts
                               'codex (list :type "response_item"
                                            :payload payload)))
                         :input)))
    (should (equal (input :type "function_call"
                          :arguments "{\"cmd\":[\"ls\",\"-l\"]}")
                   '(:cmd ("ls" "-l"))))
    (dolist (arguments '("{broken" "[1]" "" nil 7))
      (should-not (input :type "function_call" :arguments arguments)))
    (should (equal (input :type "custom_tool_call" :name "patch" :input "text")
                   '(:input "text")))
    (should (equal (input :type "custom_tool_call" :name "patch")
                   '(:input "")))
    (pcase-dolist (`(,command . ,line) '((("ls" "-l") . "ls -l") ("ls" . "ls")
                                         ((1 2) . "") (nil . "")))
      (should (equal (input :type "local_shell_call"
                            :action (list :command command))
                     (list :command line))))
    (dolist (action '((:type "search" :query "q" :queries ("q" "r"))
                      (:type "open_page" :url "https://example.org")
                      (:type "find_in_page" :pattern "x")))
      (should (equal (input :type "web_search_call" :action action) action)))
    (should-not (input :type "web_search_call"))))

(ert-deftest agent-transcript-test-codex-tool-results ()
  "A result is a string or a list of blocks, or nil for anything else."
  (dolist (type '("function_call_output" "custom_tool_call_output"))
    (pcase-dolist (`(,output . ,content)
                   '(("out" . "out") ("" . "") (nil) (7)
                     ([(:type "input_text" :text "out")]
                      . ((:type "input_text" :text "out")))))
      (let ((parts (agent-transcript-parts
                    'codex (agent-transcript-parse-line
                            (json-encode
                             (list :type "response_item"
                                   :payload (list :type type
                                                  :output output)))))))
        (should (equal (mapcar (lambda (part) (plist-get part :kind)) parts)
                       '(tool-result)))
        (should (equal (plist-get (car parts) :content) content))))))

(ert-deftest agent-transcript-test-codex-compaction ()
  "A compacted history counts only when it has text to show."
  (should (equal (agent-transcript-test--parts
                  'codex '(:type "compacted" :payload (:message "So far")))
                 '((inserted "So far" "compaction summary"))))
  (should-not (agent-transcript-test--parts
               'codex '(:type "compacted" :payload (:message "")))))

;;;; First prompt

(ert-deftest agent-transcript-test-prompt ()
  "A record's prompt is what was submitted, without images or inserted text."
  (cl-flet ((prompt (&rest entry)
              (agent-transcript-prompt
               'claude-code
               (agent-transcript-parse-line (json-encode entry)))))
    (should (equal (prompt :type "user"
                           :message '(:content [(:type "text" :text "a")
                                                (:type "image")
                                                (:type "text" :text "b")]))
                   "a\nb"))
    (should (equal (prompt :type "user"
                           :message '(:content "<command-name>/go</command-name>"))
                   "/go"))
    (dolist (content '("<system-reminder>x</system-reminder>"
                       "<bash-input>ls</bash-input>" [(:type "image")]
                       [(:type "tool_result" :content "x")]))
      (should-not (prompt :type "user" :message (list :content content))))
    (should-not (prompt :type "user" :isMeta t :message '(:content "a")))
    (should-not (prompt :type "user" :isSidechain t :message '(:content "a")))
    (should (equal (prompt :type "user" :isSidechain json-false
                           :message '(:content "a"))
                   "a"))
    (should-not (prompt :type "assistant" :message '(:content "a")))))

(ert-deftest agent-transcript-test-long-text-takes-no-longer ()
  "Long runs of blanks or of tags are no harder than other text."
  (dolist (text (list (concat "a" (make-string 100000 ?\s) "b")
                      (concat "<image name=[" (make-string 100000 ?\s))
                      (concat "<agent-message " (make-string 100000 ?x))
                      (concat "<user_shell_command><command>"
                              (apply #'concat (make-list 20000 "</result> \n")))
                      (apply #'concat (make-list 20000 "Name: value\n"))))
    (dolist (entry (list (list :type "user" :message (list :content text))
                         (list :type "response_item"
                               :payload
                               (list :type "message" :role "user"
                                     :content
                                     (list (list :type "input_text" :text text)
                                           (list :type "input_image"))))
                         (list :type "response_item"
                               :payload
                               (list :type "agent_message"
                                     :content (list (list :type "input_text"
                                                          :text text))))))
      (let ((start (float-time)))
        (should (agent-transcript-parts (if (plist-get entry :payload)
                                            'codex
                                          'claude-code)
                                        entry))
        (should (< (- (float-time) start) 3))))))

(ert-deftest agent-transcript-test-unknown-backend ()
  "An unknown backend is an error, not an empty answer."
  (should-error (agent-transcript-parts 'other '(:type "user"))))

(provide 'agent-transcript-test)
;;; agent-transcript-test.el ends here
