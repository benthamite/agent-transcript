;;; agent-transcript.el --- Read Claude Code and Codex session logs -*- lexical-binding: t -*-

;; Copyright (C) 2026 Pablo Stafforini

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/agent-transcript
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, files

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; Claude Code and Codex record each session in a JSONL file, one JSON
;; object to a line.  This library reads those files and says what each
;; record is: a prompt someone submitted, the model's reply, a tool call,
;; or text that the program itself inserted.  It displays nothing.
;;
;; `agent-transcript-read' reads a bounded stretch of a file, however long
;; the file is.  `agent-transcript-map-lines' walks a whole file in pieces.
;; `agent-transcript-parts' classifies one record.
;;
;; A record is classified first by the labels its program wrote on it, then,
;; when it has none, by a closed list of known openings.  User text that
;; neither settles is a prompt, so an unknown form is shown, never hidden.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(unless (json-available-p)
  (error "Emacs lacks the JSON support that agent-transcript needs"))

;;;; Reading

(defconst agent-transcript--chunk-size 65536
  "Bytes read at a time when walking a whole file.")

(defun agent-transcript-parse-line (line)
  "Return the JSON object in LINE as a plist, or nil if there is none.
Arrays are lists.  JSON null is `:null' and false is `:false', so test a
flag with `eq' and t: both are non-nil."
  (and (string-match-p "\\`[ \t\r\n]*{" line)
       (ignore-errors
         (json-parse-string line :object-type 'plist :array-type 'list))))

(cl-defun agent-transcript-read (file function &key bytes before after)
  "Read the records in at most BYTES bytes of FILE, and call FUNCTION on each.
The stretch read ends at byte offset BEFORE, or at the end of FILE, and
starts no earlier than offset AFTER.  Without BYTES it has no other
limit.  Only records that end in a newline count, so one cut by either
end of the stretch, or still being written, is left out, and one longer
than BYTES is never read.

FUNCTION is called with each record, as `agent-transcript-parse-line'
returns it, in the buffer that is current now, and returns a list of
items.  A line that does not parse is skipped.  So is a record on which
FUNCTION signals an error, which goes to the *Messages* buffer.

Return a plist.  `:items' lists the items, oldest record first.
`:before' is the offset to pass as BEFORE for the preceding stretch, 0
once the start of FILE is reached.  `:after' is the offset to pass as
AFTER for what follows.  `:size' is FILE's size in bytes, and `:modified'
the time it last changed, as from `float-time'.  `:gap' is non-nil when
more than BYTES bytes followed AFTER, so that what lies between AFTER and
this stretch was not read.  When BYTES is 0 no content is read, and only
`:size' and `:modified' say anything."
  (let* ((truename (file-truename file))
         (attributes (or (file-attributes truename)
                         (signal 'file-missing
                                 (list "Opening input file"
                                       "No such file or directory" file))))
         (size (file-attribute-size attributes))
         (end (min (or before size) size))
         (floor (min (or after 0) end))
         (start (max floor (- end (or bytes end))))
         (cut (and (> start floor) (< start end)))
         (caller (current-buffer)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (when (< start end)
        ;; The byte before the stretch tells whether it opens on a record.
        (insert-file-contents-literally truename nil
                                        (if cut (1- start) start) end))
      (cl-flet ((offset (position)
                  (+ (if cut (1- start) start) (1- position))))
        (let* ((last (agent-transcript--last-line-end))
               (first (agent-transcript--first-line-start last cut))
               (none (= last (point-min))))
          (list :items (agent-transcript--region-items first last function
                                                       caller)
                :before (cond ((< first last) (offset first))
                              ;; The record that the stretch opens amid was
                              ;; cut, but it may fit in a stretch of its own.
                              ((and cut (not none) (< (offset last) end))
                               (offset last))
                              (t start))
                :after (if none start (offset last))
                :size size
                :modified (float-time
                           (file-attribute-modification-time attributes))
                :gap (and after (> start floor))))))))

(defun agent-transcript--last-line-end ()
  "Return the position just past the last newline, or `point-min' if none."
  (goto-char (point-max))
  (if (search-backward "\n" nil t)
      (1+ (point))
    (point-min)))

(defun agent-transcript--first-line-start (last cut)
  "Return the position where the first complete line before LAST starts.
CUT non-nil means that the buffer opens with the byte before the stretch
asked for, so that only what follows its first newline is complete.
Return LAST when no complete line remains."
  (goto-char (point-min))
  (cond ((not cut) (point-min))
        ((and (search-forward "\n" last t) (< (point) last)) (point))
        (t last)))

(defun agent-transcript--region-items (start end function caller)
  "Return the items FUNCTION returns for the lines from START to END.
FUNCTION is called in buffer CALLER.  The lines are decoded together and
parsed in place, because copying each into a string of its own costs more
than parsing it."
  (let ((source (current-buffer))
        items)
    (with-temp-buffer
      (let ((target (current-buffer)))
        (with-current-buffer source
          (decode-coding-region start end 'utf-8-unix target)))
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((line-end (pos-eol))
               (entry (agent-transcript--parse-to line-end)))
          (when entry
            (dolist (item (with-current-buffer caller
                            (agent-transcript--items function entry)))
              (push item items)))
          (goto-char (min (1+ line-end) (point-max))))))
    (nreverse items)))

(defun agent-transcript--parse-to (end)
  "Return the JSON object that fills the buffer from point to END, or nil.
It is as `agent-transcript-parse-line' returns it."
  (skip-chars-forward " \t\r" end)
  (when (eq (char-after) ?{)
    (let ((object (ignore-errors
                    (json-parse-buffer :object-type 'plist
                                       :array-type 'list))))
      (skip-chars-forward " \t\r" end)
      (and (= (point) end) object))))

(defun agent-transcript--items (function entry)
  "Return what FUNCTION returns for ENTRY, or nil if it signals an error.
Say so in the *Messages* buffer only, as no one need act on it."
  (condition-case err
      (funcall function entry)
    (error (let ((inhibit-message t))
             (message "agent-transcript: skipped a record: %s"
                      (error-message-string err)))
           nil)))

(defun agent-transcript--decode (start end)
  "Return the UTF-8 bytes from START to END of this unibyte buffer as text."
  (decode-coding-string (buffer-substring-no-properties start end)
                        'utf-8-unix t))

(cl-defun agent-transcript-map-lines (file function &key start continue-p)
  "Call FUNCTION on each line of FILE, from byte offset START or its beginning.
FUNCTION gets the line's text and the offsets where the line starts and
where the next one does.  It is called in the buffer that is current now,
and an error in it ends the walk.  Empty lines are passed over.  A last
line with no newline counts only when it is a whole JSON object; its end
is then the end of FILE.  FILE is read in pieces, so its size does not
matter, and a line may be of any length.

When CONTINUE-P is non-nil, stop before the next line once it returns
nil.  Return the offset just past the last line taken, which is where to
START from when FILE has grown.  That is START itself when FILE has
become shorter than that."
  (let* ((file (file-truename file))
         (caller (current-buffer))
         (taken (or start 0))
         (read taken)
         (more t))
    (cl-flet ((wanted-p ()
                (or (null continue-p)
                    (with-current-buffer caller (funcall continue-p))))
              (take (line next)
                (with-current-buffer caller
                  (funcall function line taken next))))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (while (and more (wanted-p))
          ;; What the buffer holds has no newline, so search on from here.
          (goto-char (point-max))
          (let ((inserted (cadr (insert-file-contents-literally
                                 file nil read
                                 (+ read agent-transcript--chunk-size)))))
            (setq read (+ read inserted))
            (while (and more (search-forward "\n" nil t))
              (if (not (wanted-p))
                  (setq more nil)
                (let ((line (agent-transcript--decode (point-min) (1- (point))))
                      (next (+ taken (- (point) (point-min)))))
                  (delete-region (point-min) (point))
                  (unless (string-empty-p line)
                    (take line next))
                  (setq taken next))))
            (when (and more (< inserted agent-transcript--chunk-size))
              (setq more nil)
              (when (wanted-p)
                (let ((line (agent-transcript--decode (point-min) (point-max))))
                  (when (agent-transcript-parse-line line)
                    (take line read)
                    (setq taken read)))))))))
    taken))

;;;; Classification

(defun agent-transcript-parts (backend entry)
  "Return what record ENTRY of BACKEND holds, as a list of parts.
BACKEND is `claude-code' or `codex', and ENTRY is as
`agent-transcript-parse-line' returns it.  A record that holds nothing
said or done gives nil.

Each part is a plist with `:kind', `:time', the ISO 8601 time of the
record, and `:sidechain', non-nil when the record belongs to a Claude
subagent's own conversation.  The kinds, with their other keys, are:

`prompt'       `:text' someone submitted, or an image, for which
               `:image' is non-nil and `:text' is \"[image]\"
`command'      a slash command, its `:text' as typed
`shell'        `:text' of a command the user ran in the session
`shell-output' `:text' that command printed
`reply'        `:text' the model wrote
`thinking'     `:text' of the model's reasoning, which may be empty
`tool-call'    `:name' of the tool, and its `:input', a plist
`tool-result'  `:content', a string or a list of blocks, whose text is in
               blocks of type \"text\", or of type \"input_text\" for Codex
`peer'         `:text' from another session or agent, its `:sender', and
               the `:task' it names, if any
`inserted'     `:text' the program wrote, its `:source' in a word or two,
               and, for a skill, its `:name'"
  (let ((sidechain (eq (plist-get entry :isSidechain) t))
        (time (plist-get entry :timestamp))
        (case-fold-search nil))
    (mapcar (lambda (part)
              (append part (list :time time :sidechain sidechain)))
            (pcase backend
              ('claude-code (agent-transcript--claude-parts entry))
              ('codex (agent-transcript--codex-parts entry))
              (_ (error "Unknown backend: %s" backend))))))

(defun agent-transcript-prompt (backend entry)
  "Return the prompt record ENTRY of BACKEND holds, or nil if it has none.
That is the text of its prompts and slash commands.  Images, and the
conversation of a subagent, do not count."
  (let ((texts (cl-loop for part in (agent-transcript-parts backend entry)
                        when (and (memq (plist-get part :kind)
                                        '(prompt command))
                                  (not (plist-get part :image))
                                  (not (plist-get part :sidechain)))
                        collect (plist-get part :text))))
    (and texts (string-join texts "\n"))))

(defun agent-transcript--blocks (content)
  "Return message CONTENT as a list of blocks, each a plist.
CONTENT may be a string, which is one text block."
  (cond ((stringp content) (list (list :type "text" :text content)))
        ((listp content) (seq-filter #'consp content))))

(defun agent-transcript--text (block)
  "Return the text of BLOCK, or nil if it has none or only blanks."
  (agent-transcript--string (plist-get block :text)))

(defun agent-transcript--string (value)
  "Return VALUE if it is a string that is not blank, else nil."
  (and (stringp value) (string-match-p "[^ \t\n\r]" value) value))

(defun agent-transcript--list (value)
  "Return VALUE if it is a list, as JSON objects and arrays are, else nil."
  (and (consp value) value))

(defun agent-transcript--trim (text)
  "Return TEXT without the blanks at its two ends.
`string-trim' does the same, but a long run of blanks inside TEXT makes
it take minutes."
  (let ((start (string-match-p "[^ \t\n\r]" text))
        (end (length text)))
    (if (null start)
        ""
      (while (memq (aref text (1- end)) '(?\s ?\t ?\n ?\r))
        (setq end (1- end)))
      (substring text start end))))

(defun agent-transcript--inserted (source text &optional name)
  "Return a part for TEXT that the program inserted, from SOURCE.
NAME is the name of the skill, if the text is one."
  (append (list :kind 'inserted :source source :text text)
          (and name (list :name name))))

(defun agent-transcript--tool-call (name input)
  "Return the part for a call to the tool called NAME with INPUT."
  (list :kind 'tool-call
        :name (or (agent-transcript--string name) "unknown")
        :input (agent-transcript--list input)))

(defun agent-transcript--tool-result (content)
  "Return the part for CONTENT, which a tool gave back."
  (list :kind 'tool-result
        :content (if (stringp content)
                     content
                   (agent-transcript--list content))))

(defun agent-transcript--image ()
  "Return the part for an image someone submitted."
  (list :kind 'prompt :image t :text "[image]"))

(defun agent-transcript--element (text tag &optional start)
  "Return what the first element named TAG holds in TEXT, or nil.
Look from index START on, or from the beginning."
  (when-let* ((open (concat "<" tag ">"))
              (beg (string-search open text start))
              (end (string-search (concat "</" tag ">") text beg)))
    (substring text (+ beg (length open)) end)))

;;;;; Claude Code

;; CLI convention: what a person said is a `user' record whose
;; `message.content' is a string or an array of blocks; what the model
;; said is an `assistant' record.  A prompt submitted while the model
;; works is only an `attachment' of type `queued_command', whose
;; `commandMode' is "prompt", or missing when it went to a subagent; other
;; modes carry other things.  A slash command is a `user' record too, but
;; some versions wrote those that Claude Code carries out itself, like
;; /login, and what they print, as `system' records of subtype
;; `local_command'.
;;
;; Labels, on the record or on the attachment: `origin.kind' says who sent
;; it: "human", "peer", "coordinator" (the agent that a subagent works
;; for), "task-notification", "auto-continuation" or "unclassified".
;; `isMeta' and `isCompactSummary' mark text the CLI wrote, but `isMeta' is
;; on all that is queued for a subagent.  Many records have no label: those
;; of older versions, the output of local commands, and "!" commands.
;; Last verified on 2026-12-18 against all the transcripts of one year.

(defconst agent-transcript--claude-sources
  '(("\\`Base directory for this skill: " . "skill")
    ("\\`<task-notification[ >]" . "notification")
    ("\\`\\[SYSTEM NOTIFICATION" . "notification")
    ("\\`<system-reminder[ >]" . "reminder")
    ("\\`<local-command-caveat[ >]" . "reminder")
    ("\\`<local-command-[a-z]+[ >]" . "command output")
    ("\\`<user-prompt-submit-hook[ >]" . "hook")
    ("\\`Stop hook feedback:" . "hook")
    ("\\`This session is being continued from a previous conversation"
     . "compaction summary"))
  "Alist of regexps for text Claude Code inserts, and what each is.
Text with no label that matches one of these is not a prompt.")

(defconst agent-transcript--claude-peer-regexp
  (concat "\\`\\(?:Another Claude session sent a message:"
          "\\|<\\(?:teammate\\|agent\\|cross-session\\)-message[ >]\\)")
  "Regexp matching a message from another session, as Claude Code words it.")

(defun agent-transcript--claude-parts (entry)
  "Return the parts of Claude Code record ENTRY."
  (pcase (plist-get entry :type)
    ("user" (agent-transcript--claude-user-parts
             (plist-get (plist-get entry :message) :content) entry))
    ("assistant" (agent-transcript--claude-assistant-parts
                  (plist-get (plist-get entry :message) :content) entry))
    ("attachment" (agent-transcript--claude-queued-parts
                   (plist-get entry :attachment)))
    ("system" (agent-transcript--claude-local-parts entry))))

(defun agent-transcript--claude-queued-parts (attachment)
  "Return the parts of ATTACHMENT when it is something queued mid-turn."
  (when (equal (plist-get attachment :type) "queued_command")
    (let ((prompt (plist-get attachment :prompt)))
      (pcase (plist-get attachment :commandMode)
        ("prompt" (agent-transcript--claude-user-parts prompt attachment))
        ;; To a subagent, where `isMeta' does not say who sent it.
        ((or 'nil :null)
         (agent-transcript--claude-user-parts
          prompt (list :origin (plist-get attachment :origin))))
        ("task-notification"
         (cl-loop for block in (agent-transcript--blocks prompt)
                  for text = (agent-transcript--text block)
                  when text
                  collect (agent-transcript--inserted "notification" text)))))))

(defun agent-transcript--claude-local-parts (entry)
  "Return the parts of system record ENTRY when it is of a slash command."
  (when-let* (((equal (plist-get entry :subtype) "local_command"))
              (text (agent-transcript--string (plist-get entry :content)))
              (part (agent-transcript--claude-text-part text entry))
              ;; Only a `user' record can hold a prompt.
              ((not (eq (plist-get part :kind) 'prompt))))
    (list part)))

(defun agent-transcript--claude-user-parts (content labels)
  "Return the parts of user message CONTENT.
LABELS is the plist that holds the record's labels."
  (delq nil
        (mapcar
         (lambda (block)
           (pcase (plist-get block :type)
             ("text" (when-let* ((text (agent-transcript--text block)))
                       (agent-transcript--claude-text-part text labels)))
             ("image" (agent-transcript--claude-image-part labels))
             ("tool_result" (agent-transcript--tool-result
                             (plist-get block :content)))))
         (agent-transcript--blocks content))))

(defun agent-transcript--claude-label (labels)
  "Return the kind of part that LABELS make of a text, or nil if none does."
  (let ((origin (plist-get (plist-get labels :origin) :kind)))
    (cond ((member origin '("peer" "coordinator")) 'peer)
          ((equal origin "human") 'prompt)
          ((or (member origin '("task-notification" "auto-continuation"))
               (eq (plist-get labels :isMeta) t)
               (eq (plist-get labels :isCompactSummary) t))
           'inserted))))

(defun agent-transcript--claude-image-part (labels)
  "Return the part for an image in a user record with LABELS."
  (pcase (agent-transcript--claude-label labels)
    ('peer (agent-transcript--claude-peer "[image]" labels))
    ('inserted (agent-transcript--inserted "image" "[image]"))
    (_ (agent-transcript--image))))

(defun agent-transcript--claude-text-part (text labels)
  "Return the part for TEXT in a user record with LABELS.
Only a slash command is told by its text whatever the label, since Claude
Code labels it as it does a prompt."
  (let ((label (agent-transcript--claude-label labels))
        (whole (agent-transcript--trim text)))
    (cond ((eq label 'peer) (agent-transcript--claude-peer text labels))
          ((eq label 'inserted) (agent-transcript--claude-inserted text labels))
          ((agent-transcript--claude-elements-p whole "command-")
           (agent-transcript--claude-command text))
          ((eq label 'prompt) (list :kind 'prompt :text text))
          ((agent-transcript--claude-elements-p whole "bash-")
           (agent-transcript--claude-shell text))
          ((string-match-p agent-transcript--claude-peer-regexp whole)
           (agent-transcript--claude-peer text labels))
          ((agent-transcript--claude-source whole)
           (agent-transcript--claude-inserted text labels))
          (t (list :kind 'prompt :text text)))))

(defun agent-transcript--claude-elements-p (text prefix)
  "Return non-nil when TEXT is made of elements whose names start with PREFIX.
TEXT has no blanks at its ends.  With anything after the last element it
is text someone typed about them."
  (and (string-match-p (concat "\\`<" prefix "[a-z]+>") text)
       (string-match-p (concat "</" prefix "[a-z]+>\\'") text)))

(defun agent-transcript--claude-command (text)
  "Return the part for the slash command recorded in TEXT."
  (let ((name (agent-transcript--element text "command-name")))
    (if name
        (list :kind 'command
              :text (agent-transcript--trim
                     (concat name " "
                             (agent-transcript--element text "command-args"))))
      (list :kind 'prompt :text text))))

(defun agent-transcript--claude-shell (text)
  "Return the part for the \"!\" command, or for what one printed, in TEXT."
  (let ((command (agent-transcript--element text "bash-input"))
        (outputs (delq nil (mapcar (lambda (tag)
                                     (agent-transcript--element text tag))
                                   '("bash-stdout" "bash-stderr")))))
    (cond (command (list :kind 'shell :text command))
          (outputs (list :kind 'shell-output
                         :text (agent-transcript--claude-unescape
                                (string-join outputs))))
          (t (list :kind 'prompt :text text)))))

(defun agent-transcript--claude-unescape (text)
  "Return TEXT, the output of a \"!\" command, as it was printed.
Claude Code writes the characters &, < and > in it as entities, so TEXT
that has a < or > was not printed by the command and stays as it is."
  (if (string-match-p "[<>]" text)
      text
    (replace-regexp-in-string
     "&\\(?:amp\\|lt\\|gt\\);"
     (lambda (entity)
       (pcase entity ("&amp;" "&") ("&lt;" "<") ("&gt;" ">")))
     text t t)))

(defun agent-transcript--claude-peer (text labels)
  "Return the part for TEXT from another session, in a record with LABELS."
  (let ((origin (plist-get labels :origin)))
    (list :kind 'peer :text text
          :sender (or (agent-transcript--string (plist-get origin :name))
                      (agent-transcript--string (plist-get origin :from))
                      (agent-transcript--claude-peer-tag-sender text)
                      (and (equal (plist-get origin :kind) "coordinator")
                           "coordinator")))))

(defun agent-transcript--claude-peer-tag-sender (text)
  "Return the sender that the tag around the message in TEXT names, or nil."
  (let ((head (substring text 0 (min 1000 (length text)))))
    (and (string-match
          (concat "<[a-z]+\\(?:-[a-z]+\\)?-message "
                  "[^>]*?\\(?:from\\|teammate_id\\)=\"\\([^\"]+\\)\"")
          head)
         (match-string 1 head))))

(defun agent-transcript--claude-inserted (text labels)
  "Return the part for TEXT that Claude Code wrote, in a record with LABELS."
  (let ((source (if (eq (plist-get labels :isCompactSummary) t)
                    "compaction summary"
                  (agent-transcript--claude-source
                   (agent-transcript--trim text)))))
    (agent-transcript--inserted
     (or source "Claude Code") text
     (and (equal source "skill")
          (string-match "Base directory for this skill: \\(.+\\)" text)
          (file-name-nondirectory
           (directory-file-name
            (agent-transcript--trim (match-string 1 text))))))))

(defun agent-transcript--claude-source (text)
  "Return what TEXT is when it opens as something Claude Code inserts."
  (cdr (seq-find (lambda (source) (string-match-p (car source) text))
                 agent-transcript--claude-sources)))

(defun agent-transcript--claude-assistant-parts (content labels)
  "Return the parts of assistant message CONTENT, in a record with LABELS."
  (delq nil
        (mapcar
         (lambda (block)
           (pcase (plist-get block :type)
             ("text" (when-let* ((text (agent-transcript--text block)))
                       (agent-transcript--claude-reply text labels)))
             ("thinking" (list :kind 'thinking
                               :text (or (agent-transcript--string
                                          (plist-get block :thinking))
                                         "")))
             ("tool_use" (agent-transcript--tool-call
                          (plist-get block :name) (plist-get block :input)))))
         (agent-transcript--blocks content))))

(defun agent-transcript--claude-reply (text labels)
  "Return the part for TEXT in an assistant record with LABELS."
  (if (eq (agent-transcript--claude-label labels) 'inserted)
      (agent-transcript--claude-inserted text labels)
    (list :kind 'reply :text text)))

;;;;; Codex

;; CLI convention: what was said and done is in records of type
;; `response_item'.  A `message' has a role and a list of parts.  Codex
;; writes text of its own in messages of role `user', and labels each part
;; in `internal_chat_message_metadata_passthrough.content_item_kinds':
;; "user.text" and "user.image" are what someone submitted.  Older versions
;; write no labels.  Messages of role `developer' are instructions.
;;
;; A `response_item' of type `agent_message' is a task or an answer from
;; another agent, its body usually encrypted.  An `event_msg' of the same
;; type only repeats the reply, as other events repeat other items.
;; Last verified on 2026-12-18 against Codex 0.178.0 and earlier.

(defconst agent-transcript--codex-kinds
  '(("agents_md.instructions" . "project instructions")
    ("environments.environment_context" . "environment")
    ("skills.selected_skill_instructions" . "skill")
    ("generic.turn_aborted" . "notice")
    ("images.preparation_error" . "notice"))
  "Alist of the labels Codex gives text it inserts, and what each is.")

(defconst agent-transcript--codex-tags
  '(("environment_context" . "environment")
    ("permissions instructions" . "Codex")
    ("user_instructions" . "project instructions")
    ("INSTRUCTIONS" . "project instructions")
    ("skill" . "skill")
    ("subagent_notification" . "notification")
    ("hook_prompt" . "hook")
    ("turn_aborted" . "notice")
    ("recommended_plugins" . "Codex")
    ("collaboration_mode" . "Codex")
    ("codex_internal_context" . "Codex")
    ("goal_context" . "Codex"))
  "Alist of the elements Codex wraps inserted text in, and what each is.
Only text with no label that is one such element whole is inserted.")

(defconst agent-transcript--codex-lost-image
  "image content omitted because it could not be processed"
  "What Codex writes in place of an image it could not read.")

(defun agent-transcript--codex-parts (entry)
  "Return the parts of Codex record ENTRY."
  (let ((payload (plist-get entry :payload)))
    (pcase (plist-get entry :type)
      ("response_item" (agent-transcript--codex-item-parts payload))
      ("compacted"
       (when-let* ((text (agent-transcript--string
                          (plist-get payload :message))))
         (list (agent-transcript--inserted "compaction summary" text)))))))

(defun agent-transcript--codex-item-parts (payload)
  "Return the parts of a `response_item' record's PAYLOAD."
  (pcase (plist-get payload :type)
    ("message" (pcase (plist-get payload :role)
                 ("user" (agent-transcript--codex-user-parts payload))
                 ("assistant" (agent-transcript--codex-reply-parts payload))))
    ("agent_message" (list (agent-transcript--codex-peer payload)))
    ("reasoning"
     (list (list :kind 'thinking
                 :text (mapconcat
                        (lambda (block)
                          (or (agent-transcript--string (plist-get block :text))
                              ""))
                        (agent-transcript--blocks (plist-get payload :summary))
                        ""))))
    ((or "function_call_output" "custom_tool_call_output")
     (list (agent-transcript--tool-result (plist-get payload :output))))
    (_ (agent-transcript--codex-tool-call-parts payload))))

(defun agent-transcript--codex-tool-call-parts (payload)
  "Return the part for the tool call in PAYLOAD, in a list, or nil."
  (when-let* ((call
               (pcase (plist-get payload :type)
                 ("function_call"
                  (list (plist-get payload :name)
                        (agent-transcript--codex-arguments
                         (plist-get payload :arguments))))
                 ("custom_tool_call"
                  (list (plist-get payload :name)
                        (list :input (or (agent-transcript--string
                                          (plist-get payload :input))
                                         ""))))
                 ("local_shell_call"
                  (list "shell" (agent-transcript--codex-shell-input payload)))
                 ;; A search, a page opened or a text looked for in one.
                 ("web_search_call"
                  (list "WebSearch" (plist-get payload :action))))))
    (list (apply #'agent-transcript--tool-call call))))

(defun agent-transcript--codex-arguments (arguments)
  "Return a function call's ARGUMENTS, a string of JSON, as a plist or nil."
  (and (stringp arguments) (agent-transcript-parse-line arguments)))

(defun agent-transcript--codex-shell-input (payload)
  "Return the input of the `local_shell_call' in PAYLOAD."
  (let ((command (plist-get (plist-get payload :action) :command)))
    (list :command (if (and (consp command) (seq-every-p #'stringp command))
                       (string-join command " ")
                     (or (agent-transcript--string command) "")))))

(defun agent-transcript--codex-reply-parts (payload)
  "Return the parts of the assistant message in PAYLOAD."
  (cl-loop for block in (agent-transcript--blocks (plist-get payload :content))
           for text = (agent-transcript--text block)
           when (and text (member (plist-get block :type)
                                  '("text" "output_text")))
           collect (list :kind 'reply :text text)))

(defun agent-transcript--codex-user-parts (payload)
  "Return the parts of the user message in PAYLOAD."
  (let ((labels (agent-transcript--codex-labels payload)))
    (cl-loop for (block next) on (agent-transcript--blocks
                                  (plist-get payload :content))
             for previous = nil then current
             for current = block
             for index from 0
             append (pcase (plist-get block :type)
                      ((or "text" "input_text")
                       (when-let* ((text (agent-transcript--text block))
                                   ((not (agent-transcript--codex-image-tag-p
                                          text previous next))))
                         (agent-transcript--codex-text-parts
                          text (nth index labels))))
                      ("input_image" (list (agent-transcript--image)))))))

(defun agent-transcript--codex-image-tag-p (text previous next)
  "Return non-nil when TEXT is a tag Codex put around an image.
PREVIOUS and NEXT are the blocks on either side of it, or nil.  Codex
labels these tags as the user's text."
  (let ((tag (agent-transcript--trim text)))
    (or (and (agent-transcript--codex-image-p previous)
             (equal tag "</image>"))
        (and (agent-transcript--codex-image-p next)
             (or (equal tag "<image>")
                 (and (string-prefix-p "<image name=[" tag)
                      (string-suffix-p ">" tag)
                      (not (string-search "\n" tag))))))))

(defun agent-transcript--codex-image-p (block)
  "Return non-nil when BLOCK is an image, or stands for one that was lost."
  (or (equal (plist-get block :type) "input_image")
      (equal (plist-get block :text) agent-transcript--codex-lost-image)))

(defun agent-transcript--codex-labels (payload)
  "Return the labels of the parts of the message in PAYLOAD, or nil.
They count only when there is one for each part."
  (let ((content (plist-get payload :content))
        (labels (plist-get
                 (plist-get payload :internal_chat_message_metadata_passthrough)
                 :content_item_kinds)))
    (and (consp content) (consp labels)
         (length= content (length labels))
         (seq-every-p #'consp content)
         labels)))

(defun agent-transcript--codex-text-parts (text label)
  "Return the parts for user TEXT, which Codex gave LABEL, or nil for none."
  (let ((source (cdr (assoc label agent-transcript--codex-kinds)))
        (whole (agent-transcript--trim text)))
    (cond ((equal label "user.text") (list (list :kind 'prompt :text text)))
          (source (list (agent-transcript--codex-inserted source text)))
          ((or (equal label "shell.user_command")
               (agent-transcript--codex-element-p whole "user_shell_command"))
           (agent-transcript--codex-shell-parts text))
          ((setq source (agent-transcript--codex-source whole))
           (list (agent-transcript--codex-inserted source text)))
          (t (list (list :kind 'prompt :text text))))))

(defun agent-transcript--codex-inserted (source text)
  "Return the part for TEXT that Codex inserted, from SOURCE."
  (agent-transcript--inserted
   source text
   (and (equal source "skill")
        (when-let* ((name (agent-transcript--element text "name")))
          (agent-transcript--string (agent-transcript--trim name))))))

(defun agent-transcript--codex-source (text)
  "Return what unlabelled user TEXT is when Codex inserted it, or nil.
TEXT has no blanks at its ends."
  (cond ((string-prefix-p "# AGENTS.md instructions" text)
         "project instructions")
        ((equal text agent-transcript--codex-lost-image) "notice")
        (t (cdr (seq-find (lambda (tag)
                            (agent-transcript--codex-element-p text (car tag)))
                          agent-transcript--codex-tags)))))

(defun agent-transcript--codex-element-p (text tag)
  "Return non-nil when TEXT is one element named TAG, whole.
TEXT has no blanks at its ends.  Only these are looked at, since what
Codex inserts can quote its own tags."
  (and (or (string-prefix-p (concat "<" tag ">") text)
           (string-prefix-p (concat "<" tag " ") text))
       (string-suffix-p (concat "</" tag ">") text)))

(defun agent-transcript--codex-shell-parts (text)
  "Return the parts for the command a user ran, and its output, in TEXT."
  (let ((command (agent-transcript--element text "command")))
    (if (null command)
        (list (list :kind 'shell :text text))
      (cons (list :kind 'shell :text (agent-transcript--trim command))
            (when-let* ((output (agent-transcript--codex-shell-output text)))
              (list (list :kind 'shell-output :text output)))))))

(defun agent-transcript--codex-shell-output (text)
  "Return what the command recorded in TEXT printed, or nil if not there.
That is all from the first result tag after the command to the last one,
since a command can print such tags."
  (when-let* ((command-end (string-search "</command>" text))
              (open (string-search "<result>" text command-end))
              (beg (+ open (length "<result>")))
              (end (string-match
                    (concat "</result>[ \t\n]*"
                            "\\(?:</user_shell_command>[ \t\n]*\\)?\\'")
                    text beg)))
    (agent-transcript--trim (substring text beg end))))

(defun agent-transcript--codex-peer (payload)
  "Return the part for the message from another agent in PAYLOAD.
Encrypted content is left out."
  (let* ((text (mapconcat
                (lambda (block)
                  (or (and (equal (plist-get block :type) "input_text")
                           (agent-transcript--text block))
                      ""))
                (agent-transcript--blocks (plist-get payload :content))
                ""))
         (body (agent-transcript--codex-peer-body text)))
    (list :kind 'peer
          :sender (agent-transcript--string (plist-get payload :author))
          :task (and (string-match "^Task name: \\(.+\\)$" text)
                     (< (match-beginning 0) body)
                     (match-string 1 text))
          :text (agent-transcript--trim (substring text body)))))

(defun agent-transcript--codex-peer-body (text)
  "Return the index where the body starts in TEXT, a message from an agent.
A header of \"Name: value\" lines comes before it, up to \"Payload:\"."
  (if (string-match (concat "\\`\\(?:[A-Z][A-Za-z ]*: [^\n]*\n\\)\\{1,9\\}"
                            "Payload:[ \t]*\n?")
                    text)
      (match-end 0)
    0))

(provide 'agent-transcript)
;;; agent-transcript.el ends here
