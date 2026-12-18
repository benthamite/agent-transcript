# `agent-transcript`: Read Claude Code and Codex session logs

[Claude Code](https://docs.anthropic.com/en/docs/claude-code) and [Codex](https://github.com/openai/codex) record each session in a JSONL file. `agent-transcript` is an Emacs Lisp library for packages that read those files. It does two things:

- **It reads a log of any size**, either whole or only the part you ask for, also while the session is still writing to it. No record is skipped or returned twice, and one that is only half written is left for the next time.
- **It says what each record holds**: a prompt, a slash command, a reply, a tool call, a tool’s output, a message from another agent, or text that the program inserted. Both programs put text of their own, such as the instructions of a skill, in messages that look like yours. `agent-transcript` goes by the labels they put on each text, and falls back on a list of known forms when there are none.

It has no commands or options, and it displays nothing. [`agent`](https://github.com/benthamite/agent) and [`agent-log`](https://github.com/benthamite/agent-log) use it, so if you want to manage sessions or browse their logs, install those instead.

## Installation

Requires Emacs 29.1 or later. There are no other dependencies.

### package-vc (built-in since Emacs 30)

```emacs-lisp
(use-package agent-transcript
  :vc (:url "https://github.com/benthamite/agent-transcript"))
```

### Elpaca

```emacs-lisp
(use-package agent-transcript
  :ensure (:host github :repo "benthamite/agent-transcript"))
```

### straight.el

```emacs-lisp
(use-package agent-transcript
  :straight (:host github :repo "benthamite/agent-transcript"))
```

## Quick start

This returns the prompts in the last million bytes of a Claude Code log:

```emacs-lisp
(require 'agent-transcript)

(plist-get (agent-transcript-read
            "~/.claude/projects/PROJECT/SESSION.jsonl"
            (lambda (record)
              (when-let* ((prompt (agent-transcript-prompt 'claude-code record)))
                (list prompt)))
            :bytes 1000000)
           :items)
```

Pass `codex` instead of `claude-code` for a Codex log, which is under `~/.codex/sessions/`. To get everything a record holds, and not only prompts, use `agent-transcript-parts`.

## Documentation

For a description of all functions, of the kinds of record, and of how a text is classified, see the [manual](https://stafforini.com/notes/agent-transcript/).

## License

`agent-transcript` is licensed under the GPL-3.0-or-later. See [COPYING.txt](COPYING.txt) for details.
