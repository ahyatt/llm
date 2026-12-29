;;; llm-context.el --- Optional context manipulation for prompts -*- lexical-binding: t; package-lint-main-file: "llm.el" -*-

;; Copyright (c) 2026  Free Software Foundation, Inc.

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This file provides ways to change the context of a prompt in a systematic
;; way.

;;; Code:

(require 'llm)
(require 'cl-lib)
(require 'seq)

(defconst llm-context-max-result-size
  5000
  "Size, in characters, of the part of tool call results we keep.

This should be well above 200 characters, since we substitute the full
result with a message that includes the ID of the full result, so it has
to be worth it to shorten.  The default value was empirically chosen to
be a value that compresses enough to be worth the complexity of
shortening and the potential quality losses caused by tool calls.")

(defconst llm-context-shorten-untouched-count
  8
  "Number of interactions before we start shortening tool results.

Counted from the last turn back.  This should be more than 3 (which is
enough to cover one actual tool use, result, and response), otherwise
many models get confused when they see a tool result that is truncated
recently, and want to untruncate it unnecessarily.  However, the higher
this is, the worse caching will be, since we'll keeping less of the
context unchanged.")

(defun llm-context-shorten-result (tool-result max-result-size id)
  "Return the full result, and shorten TOOL-RESULT.

ID is the ID to use for the shortening.

Only run for tool results that have not been shortened yet.

MAX-RESULT-SIZE is the largest we want this result to be at the end."
  (let* ((result (llm-chat-prompt-tool-result-result tool-result))
         (intro (format "Historical tool call result is %d chars long and has been truncated.  You have seen this and processed this output already, but you can retrieve it by ID '%d' if needed again."
                        (length result) id))
         ;; Room to grow, hopefully positive (2 is due to adding a newline and ellipses)
         (room (- max-result-size (length intro) 2)))
    (when (<= room 0)
      (signal 'llm-error (list "Max result size is too small to store context ID and message" max-result-size)))
    (setf (llm-chat-prompt-tool-result-result tool-result)
          (concat intro "\n" (substring result 0 room) "…"))
    result))

(defun llm-context-key (id)
  "Return the key representing ID the prompt KV store."
  (format "context %s" id))

(defun llm-context-shorten (prompt max-result-size untouched-count)
  "Make PROMPT shorten and make available long tool results.

Make sure every tool-result that could be shortened and is longer than
MAX-RESULT-SIZE is turned into a stored value.

Leave UNTOUCHED-COUNT interactions unshortened at the end."
  (unless (llm-chat-prompt-storage-kv prompt)
    (setf (llm-chat-prompt-storage-kv prompt)
          (make-hash-table :test 'equal)))

  (cl-loop for interaction in (seq-take
                               (llm-chat-prompt-interactions prompt)
                               (- (length (llm-chat-prompt-interactions prompt))
                                  untouched-count))
           do
           (cl-loop for tool-result in (llm-chat-prompt-interaction-tool-results interaction)
                    do
                    (if (and
                         (stringp (llm-chat-prompt-tool-result-result tool-result))
                         (> (length (llm-chat-prompt-tool-result-result tool-result))
                            max-result-size))
                        (let* ((next-id
                                (gethash "llm-context-next-id" (llm-chat-prompt-storage-kv prompt) 0))
                               (to-store (llm-context-shorten-result
                                          tool-result max-result-size
                                          next-id)))
                          (puthash "llm-context-next-id"
                                   (1+ next-id)
                                   (llm-chat-prompt-storage-kv prompt))
                          (puthash (llm-context-key next-id)
                                   to-store
                                   (llm-chat-prompt-storage-kv prompt)))
                      tool-result))))

(defun llm-context-install-shortening (prompt &optional max-result-size untouched-count)
  "Install a shortener in PROMPT.

MAX-RESULT-SIZE is the maximum size of a tool result to keep in the
prompt.  All tools results between the first and UNTOUCHED-COUNT
interactions from the end will be shortened to this size.  See
`llm-context-max-result-size' and `llm-context-shorten-untouched-count'
for advice on how to set these."
  (setf (llm-chat-prompt-tools prompt)
        (seq-uniq (cons (llm-context-retrieve-tool prompt)
                        (llm-chat-prompt-tools prompt))
                  (lambda (a b)
                    (equal (llm-tool-name a)
                           (llm-tool-name b)))))
  (setf (llm-chat-prompt-pre-request-hook prompt)
        (cons (lambda (prompt)
                (llm-context-shorten
                 prompt
                 (or max-result-size llm-context-max-result-size)
                 (or untouched-count llm-context-shorten-untouched-count)))
              (llm-chat-prompt-pre-request-hook prompt))))

(defun llm-context-retrieve-tool (prompt)
  "Make the LLM context retrieval tool using PROMPT for storage."
  (make-llm-tool
   :function (lambda (id)
               (if (llm-chat-prompt-storage-kv prompt)
                   (or (gethash (llm-context-key id)
                                (llm-chat-prompt-storage-kv prompt))
                       "Incorrect ID; nothing found.")
                 "Nothing currently stored for this prompt."))
   :name "retrieve_tool_result"
   :description "Retrieve the full text of a truncated tool result with an ID.  This is useful if the details of a historical tool result are needed."
   :args '((:name "id" :type string :description "Identifier taken from a truncated context."))
   :async nil))


(provide 'llm-context)

;;; llm-context.el ends here
