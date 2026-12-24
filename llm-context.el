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
  500
  "Size, in characters, of the part of tool call results we keep.

This should be well above 100 characters, since we substitute the full
result with a message that includes the ID of the full result, which is
about 100 characters, so it has to be worth it to shorten.")

(defun llm-context-result-id (tool-result)
  "Return a unique ID for `TOOL-RESULT' based on the values."
  (or (llm-chat-prompt-tool-result-call-id tool-result)
      (sxhash tool-result)))

(defun llm-context-shorten-result (tool-result max-result-size)
  "Return a cons of ID and full result, and shorten TOOL-RESULT.

Only run for tool results that have not been shortened yet.

MAX-RESULT-SIZE is the largest we want this result to be at the end."
  (let* ((id (llm-context-result-id tool-result))
         (result (llm-chat-prompt-tool-result-result tool-result))
         (intro (format "This result is %d chars long and has been truncated with full content stored in context ID '%s'."
                        (length result) id))
         ;; Room to grow, hopefully positive (2 is due to adding a newline and ellipses)
         (room (- max-result-size (length intro) 2)))
    (when (<= room 0)
      (signal 'llm-error (list "Max result size is too small to store context ID and message" max-result-size)))
    (setf (llm-chat-prompt-tool-result-result tool-result)
          (concat intro "\n" (substring result 0 room) "…"))
    (cons id result)))

(defun llm-context-key (id)
  "Return the key for the prompt KV store."
  (format "context %s" id))

(defun llm-context-shorten (prompt max-result-size)
  "Make PROMPT shorten and make available long tool results.

Leaves the last interaction intact, so full tool results can be sent
back.

Make sure every tool-result longer than MAX-RESULT-SIZE is turned into a
stored value."

  (unless (llm-chat-prompt-storage-kv prompt)
    (setf (llm-chat-prompt-storage-kv prompt)
          (make-hash-table :test 'equal)))

  (cl-loop for interaction in (butlast (llm-chat-prompt-interactions prompt))
           do
           (cl-loop for tool-result in (llm-chat-prompt-interaction-tool-results interaction)
                    do
                    (if (and
                         (stringp (llm-chat-prompt-tool-result-result tool-result))
                         (> (length (llm-chat-prompt-tool-result-result tool-result))
                            max-result-size)
                         (not (gethash (llm-context-key (llm-context-result-id tool-result))
                                       (llm-chat-prompt-storage-kv prompt))))
                        (let ((to-store (llm-context-shorten-result tool-result max-result-size)))
                          (puthash (llm-context-key (car to-store))
                                   (cdr to-store)
                                   (llm-chat-prompt-storage-kv prompt)))
                      tool-result))))

(defun llm-context-install-shortening (prompt &optional max-result-size)
  "Hook to run to make PROMPT have shortened result, with a retrieval tool."
  (setf (llm-chat-prompt-tools prompt)
        (seq-uniq (cons (llm-context-retrieve-tool prompt)
                        (llm-chat-prompt-tools prompt))
                  (lambda (a b)
                    (equal (llm-tool-name a)
                           (llm-tool-name b)))))
  (setf (llm-chat-prompt-pre-request-hook prompt)
        (cons (lambda (prompt)
                (llm-context-shorten prompt (or max-result-size llm-context-max-result-size)))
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
   :description "Retrieve the full text of a truncated tool result with an ID."
   :args '((:name "id" :type string :description "Identifier taken from a truncated context."))
   :async nil))


(provide 'llm-context)

;;; llm-context.el ends here
