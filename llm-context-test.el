;;; llm-context-test.el --- Tests for llm-context.el -*- lexical-binding: t; -*-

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

;;; Code:

(require 'ert)
(require 'llm-context)

(ert-deftest llm-context-key ()
  ;; What's important is that this key is unique and stable.
  (should (equal (llm-context-key "foo")
                 (llm-context-key "foo")))
  (should (not (equal (llm-context-key "foo")
                      (llm-context-key "bar")))))

(ert-deftest llm-context-shorten-result ()
  (let ((result (make-llm-chat-prompt-tool-result
                 :tool-name "foo"
                 :call-id "id"
                 :result "This is a long result that should be shortened.")))
    (should (equal (llm-context-shorten-result result 192 1)
                   "This is a long result that should be shortened."))
    (should (equal result
                   (make-llm-chat-prompt-tool-result
                    :tool-name "foo"
                    :call-id "id"
                    :result "Historical tool call result is 47 chars long and has been truncated.  You have seen this and processed this output already, but you can retrieve it by ID '1' if needed again.\nThis is a long r…")))
    (should-error (llm-context-shorten-result result 10 2))))

(ert-deftest llm-context-shorten ()
  (let ((prompt (llm-make-chat-prompt "Test")))
    (ert-info ("Shortening with just one interaction should be a no-op")
      (llm-context-shorten prompt 500 3)
      (should (equal 1 (length (llm-chat-prompt-interactions prompt))))
      (should (equal (llm-chat-prompt-interaction-content
                      (car (llm-chat-prompt-interactions prompt)))
                     "Test")))
    (ert-info ("Shortening should happen but leave the last few interactions intact")
      (setf (llm-chat-prompt-interactions prompt)
            (append
             (llm-chat-prompt-interactions prompt)
             (list (make-llm-chat-prompt-interaction
                    :role 'user
                    :tool-results
                    (list
                     (make-llm-chat-prompt-tool-result
                      :result (make-string 1000 ?A))))
                   (make-llm-chat-prompt-interaction
                    :role 'user
                    :tool-results
                    (list
                     (make-llm-chat-prompt-tool-result
                      :result (make-string 1000 ?B))))
                   (make-llm-chat-prompt-interaction
                    :role 'user
                    :tool-results
                    (list
                     (make-llm-chat-prompt-tool-result
                      :result (make-string 1000 ?C))))
                   (make-llm-chat-prompt-interaction
                    :role 'user
                    :tool-results
                    (list
                     (make-llm-chat-prompt-tool-result
                      :result (make-string 1000 ?D)))))))
      (llm-context-shorten prompt 500 3)
      (ert-info ("The first tool result should be shortened")
        (should (< (length (llm-chat-prompt-tool-result-result
                            (car (llm-chat-prompt-interaction-tool-results
                                  (nth 1 (llm-chat-prompt-interactions prompt)))))) 1000)))
      (cl-loop for i from 2 upto 4
               do
               (let ((result (llm-chat-prompt-tool-result-result
                              (car (llm-chat-prompt-interaction-tool-results
                                    (nth i (llm-chat-prompt-interactions prompt)))))))
                 (ert-info ((format "Interaction %d (%s) should be intact" i result))
                   (should (= (length result)
                              1000))))))
    (ert-info ("Shortened contents are retrievable")
      (should (= (length (gethash (llm-context-key "0")
                                  (llm-chat-prompt-storage-kv prompt)))
                 1000)))))

;;; llm-context-test.el ends here
