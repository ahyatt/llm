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

(ert-deftest llm-context-result-id ()
  ;; If there's an ID, we should use it.
  (should (equal "id" (llm-context-result-id
                       (make-llm-chat-prompt-tool-result
                        :call-id "id"))))
  ;; If there isn't an ID, we should use a hash to create a unique ID.
  (should (llm-context-result-id
           (make-llm-chat-prompt-tool-result :tool-name "foo")))
  ;; And it should be unique
  (should-not (equal (llm-context-result-id
                      (make-llm-chat-prompt-tool-result :tool-name "foo"))
                     (llm-context-result-id
                      (make-llm-chat-prompt-tool-result :tool-name "bar")))))

(ert-deftest llm-context-shorten-result ()
  (let ((result (make-llm-chat-prompt-tool-result
                 :tool-name "foo"
                 :call-id "id"
                 :result "This is a long result that should be shortened.")))
    (should (equal (llm-context-shorten-result result 108)
                   (cons "id"
                         "This is a long result that should be shortened.")))
    (should (equal result
                   (make-llm-chat-prompt-tool-result
                    :tool-name "foo"
                    :call-id "id"
                    :result "This result is 47 chars long and has been truncated with full content stored in context ID 'id'.\nThis is a …")))
    (should-error (llm-context-shorten-result result 10))))

;;; llm-context-test.el ends here
