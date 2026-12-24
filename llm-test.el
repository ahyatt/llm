;;; llm-test.el --- Unit tests for the llm module -*- lexical-binding: t; package-lint-main-file: "llm.el"; -*-

;; Copyright (c) 2023-2025  Free Software Foundation, Inc.

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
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
;; This tests just the code in the `llm' module, although it uses `llm-fake' as
;; well to do so. All individual providers are probably best tested in the
;; `llm-tester' module.

;;; Code:

(require 'llm)
(require 'llm-fake)
(require 'ert)
(require 'llm-openai)
(require 'llm-gemini)
(require 'llm-vertex)
(require 'llm-ollama)
(require 'llm-gpt4all)
(require 'llm-claude)
(require 'seq)

(ert-deftest llm-test-embedding ()
  (should-error (llm-embedding nil "Test"))
  ;; TODO: Test signals that are not errors, which ert doesn't seem to catch.
  (should-error (llm-embedding (make-llm-fake
                                :embedding-action-func
                                (lambda () (cons 'error '("my message"))))
                               "Test"))
  (should (equal
           [0.1 0.2 0.3]
           (llm-embedding (make-llm-fake :embedding-action-func (lambda () [0.1 0.2 0.3]))
                          "Test"))))

(ert-deftest llm-test-chat ()
  (should-error (llm-chat nil "Test"))
  (should-error (llm-chat-async nil "Test"))
  (should-error (llm-chat
                 (make-llm-fake
                  :chat-action-func (lambda () (cons 'error '("my message"))))
                 (make-llm-chat-prompt)))
  (should (equal
           "Response"
           (llm-chat (make-llm-fake :chat-action-func (lambda () "Response"))
                     (make-llm-chat-prompt)))))

(ert-deftest llm-make-chat-prompt ()
  (should-error (llm-make-chat-prompt nil))
  (should-error (llm-make-chat-prompt '("a" "b")))
  (should (equal (llm-make-chat-prompt
                  '("a" "b" "c")
                  :temperature 0.2)
                 (make-llm-chat-prompt
                  :interactions (list (make-llm-chat-prompt-interaction
                                       :role 'user :content "a")
                                      (make-llm-chat-prompt-interaction
                                       :role 'assistant :content "b")
                                      (make-llm-chat-prompt-interaction
                                       :role 'user :content "c"))
                  :temperature 0.2)))
  (should (equal (llm-make-chat-prompt "a")
                 (make-llm-chat-prompt
                  :interactions (list (make-llm-chat-prompt-interaction
                                       :role 'user :content "a"))))))

(defun llm-test-normalize (json-obj)
  "Normalize JSON-OBJ for comparison."
  (cond ((consp json-obj)
         (mapcan (lambda (x) (list (car x) (llm-test-normalize (cadr x))))
                 ;; We need to use seq-sort, due to sort incompatibilities in
                 ;; emacs 30.
                 (seq-sort (lambda (a b)
                             (string< (symbol-name (car a))
                                      (symbol-name (car b))))
                           (seq-partition json-obj 2))))
        ((vectorp json-obj)
         (vconcat
          (seq-sort (lambda (a b)
                      (string< (format "%s" a) (format "%s" b)))
                    (mapcar #'llm-test-normalize json-obj))))
        (t json-obj)))

(ert-deftest llm-test-provider-key-not-printed ()
  (dolist (func '(make-llm-openai-compatible make-llm-openai-responses-api-compatible))
    (ert-info ((format "Testing %s" func))
      (let* ((secret "llm-test-secret")
             (provider (funcall
                        func
                        :url "http://127.0.0.1:8000/v1"
                        :chat-model "model"
                        :key secret))
             (printed (prin1-to-string provider))
             (key (llm-openai-responses-api-compatible-key provider)))
        (should (functionp key))
        (should (symbolp key))
        (should (equal secret (funcall key)))
        (should-not (string-match-p (regexp-quote secret) printed))
        (should-not (string-match-p (regexp-quote secret)
                                    (prin1-to-string (symbol-function key))))
        (should (equal `(("Authorization" . ,(format "Bearer %s" secret)))
                       (llm-provider-headers provider)))))))

(defconst llm-test-chat-requests-to-responses
  `((:name "Simple request"
           :prompt (lambda () (llm-make-chat-prompt "Hello world"))
           :openai-stream (:model "model"
                                  :input [(:role "user" :content "Hello world")]
                                  :include ["reasoning.encrypted_content"]
                                  :store :false
                                  :stream t)
           :openai (:model "model"
                           :input [(:role "user" :content "Hello world")]
                           :store :false
                           :stream :false
                           :include ["reasoning.encrypted_content"])
           :gemini (:contents [(:role "user" :parts [(:text "Hello world")])])
           :ollama (:model "model"
                           :messages [(:role "user" :content "Hello world")]
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user" :content [(:type "text" :text "Hello world")])]
                           :stream :false)
           :claude-stream (:model "model"
                                  :max_tokens 8192
                                  :messages [(:role "user" :content [(:type "text" :text "Hello world")])]
                                  :stream t))
    (:name "Request with temperature"
           :prompt (lambda () (llm-make-chat-prompt "Hello world" :temperature 0.5))
           :openai-stream (:model "model"
                                  :input [(:role "user" :content "Hello world")]
                                  :include ["reasoning.encrypted_content"]
                                  :store :false
                                  :stream t
                                  :temperature 1.0)
           :gemini (:contents [(:role "user" :parts [(:text "Hello world")])]
                              :generationConfig (:temperature 1.0))
           :ollama (:model "model"
                           :messages [(:role "user" :content "Hello world")]
                           :options (:temperature 0.5)
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user" :content [(:type "text" :text "Hello world")])]
                           :temperature 0.5
                           :stream :false))
    (:name "Request with context and examples"
           :prompt (lambda () (llm-make-chat-prompt "Hello world"
                                                    :context "context"
                                                    :examples (list (cons "input1" "output1")
                                                                    (cons "input2" "output2"))))
           :openai-stream (:model "model"
                                  :instructions "context\nHere are 2 examples of how to respond:\n\nUser: input1\nAssistant: output1\nUser: input2\nAssistant: output2"
                                  :input [(:role "user" :content "Hello world")]
                                  :include ["reasoning.encrypted_content"]
                                  :store :false
                                  :stream t)
           :gemini (:system_instruction
                    (:parts (:text "context\nExamples of how you should respond follow.\nUser: input1\nAssistant: output1\nUser: input2\nAssistant: output2"))
                    :contents [(:role "user" :parts [(:text "Hello world")])])
           :ollama (:model "model"
                           :messages [(:role "system" :content "context\nExamples of how you should respond follow.\nUser: input1\nAssistant: output1\nUser: input2\nAssistant: output2")
                                      (:role "user" :content "Hello world")]
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user" :content [(:type "text" :text "Hello world")])]
                           :system "context\nHere are 2 examples of how to respond:\n\nUser: input1\nAssistant: output1\nUser: input2\nAssistant: output2"
                           :stream :false))
    (:name "Request with conversation"
           :prompt (lambda () (llm-make-chat-prompt '("Hello world" "Hello human" "I am user!")))
           :openai (:model "model"
                           :input [(:role "user" :content "Hello world")
                                   (:role "assistant" :content "Hello human")
                                   (:role "user" :content "I am user!")]
                           :store :false
                           :stream :false
                           :include ["reasoning.encrypted_content"])
           :gemini (:contents [(:role "user" :parts [(:text "Hello world")])
                               (:role "model" :parts [(:text "Hello human")])
                               (:role "user" :parts [(:text "I am user!")])])
           :ollama (:model "model"
                           :messages [(:role "user" :content "Hello world")
                                      (:role "assistant" :content "Hello human")
                                      (:role "user" :content "I am user!")]
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user" :content [(:type "text" :text "Hello world")])
                                      (:role "assistant" :content [(:type "text" :text "Hello human")])
                                      (:role "user" :content [(:type "text" :text "I am user!")])]
                           :stream :false))
    (:name "Request with image"
           :prompt (lambda () (llm-make-chat-prompt
                               (make-llm-multipart
                                :parts (list "What is this?"
                                             (make-llm-media :mime-type "image/png"
                                                             :data "image data")))))
           :openai (:model "model"
                           :input [(:role "user" :content [(:type "input_text" :text "What is this?")
                                                           (:type "input_image" :image_url "data:image/png;base64,aW1hZ2UgZGF0YQ==")])]
                           :store :false
                           :stream :false
                           :include ["reasoning.encrypted_content"])
           :gemini (:contents
                    [(:role
                      "user"
                      :parts [(:text "What is this?")
                              (:inline_data (:mime_type "image/png"
                                                        :data "aW1hZ2UgZGF0YQ=="))])])
           :ollama (:model "model"
                           :messages [(:role "user"
                                             :content
                                             "What is this?"
                                             :images ["aW1hZ2UgZGF0YQ=="])]
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user"
                                             :content
                                             [(:type "text" :text "What is this?")
                                              (:type "image" :source (:type "base64" :media_type "image/png" :data "aW1hZ2UgZGF0YQ=="))])]
                           :stream :false))
    (:name "Request with audio"
           :prompt (lambda () (llm-make-chat-prompt
                               (llm-make-multipart
                                "Transcribe this."
                                (make-llm-media :mime-type "audio/wav"
                                                :data "audio data"))))
           :gemini (:contents
                    [(:role
                      "user"
                      :parts [(:text "Transcribe this.")
                              (:inline_data (:mime_type "audio/wav"
                                                        :data "YXVkaW8gZGF0YQ=="))])])
           :ollama (:model "model"
                           :messages [(:role "user"
                                             :content "Transcribe this."
                                             :images ["YXVkaW8gZGF0YQ=="])]
                           :stream :false))
    (:name "Request with tools"
           :prompt (lambda () (llm-make-chat-prompt
                               "Hello world"
                               :tools (list (llm-make-tool
                                             :name "func"
                                             :description "desc"
                                             :args '((:name "arg1" :description "desc1" :type string)
                                                     (:name "arg2" :description "desc2" :type integer :optional t))))
                               :tool-options (make-llm-tool-options
                                              :tool-choice "func")))
           :openai
           (:model "model"
                   :input [(:role "user" :content "Hello world")]
                   :tools [(:type "function"
                                  :name "func"
                                  :description "desc"
                                  :parameters
                                  (:type "object"
                                         :properties
                                         (:arg1 (:description "desc1" :type "string")
                                                :arg2 (:description "desc2" :type "integer"))
                                         :required ["arg1"]))]
                   :tool_choice (:function (:name "func") :type "function")
                   :store :false
                   :stream :false
                   :include ["reasoning.encrypted_content"])
           :gemini
           (:contents [(:role "user" :parts [(:text "Hello world")])]
                      :tools [(:function_declarations
                               [(:name "func"
                                       :description "desc"
                                       :parameters
                                       (:type "object"
                                              :properties
                                              (:arg1 (:description "desc1" :type "string")
                                                     :arg2 (:description "desc2" :type "integer"))
                                              :required ["arg1"]))])]
                      :toolConfig (:functionCallingConfig
                                   (:mode "ANY"
                                          :allowedFunctionNames ["func"])))
           :ollama (:model "model"
                           :messages [(:role "user" :content "Hello world")]
                           :tools
                           [(:type "function"
                                   :function
                                   (:name "func"
                                          :description "desc"
                                          :parameters
                                          (:type "object"
                                                 :properties
                                                 (:arg1 (:description "desc1" :type "string")
                                                        :arg2 (:description "desc2" :type "integer"))
                                                 :required ["arg1"])))]
                           :stream :false)
           :claude (:model "model"
                           :max_tokens 8192
                           :messages [(:role "user" :content [(:type "text" :text "Hello world")])]
                           :tools
                           [(:name "func"
                                   :description "desc"
                                   :input_schema
                                   (:type "object"
                                          :properties
                                          (:arg1 (:description "desc1" :type "string")
                                                 :arg2 (:description "desc2" :type "integer"))
                                          :required ["arg1"]))]
                           :tool_choice (:type "tool"
                                               :name "func")
                           :stream :false)))
  "A list of tests for `llm-provider-chat-request'.")

(ert-deftest llm-test-requests ()
  (dolist (test llm-test-chat-requests-to-responses)
    (dolist (provider '(openai gemini ollama claude))
      (dolist (variation (list nil 'stream))
        (when-let*
            ((plist-key (intern (format ":%s%s" provider (if variation "-stream" ""))))
             (expected-stream (plist-get test plist-key))
             (response (llm-provider-chat-request
                        (funcall (intern (format "make-llm-%s" provider))
                                 :chat-model "model")
                        (funcall (plist-get test :prompt))
                        (eq variation 'stream))))
          (ert-info ((format "Testing %s for model %s (%s)"
                             (plist-get test :name)
                             provider
                             (if variation "stream" "normal")))
            (should (equal (llm-test-normalize expected-stream)
                           (llm-test-normalize response)))))))))

(ert-deftest llm-test-chat-token-limit-openai ()
  (cl-flet* ((token-limit-for (model)
               (llm-chat-token-limit (make-llm-openai :chat-model model)))
             (should-have-token-limit (model limit)
               (ert-info ((format "Testing %s" model))
                 (should (equal limit (token-limit-for model))))))
    ;; From https://platform.openai.com/docs/models/gpt-3-5
    (should-have-token-limit "gpt-5.2" 400000)
    (should-have-token-limit "unknown" 128000)))

(ert-deftest llm-test-url-various-compatible ()
  (dolist (func '(make-llm-openai-compatible make-llm-openai-responses-api-compatible))
    (ert-info ((format "Testing %s" func))
      (should (equal "https://foo/embeddings"
                     (llm-provider-embedding-url (funcall func :url "https://foo"))))))
  (should (equal "https://foo/responses"
                 (llm-provider-chat-url (make-llm-openai-responses-api-compatible
                                         :url "https://foo"))))
  (should (equal "https://foo/chat/completions"
                 (llm-provider-chat-url (make-llm-openai-compatible
                                         :url "https://foo")))))

(ert-deftest llm-test-capabilities-openai-various-compatible ()
  (dolist (func '(make-llm-openai-compatible make-llm-openai-responses-api-compatible))
    (ert-info ((format "Testing %s" func))
      (should-not (member 'tool-use (llm-capabilities (funcall func :chat-model "llama-3"))))
      (should (member 'tool-use (llm-capabilities (funcall func :chat-model "llama-3.1"))))
      (should-not (member 'embeddings (llm-capabilities (funcall func :chat-model "llama-3"))))
      (should (member 'audio-input
                      (llm-capabilities
                       (funcall func
                                :chat-model "gemma-4-E4B-it-MLX-8bit"))))
      (should (member 'audio-input
                      (llm-capabilities
                       (funcall func
                                :chat-model "gemma-4-12B-it-8bit"))))
      (should-not (member 'audio-input
                          (llm-capabilities
                           (funcall func
                                    :chat-model "gemma-4-26b-a4b-it-4bit")))))))

(ert-deftest llm-test-openai-compatible-audio-input ()
  (let ((request
          (llm-provider-chat-request
           (make-llm-openai-compatible :chat-model "model")
           (llm-make-chat-prompt
            (llm-make-multipart
             "Transcribe this."
             (make-llm-media :mime-type "audio/wav"
                             :data "audio data")))
           nil)))
    (should
     (equal
      (plist-get request :messages)
      [(:role "user"
              :content
              [(:type "text" :text "Transcribe this.")
               (:type "input_audio"
                      :input_audio
                      (:data "YXVkaW8gZGF0YQ==" :format "wav"))])]))))

(ert-deftest llm-test-openai-responses-api-compatible-audio-input ()
  (let ((request
          (llm-provider-chat-request
           (make-llm-openai-responses-api-compatible :chat-model "model")
           (llm-make-chat-prompt
            (llm-make-multipart
             "Transcribe this."
             (make-llm-media :mime-type "audio/wav"
                             :data "audio data")))
           nil)))
    (should
     (equal
      (plist-get request :input)
      [(:role "user"
              :content
              [(:type "input_text" :text "Transcribe this.")
               (:type "input_audio"
                      :audio_url "data:audio/wav;base64,YXVkaW8gZGF0YQ==")])]))))

(ert-deftest llm-test-openai-compatible-rejects-unsupported-audio-input ()
  (should-error
   (llm-provider-chat-request
    (make-llm-openai-compatible :chat-model "model")
    (llm-make-chat-prompt
     (llm-make-multipart
      "Transcribe this."
      (make-llm-media :mime-type "audio/flac" :data "audio data")))
    nil)
   :type 'llm-not-supported))

(ert-deftest llm-test-openai-compatible-streaming-content-and-reasoning ()
  (let* (outputs
         (handler
          (cdr
           (llm-provider-streaming-media-handler
            (make-llm-openai-compatible :chat-model "model")
            (lambda (output) (push output outputs))
            #'ignore)))
         (message-handler (alist-get 'message
                                     (oref handler events))))
    (funcall message-handler
             (plz-event-source-event
              :data "{\"choices\":[{\"delta\":{\"reasoning_content\":\"Think\"}}]}"))
    (funcall message-handler
             (plz-event-source-event
              :data "{\"choices\":[{\"delta\":{\"content\":\"Answer\"}}]}"))
    (should
     (equal (nreverse outputs)
            '((:reasoning "Think")
              (:text "Answer"))))))

(ert-deftest llm-test-chat-token-limit-gemini ()
  (should (= 1048576 (llm-chat-token-limit (make-llm-gemini))))
  (should (= 1048576 (llm-chat-token-limit
                      (make-llm-gemini :chat-model "gemini-3-flash"))))
  (should (= 128000 (llm-chat-token-limit
                     (make-llm-vertex :chat-model "unknown")))))

(ert-deftest llm-test-capabilities-gemini ()
  (should-not (member 'tool-use (llm-capabilities (make-llm-gemini :chat-model "llama-3"))))
  (should (member 'tool-use (llm-capabilities (make-llm-gemini :chat-model "gemini-3-pro")))))

(ert-deftest llm-test-chat-token-limit-vertex ()
  ;; The default is Gemini 2.5 Pro, which has a token limit of 1048576.
  (should (= 1048576 (llm-chat-token-limit (make-llm-vertex))))
  (should (= 1048576 (llm-chat-token-limit
                      (make-llm-gemini :chat-model "gemini-3-flash"))))
  (should (= 128000 (llm-chat-token-limit
                     (make-llm-vertex :chat-model "unknown")))))

(ert-deftest llm-test-chat-token-limit-ollama ()
  ;; The code is straightforward, so no need to test all the models.
  (should (= 8192 (llm-chat-token-limit
                   (make-llm-ollama :chat-model "mistral:latest"))))
  (should (= 128000 (llm-chat-token-limit
                     (make-llm-vertex :chat-model "llama3.1-8b"))))
  (should (= 2048 (llm-chat-token-limit
                   (make-llm-ollama :chat-model "unknown")))))

(ert-deftest llm-test-chat-token-limit-gpt4all ()
  ;; The code is straightforward, so no need to test all the models.
  (should (= 8192 (llm-chat-token-limit
                   (make-llm-gpt4all :chat-model "Mistral")))))

(ert-deftest llm-test-ollama-tool-use-capabilities ()
  ;; tests subject to change as models may get function calling
  (cl-flet ((has-fc (model)
              (member 'tool-use (llm-capabilities (make-llm-ollama :chat-model model)))))
    (should (has-fc "llama3.1"))
    (should (has-fc "llama3.1:8b-instruct-q8_0"))
    (should (has-fc "mistral"))
    (should-not (has-fc "gemma"))
    (should-not (has-fc "gemma2"))
    (should-not (has-fc "llama2"))
    (should-not (has-fc "llama"))
    (should-not (has-fc "unknown"))))

(ert-deftest llm-test-ollama-audio-input-capabilities ()
  (should (member 'audio-input
                  (llm-capabilities
                   (make-llm-ollama :chat-model "gemma4:e4b"))))
  (should (member 'audio-input
                  (llm-capabilities
                   (make-llm-ollama :chat-model "gemma4:12b"))))
  (should-not (member 'audio-input
                      (llm-capabilities
                       (make-llm-ollama :chat-model "gemma4:26b")))))

(ert-deftest llm-test-ollama-audio-input ()
  (let ((request
          (llm-provider-chat-request
           (make-llm-ollama :chat-model "gemma4:e4b")
           (llm-make-chat-prompt
            (llm-make-multipart
             "Transcribe this."
             (make-llm-media :mime-type "audio/wav"
                             :data "audio data")))
           nil)))
    (should
     (equal
      request
      '(:messages
        [(:role "user"
                :content "Transcribe this."
                ;; This really is how Ollama expects audio data to be sent.
                :images ["YXVkaW8gZGF0YQ=="])]
        :model "gemma4:e4b"
        :stream :false)))))

(ert-deftest llm-test-ollama-does-not-restrict-media-format ()
  (let ((request
          (llm-provider-chat-request
           (make-llm-ollama :chat-model "gemma4:e4b")
           (llm-make-chat-prompt
            (llm-make-multipart
             "Transcribe this."
             (make-llm-media :mime-type "audio/mpeg" :data "audio data")))
           nil)))
    (should
     (equal
      (plist-get (aref (plist-get request :messages) 0) :images)
      ["YXVkaW8gZGF0YQ=="]))))

(ert-deftest llm-test-ollama-embedding-capabilities ()
  ;; tests subject to change as models may get function calling
  (cl-flet ((has-emb (model)
              (member 'embeddings
                      (llm-capabilities (make-llm-ollama :embedding-model model
                                                         :chat-model "mistral")))))
    (should-not (has-emb "llama3.1"))
    (should-not (has-emb "mistral"))
    (should (has-emb "nomic-embed-text"))
    (should (has-emb "mxbai-embed-large"))
    (should-not (has-emb "mxbai-embed-small"))
    (should-not (has-emb "unknown"))
    (should-not (has-emb nil))))

(provide 'llm-test)
;;; llm-test.el ends here
