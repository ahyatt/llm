;;; llm.el --- Interface to pluggable llm backends -*- lexical-binding: t; byte-compile-docstring-max-column: 200 -*-

;; Copyright (c) 2023-2026  Free Software Foundation, Inc.

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Homepage: https://github.com/ahyatt/llm
;; Package-Requires: ((emacs "28.1") (plz "0.8") (plz-event-source "0.1.1") (plz-media-type "0.2.1") (compat "29.1"))
;; Package-Version: 0.34.2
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
;; This file defines a generic interface for LLMs (large language models), and
;; functionality they can provide.  Not all LLMs will support all of these, but
;; programs that want to integrate with LLMs can code against the interface, and
;; users can then choose the LLMs they want to use.  It's advisable to have the
;; possibility of using multiple LLMs when that make sense for different
;; functionality.
;;
;; Users should require this module and then the module of the LLM they want to
;; use.
;;
;; Not all LLMs might be able to do everything, so clients need to catch any
;; signals thrown with symbol `not-implemented', and surface an error to the
;; user that the LLM they have chosen cannot be used for that functionality.

;;; Code:

(require 'cl-lib)

(defgroup llm nil
  "Interface to pluggable llm backends."
  :group 'external)

(defcustom llm-warn-on-nonfree t
  "Whether to issue a warning when using a non-free LLM."
  :type 'boolean)

(defcustom llm-log nil
  "Whether to log messages to the llm module.
Logs will be in the buffer *llm log*.  This should only be used
for debugging, because the log buffer will grow without bound."
  :type 'boolean)

(defun llm--warn-on-nonfree (name tos)

  "Issue a warning if `llm-warn-on-nonfree' is non-nil.
NAME is the human readable name of the LLM (e.g \"Open AI\").

TOS is the URL of the terms of service for the LLM.

All non-free LLMs should call this function on each llm function
invocation."
  (when llm-warn-on-nonfree
    (lwarn 'llm :warning "%s API is not free software, and your freedom to use it is restricted.
See %s for the details on the restrictions on use." name tos)))

(cl-defstruct llm-chat-prompt
  "This stores all the information needed for a structured chat prompt.

Use of this directly is deprecated, instead use `llm-make-chat-prompt'."
  context examples interactions tools temperature max-tokens response-format
  reasoning non-standard-params tool-options
  pre-request-hook storage-kv)

(cl-defstruct llm-tool-options
  "Contains standarized options for tool use.

TOOL-CHOICE is a symbol that indicates how tools are chosen, or a string
tool name.  It can be `none' (no tools are used), `auto' (the LLM
chooses whether to use a tool), or `any' (the LLM must call one of the
tools), or the string name of a tool, to force the use of that tool.

Not all providers can force a particular tool use."
  (tool-choice 'auto))

(cl-defstruct llm-chat-prompt-interaction
  "This defines a single interaction given as part of a chat prompt.
ROLE can be a symbol, of either `user', `assistant', or `tool-results'.

CONTENT is the content of the interaction.  It should be either
string, an `llm-multipart' object or a list of function calls.

TOOL-RESULTS is a list of structs of type
`llm-chat-prompt-tool-result', which is only populated
if `role' is `tool-results'.  It stores the results of the function
calls.

MULTI-TURN-PLIST is a plist of model-specific information about
multi-turn interactions.  Because it model-specific, all keys are
assumed to be unique to the provider or model."
  role content tool-results multi-turn-plist)

(cl-defstruct llm-chat-prompt-tool-result
  "This defines the result from a tool use.

CALL-ID is an ID for this function call, if available.

TOOL-NAME is the name of the tool.  This is required.

RESULT is the result of the tool use.  This is required."
  call-id tool-name result)

(cl-defstruct llm-tool
  "This is a struct for a single tool available to the LLM.

All fields are required.

FUNCTION is a function to call.  The first argument for FUNCTION should
take a callback that should be called back with the result, if ASYNC is
non-nil.  The other arguments correspond to the arguments defined in the
tool.

NAME is a human readable name of the function.

DESCRIPTION is a human readable description of the function.

ARGS is a list of plists, each plist having the keys `:name', `:type',
`:description', and `:optional'.  `:type' is a symbol, and the same set
of types as in `RESPONSE-FORMAT' arg in `llm-make-chat-prompt':
`string', `integer', `boolean', `float', or `array'.  There can be an
`:enum' field as well, with a vector of possible values.

ASYNC, if non-nil, means the function will be passed a callback which
takes the return value, otherwise the callback is not passed, and the
function's return value will be used."
  function
  name
  description
  args
  async)

(cl-defstruct llm-media
  "Contains media that can be sent as part of an interaction.

MIME-TYPE is a string containing the mime type of the media.  Not all
MIME types are accepted by all providers.

DATA is a (binary) string containing the data.  The string should use
unibyte encoding.

This should only be used if the `image-input' or `audio-input' or
`pdf-input' capability is available, as indicated by `llm-capabilities'."
  mime-type data)

(defun llm--image-to-media (image)
  "Convert an IMAGE object to an `llm-media' object."
  (make-llm-media
   :mime-type (pcase (image-property image :type)
                ('svg "image/svg+xml")
                ('webp "image/webp")
                ('png "image/png")
                ('gif "image/gif")
                ('tiff "image/tiff")
                ('jpeg "image/jpeg")
                ('xpm "image/x-xpixmap")
                ('xbm "image/x-xbitmap"))
   :data (if-let* ((data (image-property image :data))) data
           (with-temp-buffer
             (set-buffer-multibyte nil)
             (insert-file-contents-literally (image-property image :file))
             (buffer-string)))))

(cl-defstruct llm-multipart
  "A multipart message that can contain both text and media.

PARTS is a list of the parts of the interaction.  Each element
should be either a string for text, or a `llm-media' object for
media.

Note that this includes the special case where there are multiple
text parts and no media parts, although this case is only
supported by some providers.  For example, this can be used to
send instructions and code blocks separately."
  parts)

(defun llm-make-multipart (&rest parts)
  "Create a multipart message from the arguments PARTS.

Each argument should be either a string, image object or an
`llm-media' object.  The arguments are combined into a single
multipart message."
  (make-llm-multipart
   :parts (mapcar (lambda (part)
                    (if (and (fboundp 'imagep) (imagep part))
                        (llm--image-to-media part)
                      part))
                  parts)))

(cl-defstruct llm-question
  "A base type for all questions.

NAME is a symbol, and will be used as a key in the response alist.

INSTRUCTIONS is a string instruction on how the question should be decided."
  name instructions)

(cl-defstruct (llm-question-choice (:include llm-question))
  "A question to decide on.

CHOICES in an alist of symbol and string description, enumerating the
possible choices that will be evaluated."
  choices)

(cl-defstruct (llm-question-bool (:include llm-question))
  "A question to decide on, with a boolean answer.

TRUE-DESCRIPTION and FALSE-DESCRIPTION are descriptions of what true or
false means; but the `instructions' slot can also be used for this same
information.  These are optional in some APIs but not in all, so they
should be considered required here."
  true-description false-description)

(cl-defstruct (llm-question-score (:include llm-question))
  "A question to decide on, given ordered criteria (lowest to highest on
some scale).

SCALE is a list of strings that are ordered according to some criteria."
  scale)

(cl-defstruct llm-decision
  "A base type for types of LLM decisions.

CONFIDENCE is the confidence in the answer, which, for boolean
questions is assumed the answer of it being true.  It is a floating
point number between 0 and 1."
  confidence)

(cl-defstruct (llm-decision-choice (:include llm-decision))
  "The choice decision information.
CHOICE is a single value corresponding to one of the `choices' in
struct `llm-question-choice'.

CHOICE-PROBABILITIES is an alist of the `criteria' keys in struct
`llm-question-choice' to a floating point probability."
  choice probabilities)

(cl-defstruct (llm-decision-bool (:include llm-decision))
  "The answer for boolean decisions.

This has only the probability of the answer being true.")

(cl-defstruct (llm-decision-score (:include llm-decision))
  "The score decision information.

The SCORE represents the index on the original ordinal input criteria,
but is a floating point somewhere on the scale of 0 to one less than the
length of the original `criteria' slot in `llm-question-score'."
  score probabilities)

(cl-defun llm--log (type &key provider prompt msg)
  "Log a MSG of TYPE, given PROVIDER, PROMPT, and MSG.
These are all optional, each one should be the normal meaning of
this variable in this library.  TYPE can be one of `api-send',
`api-receive-parial', `api-receive-complete', `api-error', or
`prompt-append'."
  (when llm-log
    (with-current-buffer (get-buffer-create "*llm log*")
      (goto-char (point-max))
      (let ((marker (make-marker)))
        (set-marker marker (point))
        (insert (format "[%s] %s\n\n"
                        (format-time-string "%Y-%m-%d %H:%M:%S")
                        (pcase type
                          ('api-send (format
                                      "[Emacs --> %s]:\n%s"
                                      (llm-name provider)
                                      (llm-chat-prompt-to-text prompt)))
                          ('api-receive-partial
                           (format "[%s --> Emacs] (partial): %s"
                                   (llm-name provider)
                                   msg))
                          ('api-receive
                           (format "[%s --> Emacs]: %s"
                                   (llm-name provider) msg))
                          ('api-error "[Error]: %s" msg)
                          ('api-funcall "[%s execution] %s" msg)
                          ('prompt-append (format "[Append to conversation]: %s"
                                                  msg)))))))))

(defun llm-make-simple-chat-prompt (text)
  "Create a `llm-chat-prompt' with TEXT sent to the LLM provider.
This is a helper function for when you just need to send text to
an LLM, and don't need the more advanced features that the
`llm-chat-prompt' struct makes available.

This is deprecated, and you should use `llm-make-chat-prompt'
instead."
  (llm-make-chat-prompt text))

(cl-defun llm-make-tool (&key function name description args async &allow-other-keys)
  "Create a `llm-tool' struct with FUNCTION, NAME, DESCRIPTION, ARGS, and ASYNC."
  (make-llm-tool :function function
                 :name name
                 :description description
                 :args args
                 :async async))

(cl-defun llm-make-chat-prompt (content &key context examples tools tool-options
                                        temperature max-tokens response-format
                                        reasoning non-standard-params
                                        pre-request-hook)
  "Create a `llm-chat-prompt' with CONTENT sent to the LLM provider.

This is the most correct and easy way to create an
`llm-chat-prompt', and should suffice for almost all uses.

Note that this should be called just once per interactive session
with an LLM, and the prompt re-used for all subsequent
interactions.  The reason for this is that some LLMs may store
data about previous interactions in opaque ways, so they can only
be populated once.  Therefore, if PREVIOUS-INTERACTIONS is
populated, a best effort is made to do something reasonable, but
it may not be quite the same on all providers as the prompt
mutating in terms of an actual conversation.

CONTENT is the latest user input to the LLM, the thing to be
responded to, in form of a string containing text or an
`llm-multipart' object containing both text and media.  This is
required.  This can also be a list, in which case it represents
the chat history, starting with the user's initial chat, followed
by the response, and so on.  If it is a list, it MUST be an odd
number, since the presumption is that it ends with the user's
latest input to the LLM.

CONTEXT is a string given to the LLM as context for the entire
interaction, such as instructions to the LLM on how to reply,
persona, information on the user, or anything else that applies
to the chat as a whole.  This is optional.

EXAMPLES is a list of conses, where the car is an example
inputs, and cdr is the corresponding example outputs.  This is optional.

TOOLS is a list of `llm-tool' structs.  These may be
called IF the LLM supports them.  If the LLM does not support
them, a `not-implemented' signal will be thrown.  This is
optional.  When this is given, the LLM will either call the
function or return text as normal, depending on what the LLM
decides.

TOOL-OPTIONS is a `llm-tool-options' struct, which can be used for
setting whether tool callins is allowed or not or forcing a tool call to
be used.  This is useful because some models work best when the same
tools are in all the requests in a conversation, but the program wants
to have some control over how they are called.  LLMs typically have some
variablility in what tool options can be used, so not all can support
every option.

TEMPERATURE is a floating point number with a minimum of 0, and
maximum of 1, which controls how predictable the result is, with
0 being the most predicatable, and 1 being the most creative.
This is not required.

MAX-TOKENS is the maximum number of tokens to generate.  This is optional.

If RESPONSE-FORMAT is `json' (the currently only accepted symbol), we
will attempt to force ouput to fit the format.  This should not be used
with function calling.  If this is set the instructions to the LLM
should tell the model about the format, for example with JSON format by
including examples or describing the schema.  This can also be a
structure defining the JSON schema, which will be passed directly to
`json-serialize', following the JSON schema rules (see
http://json-schema.org).  The structure is plist that can be
either `(:type <type> <additional-properties...>)', or in the case of
enums `(:enum [val1 val2 ... valn])'.  All types and values used as the
values in plists and vectors should be strings, not symbols.  LLMs will
often require the top-level schema passed in to be an object: `(:type
\"object\" :properties (:val <schema> :other-val <other-schema>)
:required [\"val\" \"other-val\"])'.  Often, all properties must be
required.  Arrays can be specified with `(:type \"array\" :items
<schema>)'.

CONTEXT, EXAMPLES, FUNCTIONS, TEMPERATURE, and MAX-TOKENS are
usually turned into part of the interaction, and if so, they will
be put in the first interaction of the prompt (before anything in
PREVIOUS-INTERACTIONS).

REASONING controls the reasoning (also called thinking) the model does.
This generally enables a separate step of thinking about the answer
which is different from the answer, and will be returned either not at
all (if MULTIPART is false) or with the `:reasoning' key if MULTIPART is
true. This can be nil (whatever the default for the provider is),
`none', `light', `medium', and `maximum'. The settings will have
different exact effects per providers, but for providers that allow
control over the thinking tokens, `light' will result in a small number
of tokens used for thinking, `medium' would use half the maximum, and
`maximum' would use the maximum tokens.

NON-STANDARD-PARAMS is an alist of other options that the provider may
or may not know how to handle.  These are expected to be provider
specific.  Don't use this if you want the prompt to be used amongst
different providers, because it is likely to cause a request error.  The
cars of the alist are strings and the cdrs can be strings, numbers or
vectors (if a list).  This is optional.

PRE-REQUEST-HOOK is a list of functions, each taking a prompt argument,
that will be run before any chat request."
  (unless content
    (signal 'llm-invalid-argument '("CONTENT is required")))
  (when (and (listp content) (zerop (mod (length content) 2)))
    (signal 'llm-invalid-argument '("CONTENT, as a list, must have an odd number of elements")))
  (make-llm-chat-prompt
   :context context
   :examples examples
   :interactions (seq-map-indexed (lambda (s i)
                                    (make-llm-chat-prompt-interaction
                                     :role (if (zerop (mod i 2)) 'user 'assistant)
                                     :content s))
                                  (if (listp content) content (list content)))
   :tools tools
   :tool-options tool-options
   :temperature temperature
   :max-tokens max-tokens
   :response-format response-format
   :reasoning reasoning
   :non-standard-params non-standard-params
   :pre-request-hook pre-request-hook))

(defun llm-chat-prompt-append-response (prompt response &optional role)
  "Append a new RESPONSE to PROMPT, to continue a conversation.
ROLE default to `user', which should almost always be what is needed."
  (setf (llm-chat-prompt-interactions prompt)
        (append (llm-chat-prompt-interactions prompt)
                (list (make-llm-chat-prompt-interaction :role (or role 'user)
                                                        :content response)))))

(cl-defgeneric llm-nonfree-message-info (provider)
  "If PROVIDER is non-free, return info for a warning.
This should be the string URL of the terms of service.

If the LLM is free and has no restrictions on use, this should
return nil.  Since this function already returns nil, there is no
need to override it."
  (ignore provider)
  nil)

(cl-defgeneric llm-chat (provider prompt &optional multi-output)
  "Return a response to PROMPT from PROVIDER.
PROMPT is a `llm-chat-prompt'.

The response is a string response by the LLM when functions are
not called.  If functions are called, the response is a list of
conses of the function named called (as a symbol), and the
corresponding result from calling it.

The prompt's interactions list will be updated to encode the
conversation so far.

If MULTI-OUTPUT is non-nil the response is a plist with the possible
keys: `text' (textual output), `reasoning' (reasoning that accompanies
the output), `input-tokens' (the number of tokens in the input to the
LLM), `output-tokens' (the number of tokens in the output of the LLM),
`tool-uses' (a list of plists with tool `:name' and `:args'), and
`tool-results' (an alist of results of a calling tools)"
  (ignore provider prompt multi-output)
  (signal 'not-implemented nil))

(defmacro llm-chat--once (prompt actionsym &rest body)
  "Execute an action if it has not been executed before for the given run.

This tests against the number of interactions in PROMPT and ACTIONSYM,
forming them into a key that we test for."
  (declare (indent 2) (debug t))
  (let ((promptsym (gensym "prompt")))
    `(let* ((,promptsym ,prompt)
            (key (format "llm-once-%s-%d" ,actionsym (length (llm-chat-prompt-interactions ,promptsym)))))
       (unless (gethash key (llm-chat-prompt-storage-kv ,promptsym))
         ,@body
         (puthash key t (llm-chat-prompt-storage-kv ,promptsym))))))

(cl-defmethod llm-chat ((_ (eql nil)) _ &optional _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-chat :before (provider prompt &optional _)
  "Issue a warning if the LLM is non-free, and run pre-request hooks."
  (llm-chat--once prompt 'setup
    (when-let* ((info (llm-nonfree-message-info provider)))
      (llm--warn-on-nonfree (llm-name provider) info))
    (when (and provider (llm-chat-prompt-p prompt))
      (mapc (lambda (hook)
              (funcall hook prompt))
            (llm-chat-prompt-pre-request-hook prompt))
      (llm--log 'api-send :provider provider :prompt prompt))))

(cl-defmethod llm-chat :around (provider _ &optional _)
  "Log the input to llm-chat and execute hooks."
  (let ((result (cl-call-next-method)))
    (when (stringp result)
      (llm--log 'api-receive :provider provider :msg result))
    result))

(cl-defgeneric llm-chat-async (provider prompt response-callback error-callback &optional multi-output)
  "Call RESPONSE-CALLBACK with a response to PROMPT from PROVIDER.

The response is a string response by the LLM when functions are
not called.  If functions are called, the response is a list of
conses of the function named called (as a symbol), and the
corresponding result from calling it.

PROMPT is a `llm-chat-prompt'.

RESPONSE-CALLBACK receives the final text.

ERROR-CALLBACK receives the error response.

If MULTI-OUTPUT is non-nil the response is a plist with the possible
keys: `text' (textual output), `reasoning' (reasoning that accompanies
the output) `tool-uses' (a list of plists with tool `:name' and
`:args'), and `tool-results' (an alist of results of a calling tools)

The prompt's interactions list will be updated to encode the
conversation so far.

This returns an object representing the async request, which can
be passed to `llm-cancel-request'."
  ;; By default, you can turn a streaming call into an async call, so we can
  ;; fall back to streaming if async is not populated.
  ;; However, first, we don't want to log twice, so let's delete the last log so that llm-chat-streaming will
  ;;
  ;; We use `apply' here in case `llm-chat-streaming' is older and doesn't
  ;; support the multi-output argument.
  (apply #'llm-chat-streaming
         provider prompt
         ;; Do nothing on partial callback
         nil
         (lambda (text)
           (funcall response-callback text))
         (lambda (err msg) (funcall error-callback err msg))
         multi-output))

(cl-defmethod llm-chat-async :before (provider prompt _ _ &optional _)
  "Issue a warning if the LLM is non-free, and run pre-request hooks."
  (llm-chat--once prompt 'setup
    (when-let* ((info (llm-nonfree-message-info provider)))
      (llm--warn-on-nonfree (llm-name provider) info))
    (when (and provider (llm-chat-prompt-p prompt))
      (mapc (lambda (hook)
              (funcall hook prompt))
            (llm-chat-prompt-pre-request-hook prompt))
      (llm--log 'api-send :provider provider :prompt prompt))))

(cl-defmethod llm-chat-async :around (provider prompt response-callback error-callback &optional multi-output)
  "Log the input to llm-chat-async."
  (let* ((new-response-callback (lambda (response)
                                  (llm--log 'api-receive :provider provider :msg response)
                                  (let ((llm-log nil))
                                    (funcall response-callback response))))
         (new-error-callback (lambda (type err)
                               (llm--log 'api-error :provider provider
                                         :msg (format "Error type: %s, message: %s" type err))
                               (let ((llm-log nil))
                                 (funcall error-callback type err))))
         (result (cl-call-next-method provider prompt
                                      new-response-callback
                                      new-error-callback
                                      multi-output)))
    result))

(cl-defgeneric llm-chat-streaming (provider prompt partial-callback response-callback error-callback &optional multi-output)
  "Stream a response to PROMPT from PROVIDER.
PROMPT is a `llm-chat-prompt'.

The response is a string response by the LLM when functions are
not called.  If functions are called, the response is a list of
conses of the function named called (as a symbol), and the
corresponding result from calling it.

PARTIAL-CALLBACK is called with the output of the string response
as it is built up.  The callback is called with the entire
response that has been received, as it is streamed back.  It is
not guaranteed to be called with the complete response before
RESPONSE-CALLBACK is called.  This can be nil, so that
implementations can just define this method which can be called
by `llm-chat-async', but with a nil value here to never get
partial callbacks.

RESPONSE-CALLBACK receives the each piece of the string response.
It is called once after the response has been completed, with the
final text.

ERROR-CALLBACK receives the error response.

If MULTI-OUTPUT is non-nil the response is a plist with the possible
keys: `text' (textual output), `reasoning' (reasoning that accompanies
the output) `tool-uses' (a list of plists with tool `:name' and
`:args'), and `tool-results' (an alist of results of a calling tools)

The prompt's interactions list will be updated to encode the
conversation so far.

This returns an object representing the async request, which can
be passed to `llm-cancel-request'."
  (ignore provider prompt partial-callback response-callback error-callback multi-output)
  (signal 'not-implemented nil))

(cl-defmethod llm-chat-streaming ((_ (eql nil)) _ _ _ _ &optional _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-chat-streaming :before (provider prompt _ _ _ &optional _)
  "Issue a warning if the LLM is non-free and run pre-request hooks."
  (llm-chat--once prompt 'setup
    (when-let* ((info (llm-nonfree-message-info provider)))
      (llm--warn-on-nonfree (llm-name provider) info))
    (when (and provider (llm-chat-prompt-p prompt))
      (mapc (lambda (hook)
              (funcall hook prompt))
            (llm-chat-prompt-pre-request-hook prompt))
      (llm--log 'api-send :provider provider :prompt prompt))))

(cl-defmethod llm-chat-streaming :around (provider prompt partial-callback response-callback error-callback &optional multi-output)
  "Log the input to llm-chat-async."
  ;; We need to wrap the callbacks before we set llm-log to nil.
  (let* ((new-response-callback (lambda (response)
                                  (llm--log 'api-receive :provider provider :msg response)
                                  (let ((llm-log nil))
                                    (funcall response-callback response))))
         (new-error-callback (lambda (type err)
                               (llm--log 'api-error :provider provider
                                         :msg (format "Error type: %s, message: %s" type err))
                               (let ((llm-log nil))
                                 (funcall error-callback type err))))
         (result (cl-call-next-method provider prompt partial-callback
                                      new-response-callback
                                      new-error-callback multi-output)))
    result))

(cl-defun llm-chat-streaming-to-point (provider prompt buffer point finish-callback
                                                &key processor)
  "Stream the llm output of PROMPT to POINT in BUFFER.
PROVIDER is the backend provider of the LLM functionality.
FINISH-CALLBACK is called with no arguments when the output has finished.
PROCESSOR, if provided, is a function taking (text position) that processes
the text before insertion.
This returns an object representing the async request, which can
be passed to `llm-cancel-request'."
  (with-current-buffer buffer
    (save-excursion
      (let ((start (make-marker))
            (end (make-marker)))
        (set-marker start point)
        (set-marker end point)
        (set-marker-insertion-type start nil)
        (set-marker-insertion-type end t)
        (cl-flet ((insert-text (text)
                    ;; Erase and insert the new text between the marker cons.
                    (with-current-buffer (marker-buffer start)
                      (save-excursion
                        (goto-char start)
                        (let* ((processed-text (if processor
                                                   (funcall processor text start)
                                                 text))
                               (current-text
                                (buffer-substring-no-properties start end))
                               (common-prefix
                                (fill-common-string-prefix
                                 current-text processed-text))
                               (prefix-length (length common-prefix)))
                          ;; Skip over common prefix of current text
                          ;; and new text.
                          (when (> prefix-length 0)
                            (goto-char (+ start prefix-length)))
                          (delete-region (point) end)
                          ;; Insert new text, minus common prefix.
                          (insert (substring processed-text prefix-length)))))))
          (llm-chat-streaming provider prompt
                              (lambda (text) (insert-text text))
                              (lambda (text) (insert-text text)
                                (funcall finish-callback))
                              (lambda (type msg) (signal type (list msg)))))))))

(cl-defmethod llm-chat-async ((_ (eql nil)) _ _ _ &optional _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defgeneric llm-capabilities (provider)
  "Return a list of the capabilities of PROVIDER.

This possible values are only those things that are not the bare
minimum of functionality to be included in this package, which is
non-streaming chat:

`generation': the LLM supports chat APIs.

`embeddings': the LLM can return vector embeddings of text.

`embeddings-batch': the LLM can return many vector embeddings at the same time.

`decisions': The LLM supports a decision API (for `llm-decide').

`streaming': the LLM can actually stream responses in the streaming call
for chat APIs.  Calls to `llm-chat-streaming' will work regardless even
if the LLM doesn't support streaming, it just won't have any partial
responses, so basically just operates like `llm-chat-async'.

`tool-use': the LLM can call functions.

`streaming-tool-use': The LLM can call functions when streaming.

`image-input': the LLM can accept images as input.

`pdf-input': the LLM can accept PDF documents as input.

`json-response': the LLM can be requested to return responses only in
JSON format.

`video-input': the LLM can accept video as input.

`audio-input': the LLM can accept audio as input.

`model-list': the provider can return a list of models."
  (ignore provider)
  nil)

(cl-defgeneric llm-chat-token-limit (provider)
  "Return max number of tokens that can be sent to the LLM.
For many models we know this number, but for some we don't have
enough information to know.  In those cases we return a default
value that should be a reasonable lower bound.

PROVIDER is the provider struct that would be used for a LLM
call."
  (ignore provider)
  2048)

(cl-defgeneric llm-embedding (provider string)
  "Return a vector embedding of STRING from PROVIDER."
  (ignore provider string)
  (signal 'not-implemented nil))

(cl-defmethod llm-embedding ((_ (eql nil)) _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-embedding :before (provider _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defgeneric llm-embedding-async (provider string vector-callback error-callback)
  "Calculate a vector embedding of STRING from PROVIDER.
VECTOR-CALLBACK will be called with the vector embedding.
ERROR-CALLBACK will be called in the event of an error, with an
error signal and a string message.

This returns an object representing the async request, which can
be passed to `llm-cancel-request'."
  (ignore provider string vector-callback error-callback)
  (signal 'not-implemented nil))

(cl-defmethod llm-embedding-async ((_ (eql nil)) _ _ _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-embedding-async :before (provider _ _ _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defmethod llm-batch-embeddings (provider string-list)
  "Return a list of embedding vectors of STRING-LIST.

The list of vectors is in an order corresponding to the order of
STRING-LIST.

PROVIDER is the provider struct that will be used for an LLM call."
  (ignore provider string-list)
  (signal 'not-implemented nil))

(cl-defmethod llm-batch-embeddings ((_ (eql nil)) _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-batch-embeddings :before (provider _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defmethod llm-batch-embeddings-async (provider string-list vector-callback error-callback)
  "Calculate a list of vector embeddings of STRING-LIST from PROVIDER.

VECTOR-CALLBACK will be called with the list of vector embeddings.

ERROR-CALLBACK will be called in the event of an error, with a signal
and a string message."
  (ignore provider string-list vector-callback error-callback)
  (signal 'not-implemented nil))

(cl-defmethod llm-batch-embeddings-async ((_ (eql nil)) _ _ _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defmethod llm-batch-embeddings-async :before (provider _ _ _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defgeneric llm-decide (provider questions state)
  "Decide each element of QUESTIONS.

PROVIDER is an llm provider object.

QUESTIONS is a list of `llm-question' structs.

STATE is a string that contains the information that will be used to
make a decision.

This will return an alist keyed by the name of each question, where the
exact value is determined by the type of question.  A `llm-question-choice'
question will return a `llm-decision-choice' struct.

This is a fast call all the time, although there is always the chance of
a slow call, especially with local providers that may need warming up.
When it is fast, it usually is fast enough that the user may not notice
a lag.")

(cl-defmethod llm-decide :before (provider _ _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defmethod llm-decide ((_ (eql nil)) _ _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defgeneric llm-decide-async (provider questions state success-callback error-callback)
  "Decide each element of QUESTIONS.

PROVIDER, QUESTIONS, and STATE are all the same as `llm-decide'.

SUCCESS-CALLBACK is a single-argument callback that will be called with
the result, an alist keyed by the name of each question.

ERROR-CALLBACK is a two argument callback that is called with the error
type and the error object (usually a message) in the result of an error.")

(cl-defmethod llm-decide-async :before (provider _ _ _ _)
  "Issue a warning if the LLM is non-free."
  (when-let* ((info (llm-nonfree-message-info provider)))
    (llm--warn-on-nonfree (llm-name provider) info)))

(cl-defmethod llm-decide-async ((_ (eql nil)) _ _ _ _)
  "Catch trivial configuration mistake."
  (signal 'llm-provider-unconfigured
          '("LLM provider was nil.  Please set the provider in the application you are using")))

(cl-defun llm-decide-bool (provider question context &key target-threshold)
  "Ask PROVIDER whether QUESTION is true, given CONTEXT.

Wrapper for `llm-decide' bool decisions.

If the confidence that QUESTION is true equals or exceeds
TARGET-THRESHOLD (by default 0.7), return a non-nil value, otherwise,
return nil.

CONTEXT is a string."
  (>= (llm-decision-bool-confidence
       (alist-get 'question
                  (llm-decide provider
                              (list (make-llm-question-bool
                                     :name 'question
                                     :instructions question))
                              context)))
      (or target-threshold 0.7)))

(cl-defun llm-decide-choice (provider instructions choices-alist context &key target-threshold)
  "Ask PROVIDER to choose one of CHOICES, about the CONTEXT.

INSTRUCTIONS is a string explaining how to make the choice.

CHOICES-ALIST are an alist of symbols to an explanation of their
meaning.  CONTEXT is the context that the choices will be judged
against.  The model has to have confidence of TARGET-THRESHOLD or
above (by default 0.7), and will be used to judge if the model is
sufficiently confident in the choice.

This returns either one of the symbols in the CHOICES-ALIST or nil, if
the answer could not be determined with sufficient confidence."
  (let* ((result (llm-decide
                  provider
                  (list (make-llm-question-choice
                         :name 'choice
                         :choices choices-alist
                         :instructions instructions))
                  context))
         (choice-result (alist-get 'choice result)))
    (when (>= (llm-decision-choice-confidence choice-result)
              (or target-threshold 0.7))
      (llm-decision-choice-choice choice-result))))

(cl-defun llm-decide-score (provider instructions scale context &key target-threshold)
  "Ask PROVIDER to choose a score on SCALE, given CONTEXT.

INSTRUCTIONS is a string providing information on how to evaluate the
scale against the context.

SCALE is a list strings, which are ordinal and increasing
categories (such as small, medium, large or low, medium, high).

This returns a floating point number among the SCALE, whose value can be
between 0 and the length of the scale minus 1, if the confidence meets
or exceeds TARGET-THRESHOLD (by default 0.7).  Otherwise, return nil."
  (let* ((result (llm-decide
                  provider
                  (list (make-llm-question-score
                         :name 'score
                         :instructions instructions
                         :scale scale))
                  context))
         (score-result (alist-get 'score result)))
    (when (>= (llm-decision-score-confidence score-result)
              (or target-threshold 0.7))
      (llm-decision-score-score score-result))))

(cl-defgeneric llm-count-tokens (provider string)
  "Return the number of tokens in STRING from PROVIDER.
This may be an estimate if the LLM does not provide an exact
count.  Different providers might tokenize things in different
ways."
  (ignore provider)
  (with-temp-buffer
    (insert string)
    (/ (* (count-words (point-min) (point-max)) 4) 3)))

(cl-defgeneric llm-cancel-request (request)
  "Cancel REQUEST, stopping any further communication.
REQUEST is the same object return by the async or streaming
methods."
  (ignore request)
  (lwarn 'llm :warning  "Canceling a request is not supported for this LLM."))

(cl-defmethod llm-cancel-request ((buf buffer))
  (cl-letf (((symbol-function 'url-http-async-sentinel) (lambda (_ _)))
            (kill-buffer-query-functions nil))
    (kill-buffer buf)))

(cl-defmethod llm-cancel-request ((proc process))
  (delete-process proc))

(cl-defgeneric llm-models (provider)
  "Return a list of model names for PROVIDER.
This is not asynchronous, but should be fast.

Not every model provides this, you can check the ones that implement
`model-list' in `llm-capabilities' before calling."
  (ignore provider)
  (signal 'not-implemented nil))

(cl-defgeneric llm-name (_)
  "Return the name of the model in PROVIDER.
This is expected to be suitable for short labels.  For example, if
the client wants to have a conversation with prefixes of `user> '
and a similar label for LLM (for example `Mistral> '), this
string should be short enough to fit that role.

Names are expected to be one word where possible, and
capitalized when appropriate.

This should be the name of the model, not the provider, where it
makes sense.  This is not expected to be unique per provider."
  "LLM")

(defun llm-chat-prompt-to-text (prompt)
  "Convert PROMPT `llm-chat-prompt' to a simple text.
This should only be used for logging or debugging."
  (concat
   (when (llm-chat-prompt-context prompt)
     (format "Context: %s\n" (llm-chat-prompt-context prompt)))
   (when (llm-chat-prompt-examples prompt)
     (concat "Examples:\n"
             (mapconcat (lambda (e) (format "  User: %s\n. Response: %s" (car e) (cdr e)))
                        (llm-chat-prompt-examples prompt) "\n")
             "\n"))
   "Interactions:\n"
   (mapconcat (lambda (i)
                (format "%s: %s"
                        (pcase (llm-chat-prompt-interaction-role i)
                          ('user "User")
                          ('system "System")
                          ('assistant "Assistant")
                          ('tool-results "Tool Results")
                          (_ (llm-chat-prompt-interaction-role i)))
                        (let* ((content-raw (llm-chat-prompt-interaction-content i))
                               (tool-result-raw (llm-chat-prompt-interaction-tool-results i))
                               (content (if (llm-multipart-p content-raw)
                                            (mapcar (lambda (part) (if (llm-media-p part)
                                                                       (format "[%s data, %d bytes]"
                                                                               (llm-media-mime-type part)
                                                                               (length (llm-media-data part)))
                                                                     part))
                                                    (llm-multipart-parts content-raw))
                                          content-raw))
                               (tool-results (format "%S" tool-result-raw)))
                          (concat (if content (format "Content: %s" content) "")
                                  (if tool-results
                                      (format " Tool results: %s" tool-results))))))
              (llm-chat-prompt-interactions prompt) "\n")
   "\n"
   (when (llm-chat-prompt-temperature prompt)
     (format "Temperature: %s\n" (llm-chat-prompt-temperature prompt)))
   (when (llm-chat-prompt-max-tokens prompt)
     (format "Max tokens: %s\n" (llm-chat-prompt-max-tokens prompt)))))

;; Error conditions
(define-error
 'llm-error "An error occurred in LLM operations")

(define-error
 'llm-invalid-argument "Invalid argument for LLM operation" 'llm-error)
(define-error
 'llm-not-supported "Operation or feature not supported" 'llm-error)

(define-error
 'llm-provider-error "LLM provider error" 'llm-error)
(define-error
 'llm-provider-unconfigured "LLM provider is not configured correctly" 'llm-provider-error)

(define-error
 'llm-request-error "LLM request failed" 'llm-error)
(define-error
 'llm-request-timeout "LLM request timed out" 'llm-request-error)
(define-error
 'llm-request-authentication-error "LLM request authentication failed" 'llm-request-error)
(define-error
 'llm-request-too-many-requests "Too many requests by client" 'llm-request-error)
(define-error
 'llm-request-service-unavailable "LLM provider is unavailable" 'llm-request-error)
(define-error
 'llm-request-bad-request "LLM request was invalid" 'llm-request-error)
(define-error
 'llm-request-refusal "LLM provider refused the request" 'llm-request-error)
(define-error
 'llm-tool-call-error "An error occurred when calling an LLM tool" 'llm-error)
(define-error
 'llm-tool-unknown-tool "An LLM tool was called, but not found in the available tools"
 'llm-tool-call-error)
(define-error
 'llm-tool-unknown-argument
 "An LLM tool was called with an unknown argument"
 'llm-tool-call-error)
(define-error
 'llm-tool-missing-argument
 "A tool was called missing a required argument"
 'llm-tool-call-error)

(provide 'llm)
;;; llm.el ends here
