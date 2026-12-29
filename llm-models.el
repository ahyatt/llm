;;; llm-models.el --- Specification of model capabilities -*- lexical-binding: t; package-lint-main-file: "llm.el" -*-

;; Copyright (c) 2024-2026  Free Software Foundation, Inc.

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
;; This file specifies the capabilities of the models that can be used
;; by the `llm' package.

;;; Code:
(require 'cl-lib)
(require 'rx)
(require 'seq)

(cl-defstruct llm-model
  "A struct representing a model.
NAME is the name of the model, appropriate for showing a user.

CAPABILITIES is a list of symbols representing the capabilities of the
model, one of `embedding', `generation', `tool-use',
`image-input', `image-output', `audio-input', `video-input', 'pdf-input',
`json-response', `caching' and `free-software'.

REGEX is a regular expression that can be used to identify the model, uniquely (it shouldn't conflict with any other model)"
  name
  symbol
  capabilities
  context-length
  regex)

;; Everything here is ordered newer to older, so that the first match is the
;; newest model. This works because many new models are thing like "GPT 5.6" and
;; the older models are "GPT 5", and we want the first match to be the newer
;; model.
(defconst llm-models
  (list
   ;; https://platform.openai.com/docs/models
   (make-llm-model
    :name "GPT-6.1 Sol" :symbol 'gpt-6-1-sol
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1050000
    :regex "gpt-6\\.1-sol")
   (make-llm-model
    :name "GPT-6.3 Astra" :symbol 'gpt-6-3-astra
    :capabilities '(generation tool-use image-input json-response reasoning audio-input)
    :context-length 1050000
    :regex "gpt-6\\.3-astra")
   (make-llm-model
    :name "GPT-6.2 Astra" :symbol 'gpt-6-2-astra
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1050000
    :regex "gpt-6\\.2-astra")
   (make-llm-model
    :name "GPT-6 Astra" :symbol 'gpt-6-astra
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1050000
    :regex "gpt-6-astra")
   (make-llm-model
    :name "GPT-6 Sol" :symbol 'gpt-6-sol
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1050000
    :regex "gpt-6-sol")
   (make-llm-model
    :name "GPT-6 Luna" :symbol 'gpt-6-luna
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1050000
    :regex "gpt-6-luna")
   (make-llm-model
    :name "GPT-5.6 Sol" :symbol 'gpt-5-6-sol
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "gpt-5\\.6-sol")
   (make-llm-model
    :name "GPT-5.6 Terra" :symbol 'gpt-5-6-terra
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "gpt-5\\.6-terra")
   (make-llm-model
    :name "GPT-5.6 Luna" :symbol 'gpt-5-6-luna
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "gpt-5\\.6-luna")
   (make-llm-model
    :name "GPT-5.5" :symbol 'gpt-5-5
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "gpt-5\\.5")
   (make-llm-model
    :name "GPT-5.4" :symbol 'gpt-5-4
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "gpt-5\\.4")
   (make-llm-model
    :name "GPT-5 Chat" :symbol 'gpt-5-chat
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 400000
    :regex "gpt-5-chat")
   (make-llm-model
    :name "GPT-5" :symbol 'gpt-5
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 400000
    :regex "gpt-5\\(?:\\.[1-3]\\)?\\(?:-[-0-9]\\{10\\}\\)?$")
   (make-llm-model
    :name "GPT-5 Nano" :symbol 'gpt-5-nano
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 400000
    :regex "gpt-5-nano")
   (make-llm-model
    :name "GPT-5 Mini" :symbol 'gpt-5-mini
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 400000
    :regex "gpt-5-mini")
   (make-llm-model
    :name "GPT-4o mini" :symbol 'gpt-4o-mini
    :capabilities '(generation tool-use image-input)
    :context-length 30000
    :regex "gpt-4o-mini")
   (make-llm-model
    :name "GPT-4.1" :symbol 'gpt-4.1
    :capabilities '(generation tool-use image-input json-response)
    :context-length 30000
    :regex "gpt-4\\.1$")
   (make-llm-model
    :name "GPT-4.1 Nano" :symbol 'gpt-4.1-nano
    :capabilities '(generation tool-use image-input json-response)
    :context-length 30000
    :regex "gpt-4\\.1-nano")
   (make-llm-model
    :name "GPT-4o" :symbol 'gpt-4o
    :capabilities '(generation tool-use image-input)
    ;; For here and below, context length is smaller for most customers than
    ;; advertised.  Only some corporate accounts have the larger context length.
    :context-length 30000
    :regex "gpt-4o\\'")
   (make-llm-model
    :name "GPT-4 Turbo" :symbol 'gpt-4-turbo
    :capabilities '(generation tool-use image-input)
    :context-length 30000
    :regex (rx (or "gpt-4-turbo" "gpt-4-0125" "gpt-4-1106")))
   (make-llm-model
    :name "GPT-4" :symbol 'gpt-4
    :capabilities '(generation tool-use image-input)
    :context-length 8192
    :regex (rx (or (seq "gpt-4" string-end) "gpt-4-0613" "gpt-4-0314")))
   (make-llm-model
    :name "o4 Mini" :symbol 'o4-mini
    :capabilities '(generation tool-use image-input json-response)
    :context-length 30000
    :regex "o4-mini")
   (make-llm-model
    :name "o3 Mini" :symbol 'o3-mini
    :capabilities '(generation)
    :context-length 30000
    :regex "o3-mini")
   (make-llm-model
    :name "o3" :symbol 'o3
    :capabilities '(generation tool-use image-input json-response)
    :context-length 30000
    :regex "o3\\'")
   (make-llm-model
    :name "o1 Mini" :symbol 'o1-mini
    :capabilities '(generation)
    :context-length 30000
    :regex "o1-mini")
   (make-llm-model
    :name "o1 Preview" :symbol 'o1-preview
    :capabilities '(generation)
    :context-length 30000
    :regex "o1-preview")
   (make-llm-model
    :name "text-embedding-3-large" :symbol 'text-embedding-3-large
    :capabilities '(embedding)
    :context-length 8192
    :regex "text-embedding-3-large")
   (make-llm-model
    :name "text-embedding-3-small" :symbol 'text-embedding-3-small
    :capabilities '(embedding)
    :context-length 8192
    :regex "text-embedding-3-small")
   (make-llm-model
    :name "text-embedding-ada-002" :symbol 'text-embedding-ada-002
    :capabilities '(embedding)
    :context-length 8192
    :regex "text-embedding-ada-002")
   ;; https://docs.anthropic.com/en/docs/about-claude/models
   (make-llm-model
    :name "Claude 5.6 Opus" :symbol 'claude-opus-5-6
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-opus-5.6")
   (make-llm-model
    :name "Claude 5.5 Opus" :symbol 'claude-opus-5-5
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-opus-5.5")
   (make-llm-model
    :name "Claude 5.5 Sonnet" :symbol 'claude-sonnet-5-5
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-sonnet-5.6")
   (make-llm-model
    :name "Claude 5.5 Sonnet" :symbol 'claude-sonnet-5-5
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-sonnet-5.5")
   (make-llm-model
    :name "Claude 5.5 Haiku" :symbol 'claude-haiku-5-5
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 100000
    :regex "claude-haiku-5.5")
   (make-llm-model
    :name "Claude 5 Fable" :symbol 'claude-5-fable
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-fable-5")
   (make-llm-model
    :name "Claude 5 Sonnet" :symbol 'claude-5-sonnet
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-sonnet-5")
   (make-llm-model
    :name "Claude 5 Opus" :symbol 'claude-5-opus
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-opus-5")
   (make-llm-model
    :name "Claude 4.8 Opus" :symbol 'claude-4-8-opus
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 1000000
    :regex "claude-opus-4-8")
   (make-llm-model
    :name "Claude 4.7 Opus" :symbol 'claude-4-7-opus
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 200000
    :regex "claude-opus-4-7")
   (make-llm-model
    :name "Claude 4.6 Opus" :symbol 'claude-4-6-opus
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 200000
    :regex "claude-opus-4-6")
   (make-llm-model
    :name "Claude 4.6 Sonnet" :symbol 'claude-4-6-sonnet
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 200000
    :regex "claude-sonnet-4-6")
   (make-llm-model
    :name "Claude 4.5 Sonnet" :symbol 'claude-4-5-sonnet
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 200000
    :regex "claude-sonnet-4-5")
   (make-llm-model
    :name "Claude 4.5 Haiku" :symbol 'claude-4-5-haiku
    :capabilities '(generation tool-use image-input pdf-input caching)
    :context-length 200000
    :regex "claude-haiku-4-5")
   (make-llm-model
    :name "Claude 4.5 Opus" :symbol 'claude-4-5-opus
    :capabilities '(generation tool-use image-input pdf-input caching json-response reasoning)
    :context-length 200000
    :regex "claude-opus-4-5")
   ;; https://ai.google.dev/gemini-api/docs/models/gemini
   (make-llm-model
    :name "Gemini 4 Neon" :symbol 'gemini-4-neon
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-4-neon")
   (make-llm-model
    :name "Gemini 4 Hydrogen" :symbol 'gemini-4-hydrogen
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-4-hydrogen")
   (make-llm-model
    :name "Gemini 4 Carbon" :symbol 'gemini-4-carbon
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-4-carbon")
   (make-llm-model
    :name "Gemini 4 Argon" :symbol 'gemini-4-argon
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-4-argon")
   (make-llm-model
    :name "Gemini 3.8 Flash" :symbol 'gemini-3-8-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.8-flash")
   (make-llm-model
    :name "Gemini 3.7 Flash" :symbol 'gemini-3-7-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.7-flash")
   (make-llm-model
    :name "Gemini 3.6 Flash" :symbol 'gemini-3-6-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.6-flash")
   (make-llm-model
    :name "Gemini 3.5 Flash" :symbol 'gemini-3-5-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.5-flash$")
   (make-llm-model
    :name "Gemini 3.5 Flash Lite" :symbol 'gemini-3-5-flash-lite
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.5-flash-lite")
   (make-llm-model
    :name "Gemini 3.1 Pro" :symbol 'gemini-3-1-pro
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3-1-pro")
   (make-llm-model
    :name "Gemini 3.1 Flash Lite" :symbol 'gemini-3-1-flash-lite
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3\\.1-flash-lite")
   (make-llm-model
    :name "Gemini 3 Pro" :symbol 'gemini-3-pro
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3-pro")
   (make-llm-model
    :name "Gemini 3 Flash" :symbol 'gemini-3-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-3-flash")
   (make-llm-model
    :name "Gemini 2.5 Pro" :symbol 'gemini-2.5-pro
    :capabilities '(generation tool-use image-input audio-input video-input json-response reasoning)
    :context-length 1048576
    :regex "gemini-2\\.5-pro")
   (make-llm-model
    :name "Gemini 2.5 Flash Lite" :symbol 'gemini-2.5-flash-lite
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-2\\.5-flash-lite")
   (make-llm-model
    :name "Gemini 2.5 Flash" :symbol 'gemini-2.5-flash
    :capabilities '(generation tool-use image-input audio-input video-input json-response
                               pdf-input caching reasoning)
    :context-length 1048576
    :regex "gemini-2\\.5-flash$")
   (make-llm-model
    :name "Text Embedding (Gemini)" :symbol 'gemini-text-embedding-004
    :capabilities '(embedding)
    :context-length 2048
    :regex "text-embedding-004")
   (make-llm-model
    :name "Embedding (Gemini)" :symbol 'gemini-embedding-001
    :capabilities '(embedding)
    :context-length 2048
    :regex "embedding-001")
   (make-llm-model
    :name "Muse Wonder" :symbol 'muse-wonder
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1048576
    :regex "muse-wonder-[0-9.]+")
   (make-llm-model
    :name "Muse Glimmer" :symbol 'muse-glimmer
    ;; Apache 2.0 License
    :capabilities '(generation tool-use image-input json-response reasoning free-software)
    :context-length 131000
    :regex "muse-glimmer")
   (make-llm-model
    :name "Muse Spark Contributor" :symbol 'muse-spark-contributor
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "muse-spark.*contributor")
   (make-llm-model
    :name "Muse Spark" :symbol 'muse-spark
    :capabilities '(generation tool-use image-input json-response reasoning)
    :context-length 1000000
    :regex "muse-spark-[0-9.]+")
   (make-llm-model
    :name "Llama 3.3" :symbol 'llama-3.3
    :capabilities '(generation tool-use)
    :context-length 128000
    :regex "llama-?3\\.3")
   (make-llm-model
    :name "Llama 3.2" :symbol 'llama-3.2
    :capabilities '(generation tool-use)
    :context-length 128000
    :regex "llama-?3\\.2")
   (make-llm-model
    :name "Llama 3.1" :symbol 'llama-3.1
    :capabilities '(generation tool-use)
    :context-length 128000
    :regex "llama-?3\\.1")
   (make-llm-model
    :name "Llama 3" :symbol 'llama-3
    :capabilities '(generation)
    :context-length 8192
    :regex "llama-?3\\'")
   (make-llm-model
    :name "qwq" :symbol 'qwq
    :capabilities '(generation tool-use)
    :context-length 32768
    :regex "qwq")
   ;; Only some Gemma 4 models support audio.
   (make-llm-model
    :name "Gemma 4" :symbol 'gemma-4-with-audio
    :capabilities '(generation free-software tool-use audio-input video-input reasoning)  ;; Apache license
    :context-length 128000
    :regex (rx (seq "gemma" (? anychar) "4" (* anychar) (or "e2b" "e4b" "12b"))))
   (make-llm-model
    :name "Gemma 4" :symbol 'gemma-4-no-audio
    :capabilities '(generation free-software tool-use video-input reasoning)  ;; Apache license
    :context-length 128000
    :regex "gemma-?4")
   (make-llm-model
    :name "Gemma 3" :symbol 'gemma-3
    :capabilities '(generation free-software)  ;; Apache license
    :context-length 128000
    :regex "gemma-?3")
   (make-llm-model
    :name "Gemma 2" :symbol 'gemma-2
    :capabilities '(generation free-software)  ;; Apache license
    :context-length 8192
    :regex "gemma-?2")
   (make-llm-model
    :name "Deepseek V4 Pro" :symbol 'deepseek-v4-pro
    :capabilities '(generation reasoning tool-use free-software)  ;; MIT license
    :context-length 1000000
    :regex "deepseek-v4-pro")
   (make-llm-model
    :name "Deepseek V4 Flash" :symbol 'deepseek-v4-flash
    :capabilities '(generation reasoning tool-use free-software)  ;; MIT license
    :context-length 1000000
    :regex "deepseek-v4-flash")
   (make-llm-model
    :name "deepseek-r1" :symbol 'deepseek-r1
    :capabilities '(generation reasoning free-software)  ;; MIT license
    :context-length 128000
    :regex "deepseek-r1")
   (make-llm-model
    :name "deepseek-reasoner" :symbol 'deepseek-reasoner
    :capabilities '(generation reasoning)
    :context-length 65536
    :regex "deepseek-reasoner")
   (make-llm-model
    :name "deepseek-chat" :symbol 'deepseek-chat
    :capabilities '(generation)
    :context-length 65536
    :regex "deepseek-chat")
   (make-llm-model
    :name "Mistral Medium 3.5" :symbol 'mistral-medium-3.5
    :capabilities '(generation tool-use json-response free-software image-input reasoning)  ;; Modified MIT license
    :context-length 256000
    :regex "mistral-medium-3\\.5")
   (make-llm-model
    :name "Mistral" :symbol 'mistral
    :capabilities '(generation tool-use json-response free-software)  ;; Apache license
    :context-length 8192
    :regex "mistral")
   (make-llm-model
    :name "Xiaomi: MiMo-V2.5 Pro" :symbol 'mimo-v2.5-pro
    :capabilities '(generation tool-use free-software image-input video-input audio-input)  ;; MIT license
    :context-length 1048576
    :regex "mimo-v2\\.5-pro")
   (make-llm-model
    :name "Xiaomi: MiMo-V2.5" :symbol 'mimo-v2.5
    :capabilities '(generation tool-use free-software image-input video-input audio-input)  ;; MIT license
    :context-length 1048576
    :regex "mimo-v2\\.5")
   (make-llm-model
    :name "Llava" :symbol 'llava
    :capabilities '(generation image-input free-software)  ;; Apache license
    :context-length 4096
    :regex "llava")
   (make-llm-model
    :name "Nomic" :symbol 'nomic-embed-text
    :capabilities '(embedding free-software)  ;; Apache license
    :context-length 8192
    :regex "nomic-embed-text")
   (make-llm-model
    :name "MXBai Embed Large" :symbol 'mxbai-embed-large
    :capabilities '(embedding free-software)  ;; Apache license
    :context-length 512
    :regex "mxbai-embed-large")
   (make-llm-model
    :name "All MiniLM" :symbol 'all-minilm
    :capabilities '(embedding free-software)  ;; Apache license
    :context-length 256
    :regex "all-minilm")
   (make-llm-model
    :name "Snowflake Arctic Embed 2.0" :symbol 'snowflake-arctic-embed2
    :capabilities '(embedding free-software)  ;; Apache license
    :context-length 8192
    :regex "snowflake-arctic-embed2")
   (make-llm-model
    :name "Snowflake Arctic Embed" :symbol 'snowflake-arctic-embed
    :capabilities '(embedding free-software)  ;; Apache license
    :context-length 8192
    :regex "snowflake-arctic-embed")
   (make-llm-model
    :name "LFM2.5" :symbol 'lfm2.5-thinking
    :capabilities '(generation tool-use)
    :context-length 128000
    :regex "lfm2\\.5")
   (make-llm-model
    :name "LFM2" :symbol 'lfm2
    :capabilities '(generation tool-use)
    :context-length 32768
    :regex "lfm2")
   (make-llm-model
    :name "Nemotron 3 Ultra" :symbol 'nemotron-3-ultra
    :capabilities '(generation tool-use json-response free-software image-input audio-input reasoning)  ;; Apache license
    :context-length 1000000
    :regex "nemotron-3-ultra")
   (make-llm-model
    :name "Qwen 4" :symbol 'qwen-4
    :capabilities '(generation tool-use json-response free-software image-input reasoning) ;; Apache 2 license
    :context-length 1000000
    :regex "qwen-?4")
   (make-llm-model
    :name "Qwen 3.8" :symbol 'qwen-3.8
    :capabilities '(generation tool-use json-response free-software image-input reasoning) ;; Apache 2 license
    :context-length 1000000
    :regex "qwen-?3\\.8")
   (make-llm-model
    :name "Qwen 3.7" :symbol 'qwen-3.7
    :capabilities '(generation tool-use json-response free-software image-input reasoning) ;; Apache 2 license
    :context-length 1000000
    :regex "qwen-?3\\.7")
   (make-llm-model
    :name "Qwen 3.6" :symbol 'qwen-3.6
    :capabilities '(generation tool-use json-response free-software image-input reasoning) ;; Apache 2 license
    :context-length 1000000
    :regex "qwen-?3\\.6")
   (make-llm-model
    :name "Qwen 3.5" :symbol 'qwen-3.5
    :capabilities '(generation tool-use json-response free-software reasoning)  ;; Apache 2 license
    :context-length 256000
    :regex "qwen-?3\\.5")
   (make-llm-model
    :name "Qwen 3 Coder Next" :symbol 'qwen-3-coder-next
    :capabilities '(generation tool-use json-response free-software)  ;; Apache 2 license
    :context-length 256000
    :regex "qwen-?3-coder-next")
   (make-llm-model
    :name "Qwen 3" :symbol 'qwen-3
    :capabilities '(generation tool-use json-response)  ;; Apache license for some variations only
    :context-length 32000
    ;; This should match just Qwen 3, but for models like ollama uses, this is
    ;; often followed by a size specifier, such as "qwen-3:27b", which we should allow.
    :regex (rx (seq "qwen" (? "-") "3" (or ":" string-end))))
   (make-llm-model
    :name "Qwen 2.5" :symbol 'qwen-2.5
    :capabilities '(generation tool-use json-response)  ;; Apache license for some variations only
    :context-length 128000
    :regex "qwen-?2\\.5")
   (make-llm-model
    :name "Nemotron Mini" :symbol 'nemotron-mini
    :capabilities '(generation tool-use)
    :context-length 4096
    :regex "nemotron-mini")
   (make-llm-model
    :name "BGE-M3" :symbol 'bge-m3
    :capabilities '(embedding free-software)  ;; MIT license
    :context-length 8192
    :regex "bge-m3")
   (make-llm-model
    :name "gpt-oss" :symbol 'gpt-oss
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Apache license
    :context-length 128000
    :regex "gpt-oss")
   (make-llm-model
    :name "Kimi K3" :symbol 'kimi-k3
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Modified MIT license
    :context-length 1000000
    :regex "kimi-k3")
   (make-llm-model
    :name "Kimi K2.6" :symbol 'kimi-k2.6
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Modified MIT license
    :context-length 256000
    :regex "kimi-k2\\.6")
   (make-llm-model
    :name "Kimi K2.5" :symbol 'kimi-k2.5
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Modified MIT license
    :context-length 256000
    :regex "kimi-k2\\.5")
   (make-llm-model
    :name "StepFun 3.7 Flash" :symbol 'stepfun-3.7-flash
    :capabilities '(generation reasoning tool-use json-response)
    :context-length 256000
    :regex "step-3.7-flash")
   (make-llm-model
    :name "StepFun 3.5 Flash" :symbol 'stepfun-3.5-flash
    :capabilities '(generation reasoning tool-use)
    :context-length 256000
    :regex "step-3.5-flash")
   (make-llm-model
    :name "glm-5.3" :symbol 'glm-5.3
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Apache license
    :context-length 1000000
    :regex "glm-5\\.3")
   (make-llm-model
    :name "glm-5" :symbol 'glm-5
    :capabilities '(generation free-software reasoning tool-use json-response) ;; Apache license
    :context-length 200000
    :regex "glm-5")))

(defun llm-models-by-symbol (symbol)
  "Return the model with SYMBOL."
  (cl-find symbol llm-models :key #'llm-model-symbol))

(defun llm-models-match (name)
  "Return the model that matches NAME."
  (seq-find (lambda (model) (string-match-p (llm-model-regex model) (downcase name))) llm-models))

(cl-defun llm-models-add (&key name symbol capabilities context-length regex)
  "Add a model to the list of models.

NAME is the name of the model, appropriate for showing a user.

SYMBOL is a symbol representing the model, which just needs to be a
unique symbol, and can also be searched on.

CAPABILITIES is a list of symbols representing the capabilities of the
model.  See `llm-capabilities' for the potential list of supported
capabilities.  This may have some capabilities not yet supported by the
`llm-capabilities'.

CONTEXT-LENGTH is the maximum length of the context that can be used as
input.

REGEX is a regular expression that will be used to identify the model
uniquely, matched against the model specified by the user."
  (push (make-llm-model :name name
                        :symbol symbol
                        :capabilities capabilities
                        :context-length context-length
                        :regex regex) llm-models))

(provide 'llm-models)

;;; llm-models.el ends here
