;maya
;Copyright (c) 2012-2027, Joshua Scoggins
;All rights reserved.
;
;Redistribution and use in source and binary forms, with or without
;modification, are permitted provided that the following conditions are met:
;    * Redistributions of source code must retain the above copyright
;      notice, this list of conditions and the following disclaimer.
;    * Redistributions in binary form must reproduce the above copyright
;      notice, this list of conditions and the following disclaimer in the
;      documentation and/or other materials provided with the distribution.
;
;THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
;ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR
;ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;(INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
;ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

; a version of the clips parser where the constructs themselves are parsed as we tokenize

(include cortex/common.clp)

(defmodule clips
           (import common
                   ?ALL)
           (export ?ALL))
(defgeneric clips::parse-file
            "given a file, parse the contents")
(defclass clips::translation-unit
  (is-a has-parent)
  (slot parent
        (source composite)
        (storage shared)
        (create-accessor read)
        (default FALSE))
  (slot path
        (type LEXEME)
        (storage local)
        (visibility public)
        (access initialize-only)
        (default ?NONE))
  (slot valid
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE))
  (slot status
        (type SYMBOL)
        (allowed-symbols CREATED
                         PROCESSING
                         ERROR
                         FINISHED))
  (slot invalid-reason
        (type LEXEME)
        (default-dynamic FALSE))
  (multislot current-symbol)
  (message-handler next primary)
  (message-handler init after))
                         

(defmethod clips::parse-file
  ((?id SYMBOL)
   (?path LEXEME))


