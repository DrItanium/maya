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
(defclass clips::diagnostic
  (is-a USER)
  (slot id
        (type SYMBOL)
        (default ?NONE))
  (slot message
        (type LEXEME)
        (default ?NONE))
  (message-handler display primary))

(defmessage-handler clips::diagnostic
                    display primary
                    (?router)
                    (format ?router
                            "[%s] %s%n"
                            ?self:id
                            ?self:message))


(defclass clips::expression
  (is-a container)
  (slot translation-unit
        (type INSTANCE
              SYMBOL)
        (visibility public)
        (storage local)
        (allowed-symbols FALSE)))
(defclass clips::translation-unit
  (is-a expression)
  (slot translation-unit
        (source composite)
        (access initialize-only))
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
  (slot permissions
        (type STRING)
        (access initialize-only)
        (default-dynamic "r"))
  (slot valid
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE))
  (slot is-open
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE))
  (slot status
        (type SYMBOL)
        (allowed-symbols CREATED
                         PROCESSING
                         ERROR
                         INVALID
                         FINISHED))
  (multislot current-token)
  (slot current-expression
        (type INSTANCE
              SYMBOL)
        (allowed-symbols FALSE))
  (slot diagnostic
        (type SYMBOL
              INSTANCE)
        (default FALSE))
  (message-handler next primary)
  (message-handler init after)
  (message-handler close primary)
  (message-handler delete before))

(defmessage-handler clips::translation-unit
                    init after
                    ()
                    ; use the name of this class as the logical-name for the open-file command
                    (bind ?result
                          (open ?self:path
                                (instance-name-to-symbol (instance-name ?self))
                                ?self:permissions))
                    (bind ?self:is-open
                          ?result)
                    (bind ?self:valid
                          ?result)
                    (bind ?self:translation-unit
                          (instance-name ?self))
                    (bind ?self:current-expression
                          (instance-name ?self))
                    (bind ?self:status 
                          (if ?result then CREATED else INVALID)))
(defmessage-handler clips::translation-unit
                    close primary
                    ()
                    (if ?self:is-open then
                      (bind ?self:is-open
                            FALSE)
                      (close (instance-name-to-symbol (instance-name ?self)))))

(defmessage-handler clips::translation-unit
                    next primary
                    ()
                    (if ?self:is-open then
                      (bind ?self:current-token
                            (next-token (instance-name-to-symbol (instance-name ?self))))))

(defmessage-handler clips::translation-unit
                    delete before
                    ()
                    (send ?self
                          close))



(defrule clips::start-processing-translation-unit
         ?tu <- (object (is-a translation-unit)
                        (status CREATED)
                        (valid TRUE)
                        (is-open TRUE)
                        (current-token))
         =>
         (send ?tu
               next)
         (modify-instance ?tu
                          (status PROCESSING)))

(defrule clips::stop-processing-translation-unit:passed-processing
         ?tu <- (object (is-a translation-unit)
                        (name ?x)
                        (status PROCESSING)
                        (current-token STOP $?)
                        (is-open TRUE)
                        (valid TRUE)
                        (current-expression ?x))
         =>
         (send ?tu 
               close)
         (modify-instance ?tu
                          (status FINISHED)))
(defrule clips::stop-processing-translation-unit:not-back-at-top
         ?tu <- (object (is-a translation-unit)
                        (name ?x)
                        (status PROCESSING)
                        (current-token STOP $?)
                        (is-open TRUE)
                        (valid TRUE)
                        (path ?path)
                        (current-expression ~?x))
         =>
         (send ?tu
               close)
         (modify-instance ?tu
                          (status ERROR)
                          (diagnostic (make-instance of diagnostic
                                                     (id RAN-OUT-OF-TOKENS-PREMATURELY)
                                                     (message (format nil
                                                                      "Processing of '%s' ended prematurely before all expressions could be closed!"
                                                                      ?path))))))
(defrule clips::stop-processing-translation-unit:invalid
         ?f <- (object (is-a translation-unit)
                       (status INVALID)
                       (path ?path)
                       (diagnostic FALSE))
         =>
         (modify-instance ?f 
                          (diagnostic (make-instance of diagnostic
                                                     (id INVALID-TU-PATH)
                                                     (message (format nil
                                                                      "Could not open %s for reading!"
                                                                      ?path))))))

