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
(defclass clips::translation-unit-anchor
  (is-a USER)
  (slot translation-unit
        (type INSTANCE)
        (visibility public)
        (storage local)
        (default ?NONE)))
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

(defclass clips::construct
  (is-a has-parent
        translation-unit-anchor)
  (multislot title
             (cardinality 0 1)
             (type SYMBOL)
             (storage local)
             (visibility public))
  (multislot comment
             (cardinality 0 1)
             (type LEXEME)
             (storage local)
             (visibility public)))

(defclass clips::expression
  (is-a container
        translation-unit-anchor)
  (slot translation-unit
        (source composite)
        (type INSTANCE
              SYMBOL)
        (allowed-symbols FALSE)
        (default-dynamic FALSE))
  (message-handler add primary))
(defmessage-handler clips::expression
                    add primary
                    (?item)
                    (bind ?self:contents
                          ?self:contents
                          ?item))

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
                            (next-token (instance-name-to-symbol (instance-name ?self)))))
                    ?self:current-token)

(defmessage-handler clips::translation-unit
                    delete before
                    ()
                    (send ?self
                          close))

(defclass clips::atom
  (is-a container
        translation-unit-anchor)
  (slot kind
        (type SYMBOL)
        (default ?NONE))
  (multislot contents
             (source composite)
             (cardinality 0 1)
             (default ?NONE)))

(defgeneric clips::parse-token)

(defmethod clips::parse-token
  ((?tu translation-unit))
  (bind ?data
        (send ?tu
              next))
  (while (neq (get-token-type ?data)
              STOP) do
         (send ?tu
               add
               (parse-token ?tu 
                            ?tu
                            (expand$ ?data)))
         (bind ?data
               (send ?tu
                     next)))
  ?tu)

(defmethod clips::parse-token
  ((?tu translation-unit)
   (?expr expression)
   (?kind SYMBOL)
   ?value)
  (make-instance of atom
                 (parent ?expr)
                 (kind ?kind)
                 (contents ?value)
                 (translation-unit ?tu)))
(defmethod clips::parse-token
  ((?tu translation-unit)
   (?expr expression)
   (?kind SYMBOL
          (not (neq ?current-argument
                    SYMBOL
                    STRING
                    INTEGER
                    FLOAT)))
   ?value)
  ?value)
(defmethod clips::make-empty-expression
  ((?tu translation-unit)
   (?parent expression))
  (make-instance of expression
                 (parent ?parent)
                 (translation-unit ?tu)))
(defmethod clips::parse-token
  ((?tu translation-unit)
   (?expr expression)
   (?kind SYMBOL
          (eq ?current-argument
              LEFT_PARENTHESIS))
   ?value)
  (bind ?data
        (send ?tu
              next))
  (bind ?new-expr
        (switch (get-token-type ?data)
                (case SYMBOL then 
                  (bind ?first-value
                        (get-token-value ?data))
                  (send ?tu
                        next)
                  (switch ?first-value
                          (default (make-empty-expression ?tu
                                                          ?expr))))
                (default (make-empty-expression ?tu
                                                ?expr))))
  (while (neq (get-token-type ?data)
              RIGHT_PARENTHESIS
              STOP) do
         (send ?new-expr
               add
               (parse-token ?tu
                            ?new-expr
                            (expand$ ?data)))
         (bind ?data
               (send ?tu
                     next)))

  ?new-expr)

