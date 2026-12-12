;maya
;Copyright (c) 2012-2026, Joshua Scoggins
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

(include cortex/common.clp)
(include cortex/tokenizer.clp)
;-----

(defmodule lang0
           (import common
                   ?ALL)
           (import tokenizer
                   ?ALL)
           (export ?ALL))

(defclass lang0::effective-address-computation
  (is-a expression)
  (multislot offset
             (type INTEGER
                   LEXEME
                   INSTANCE)
             (range 0 4095)
             (default-dynamic))
  (multislot displacement
             (type INTEGER
                   LEXEME
                   INSTANCE)
             (default-dynamic))
  (multislot abase
             (type INSTANCE
                   SYMBOL)
             (allowed-symbols ip)
             (default-dynamic))
  (multislot index-register
             (type INSTANCE)
             (default-dynamic))
  (multislot index-scale
             (type INTEGER)
             (allowed-integers 1 2 4 8 16)
             (default-dynamic)))

(deftemplate lang0::builtin-operation-association
             (slot title
                   (type SYMBOL)
                   (default ?NONE))
             (slot target-class
                   (type SYMBOL)
                   (default ?NONE)))
(defclass lang0::builtin-operation
  (is-a expression)
  (slot title
        (type SYMBOL)
        (default ?NONE))
  (slot class
        (type SYMBOL)
        (storage shared)
        (visibility public)
        (access read-only)
        (default FALSE))

(defclass lang0::MEM-format-operation
  (is-a builtin-operation)
  (slot class
        (source composite)
        (default MEM)))
(defclass lang0::REG-format-operation
  (is-a builtin-operation)
  (slot class
        (source composite)
        (default REG)))
(defclass lang0::CTRL-format-operation
  (is-a builtin-operation)
  (slot class
        (source composite)
        (default CTRL)))
(defclass lang0::COBR-format-operation
  (is-a builtin-operation)
  (slot class
        (source composite)
        (default COBR)))


;----
(defrule lang0::identify-effective-address-form
         (object (is-a MEM-format-operation)
                 (contents $? ?efa $?))
         ?f <- (object (is-a expression&~effective-address-computation)
                       (name ?efa)
                       (parent ?p)
                       (contents effective-address|efa $?rest))
         =>
         (unmake-instance ?f)
         (make-instance ?efa of effective-address-computation
                        (parent ?p)
                        (contents $?rest)))

(defrule lang0::populate-offset-field
         ?q <- (object (is-a effective-address-computation)
                       (offset)
                       (contents $? ?offset $?))
         (object (is-a expression)
                 (name ?offset)
                 (contents offset 
                           ?value))
         =>
         (modify ?q
                 (offset ?value)))

(defrule lang0::populate-abase-field
         ?q <- (object (is-a effective-address-computation)
                       (abase)
                       (contents $? ?offset $?))
         (object (is-a expression)
                 (name ?offset)
                 (contents abase 
                           ?value))
         =>
         (modify ?q
                 (abase ?value)))
         

         


(defrule lang0::populate-displacement-field
         ?q <- (object (is-a effective-address-computation)
                       (displacement)
                       (contents $? ?offset $?))
         (object (is-a expression)
                 (name ?offset)
                 (contents displacement 
                           ?value))
         =>
         (modify ?q
                 (displacement ?value)))

(defrule lang0::populate-index-field
         ?q <- (object (is-a effective-address-computation)
                       (index-register)
                       (index-scale)
                       (contents $? ?offset $?))
         (object (is-a expression)
                 (name ?offset)
                 (contents index 
                           ?value ?scale))
         =>
         (modify ?q
                 (index-register ?value)
                 (index-scale ?scale)))
