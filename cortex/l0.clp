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

(deftemplate lang0::builtin-operator-class-association
             "Maps many builtin operator names to a single class to use when instantiating"
             (slot target-class
                   (type SYMBOL)
                   (default ?NONE))
             (multislot instructions
                        (cardinality 1 ?VARIABLE)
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
        (default FALSE)))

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
(defclass lang0::named-body-reference
  "In lang0, instance-name types are always named body references which are
  ways to refer to a block of code by a safe handle. Functions are an exported
  special form of a named-body which has an association with arguments. This
  class is meant to be the first step is determining and connecting names in a
  translation unit"
  (is-a atom))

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
(defrule lang0::rewrite-expression-to-builtin-operator
         "At layer 0, each operator has a unique name"
         ?obj <- (object (is-a expression)
                         (name ?expr)
                         (parent ?p)
                         (contents ?title
                                   $?rest))
         (builtin-operator-class-association (instructions $? ?title $?)
                                             (target-class ?class-kind))
         =>
         (unmake-instance ?obj)
         (make-instance ?expr of ?class-kind
                        (parent ?parent)
                        (title ?title)
                        (contents $?rest)))

(deffacts lang0::builtin-operator-associations
          (builtin-operator-class-association (target-class MEM-format-operation)
                                              (instructions ldob stob
                                                            ldos stos
                                                            ld st
                                                            ldl stl
                                                            ldt stt
                                                            ldq stq
                                                            ldib stib
                                                            ldis stis
                                                            lda callx
                                                            balx bx))
          (builtin-operator-class-association (target-class CTRL-format-operation)
                                              (instructions b
                                                            call
                                                            ret
                                                            bal
                                                            bno
                                                            bg
                                                            be
                                                            bge
                                                            bl
                                                            bne
                                                            ble
                                                            bo
                                                            faultno
                                                            faultg
                                                            faulte
                                                            faultge
                                                            faultl
                                                            faultne
                                                            faultle
                                                            faulto))
          (builtin-operator-class-association (target-class COBR-format-operation)
                                              (instructions testno
                                                            testg
                                                            teste
                                                            testge
                                                            testl
                                                            testne
                                                            testle
                                                            testo
                                                            bbc
                                                            cmpobg
                                                            cmpobe
                                                            cmpobge
                                                            cmpobl
                                                            cmpobne
                                                            cmpoble
                                                            bbs
                                                            cmpibno
                                                            cmpibg
                                                            cmpibe
                                                            cmpibge
                                                            cmpibl
                                                            cmpible
                                                            cmpibne
                                                            cmpible
                                                            cmpibo))
          (builtin-operator-class-association (target-class REG-format-operation)
                                              (instructions notbit and andnot setbit notand xor or nor xnor not ornot clrbit notor nand alterbit
                                                            addo addi subo subi shro shrdi shri shlo rotate shli
                                                            cmpo cmpi concmpo concmpi cmpinco cmpinci cmpdeco cmpdeci scanbyte chkbit
                                                            addc subc
                                                            mov movl movt movq
                                                            synmov synmovl synmovq cmpstr movqstr movstr
                                                            atmod atadd inspacc ldphy synld fill
                                                            spanbit scanbit daddc dsubc dmovt modac condrec
                                                            modify extract modtc modpc receive
                                                            calls send sendserv resumprcs schedprcs saveprcs condwait wait signal mark fmark flushreg syncf
                                                            emul ediv ldtime cvtir cvtilr scalerl scaler
                                                            atanr logepr logr remr cmpor cmpr sqrtr expr logbnr roundr sinr cosr tanr classr
                                                            atanrl logeprl logrl remrl cmporl cmprl sqrtrl exprl logbnrl roundrl sinrl cosrl tanrl classrl
                                                            cvtri cvtril cvtzri cvtzril
                                                            movr movrl movre cpysre cpyrsre
                                                            mulo remo divo
                                                            muli remi modi divi
                                                            divr muir subr addr
                                                            divrl mulrl subrl addrl))
          )
; ----

(defrule lang0::identify-named-body-references
         ?f <- (object (is-a expression)
                       (contents $?a ?contents $?b)
                       (name ?name))
         (test (instance-namep ?contents))
         =>
         (modify-instance ?f 
                          (contents $?a 
                                    (make-instance of atom
                                                   (parent ?name)
                                                   (kind NAMED-BODY)
                                                   (value ?contents))
                                    $?b)))
