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
; ----
(defmodule clips-common
           (import common
                   ?ALL)
           (import tokenizer
                   ?ALL)
           (import variable-identification
                   ?ALL)
           (import wildcard-identification
                   ?ALL)
           (import constraint-identification
                   ?ALL)
           (export ?ALL))
(defclass clips-common::decomposable-title
  (is-a has-title)
  (multislot decomposed-title
             (type SYMBOL)))

(defclass clips-common::has-parameters
  (is-a USER)
  (slot parameters
        (type INSTANCE)
        (visibility public)
        (storage local)
        (default ?NONE)))
(defclass clips-common::has-actions
  (is-a USER)
  (multislot actions
             (storage local)
             (visibility public)
             (default ?NONE)))

(defclass clips-common::construct
  (is-a has-parent
        associated-with-translation-unit))

(defclass clips-common::titled-construct
  (is-a construct
        decomposable-title
        has-comment))

(defclass clips-common::defmodule-construct
  (is-a titled-construct)
  (multislot port-specifications))

(defclass clips-common::port-specification
  (is-a has-parent
        has-kind
        associated-with-translation-unit)
  (slot kind
        (source composite)
        (allowed-symbols import
                         export))
  (multislot port-item))

(defclass clips-common::import-specification
  (is-a port-specification)
  (slot kind
        (source composite)
        (access initialize-only)
        (storage shared)
        (default import))
  (slot module-name
        (type SYMBOL)
        (default ?NONE)))
(defclass clips-common::export-specification
  (is-a port-specification)
  (slot kind
        (source composite)
        (access initialize-only)
        (storage shared)
        (default export)))

(defclass clips-common::defmessage-handler-construct
  (is-a titled-construct
        has-parameters
        has-actions)
  (slot message-name
        (type SYMBOL)
        (default ?NONE))
  (slot handler-type
        (type SYMBOL)
        (allowed-symbols primary
                         before
                         after
                         around)))

(defclass clips-common::defglobal-construct
  (is-a construct)
  (multislot defmodule-name
             (type SYMBOL)
             (cardinality 0 1))
  (multislot assignments))

(defclass clips-common::global-assignment
  (is-a has-parent
        associated-with-translation-unit)
  (slot variable
        (default ?NONE))
  (slot expression
        (default ?NONE)))

; ---
(defclass clips-common::deffunction-construct
  (is-a titled-construct
        has-parameters
        has-actions))

(defclass clips-common::function-arguments
  (is-a has-parent
        associated-with-translation-unit)
  (multislot singlefield-arguments
             (default ?NONE))
  (multislot multifield-argument
             (cardinality 0 1)
             (default ?NONE)))
; ---
(defclass clips-common::defgeneric-construct
  (is-a titled-construct))
; ---
(defclass clips-common::deffacts-construct
  (is-a titled-construct)
  (multislot patterns
             (default ?NONE)))
(defclass clips-common::rhs-pattern
  (is-a has-parent
        associated-with-translation-unit)
  (slot first
        (type SYMBOL)
        (default ?NONE))
  (multislot rest))
; ---
(defclass clips-common::deftemplate-construct
  (is-a titled-construct)
  (multislot slot-definitions))

(defclass clips-common::deftemplate-slot-definition
  (is-a has-kind
        has-parent
        associated-with-translation-unit)
  (slot kind
        (type SYMBOL)
        (source composite)
        (allowed-symbols slot
                         multislot)
        (default ?NONE))
  (multislot attributes))

(defclass clips-common::deftemplate-slot-attribute
  (is-a has-kind
        has-parent
        associated-with-translation-unit)
  (multislot value
             (default ?NONE)))

; ---
(defclass clips-common::definstances-construct
  (is-a titled-construct)
  (slot do-active-make-instance
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE))
  (multislot instance-templates
             (default ?NONE)))

(defclass clips-common::instance-definition
  (is-a has-parent
        has-kind
        associated-with-translation-unit)
  (multislot instance-name-expression
             (cardinality 0 1)
             (default ?NONE))
  (multislot overrides
             (default ?NONE)))

(defclass clips-common::slot-override
  (is-a has-parent
        has-kind
        associated-with-translation-unit)
  ; slot overrides allow this to be an expression so heads-up!
  (slot kind
        (source composite)
        (type INSTANCE
              SYMBOL))

  (multislot expressions
             (default ?NONE)))


; ---
(defclass clips-common::defmethod-construct
  (is-a titled-construct
        has-parameters
        has-actions)
  (slot index
        (type SYMBOL
              INTEGER)
        (range 0 ?VARIABLE)
        (allowed-symbols FALSE)))

(defclass clips-common::parameter-restriction
  (is-a has-parent
        associated-with-translation-unit)
  (slot target-variable
        (type INSTANCE)
        (default ?NONE))
  (multislot rest
             (default ?NONE)))


; ---
(defclass clips-common::defclass-construct
  (is-a titled-construct)
  (multislot superclasses
             (default ?NONE))
  (slot role
        (type SYMBOL)
        (allowed-symbols FALSE
                         concrete
                         abstract))
  (slot pattern-match-role
        (type SYMBOL)
        (allowed-symbols FALSE
                         reactive
                         non-reactive))
  (multislot slots)
  (multislot message-handlers)
  (multislot rest ))
(defclass clips-common::defclass-slot
  (is-a has-kind
        has-title
        has-parent
        associated-with-translation-unit)
  (slot kind
        (source composite)
        (type SYMBOL)
        (allowed-symbols slot
                         single-slot
                         multislot)
        (default ?NONE))
  (slot storage
        (type SYMBOL)
        (allowed-symbols FALSE
                         local
                         shared))
  (slot access
        (type SYMBOL)
        (allowed-symbols FALSE
                         read-write
                         read-only
                         initialize-only))
  (slot propagation
        (type SYMBOL)
        (allowed-symbols FALSE
                         inherit
                         no-inherit))
  (slot source
        (type SYMBOL)
        (allowed-symbols FALSE
                         exclusive
                         composite))
  (slot pattern-match
        (type SYMBOL)
        (allowed-symbols FALSE
                         reactive
                         non-reactive))
  (slot visibility
        (type SYMBOL)
        (allowed-symbols FALSE
                         private
                         public))
  (slot create-accessor
        (type SYMBOL
              INSTANCE)
        (allowed-symbols FALSE
                         read-write
                         write
                         read))
  (multislot facets))
(defclass clips-common::defclass-slot-facet
  (is-a has-kind
        has-parent
        associated-with-translation-unit)
  (multislot value
             (default ?NONE)))
(defclass clips-common::handler-documentation
  (is-a has-title
        has-kind
        has-parent
        associated-with-translation-unit)
  (slot kind
        (source composite)
        (type SYMBOL)
        (allowed-symbols primary
                         around
                         before
                         after)))

(defclass clips-common::defrule-construct
  (is-a titled-construct
        has-actions)
  (slot salience
        (type INTEGER
              SYMBOL)
        (range -10000 
               10000)
        (allowed-symbols FALSE)
        (default-dynamic FALSE))
  (slot auto-focus
        (type SYMBOL)
        (allowed-symbols UNKNOWN
                         TRUE
                         FALSE))
  (multislot conditional-elements))

(defgeneric clips-common::demultifield-variable)
(defmethod clips-common::demultifield-variable
  ((?var LEXEME
         (has-prefix ?current-argument
                     "$")))
  (sym-cat (sub-string 2 
                       (str-length ?var)
                       ?var)))

(defclass clips-common::argument-link
          (is-a has-parent
                associated-with-translation-unit)
          (slot argument
                (type INSTANCE)
                (default ?NONE))
          (slot variable-title
                (type SYMBOL)
                (default ?NONE)))


; ----
; [x] defrule construct
; ----
(defmodule identify-defrule-constructs
           (import clips-common
                   ?ALL))
(defrule identify-defrule-constructs::create-defrule-construct-full
         (declare (salience 1))
         ?expr <- (object (is-a expression)
                          (parent ?tu)
                          (translation-unit ?tu)
                          (name ?dr)
                          (contents defrule
                                    ?rule-name
                                    ?comment&:(stringp ?comment)
                                    $?conditional-elements
                                    =>
                                    $?actions))
         =>
         (unmake-instance ?expr)
         (make-instance ?dr of defrule-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?rule-name)
                        (comment ?comment)
                        (conditional-elements $?conditional-elements)
                        (actions $?actions)))

(defrule identify-defrule-constructs::create-defrule-construct-no-comment
         ?expr <- (object (is-a expression)
                          (parent ?tu)
                          (translation-unit ?tu)
                          (name ?dr)
                          (contents defrule
                                    ?rule-name
                                    $?conditional-elements
                                    =>
                                    $?actions))
         =>
         (unmake-instance ?expr)
         (make-instance ?dr of defrule-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?rule-name)
                        (comment "")
                        (conditional-elements $?conditional-elements)
                        (actions $?actions)))
(defrule identify-defrule-constructs::extract-declare-expression:salience-only
         (declare (salience 10))
         ?construct <- (object (is-a defrule-construct)
                               (conditional-elements ?declaration 
                                                     $?conds)
                               (salience FALSE)
                               (auto-focus UNKNOWN))
         ?a <- (object (is-a expression)
                       (name ?declaration)
                       (contents declare $?))
         ?b <- (object (is-a expression)
                       (parent ?declaration)
                       (contents salience 
                                 ?salience))
         (not (object (is-a expression)
                      (parent ?declaration)
                      (contents auto-focus ?)))
         =>
         (unmake-instance ?a 
                          ?b)
         (modify-instance ?construct
                          (auto-focus FALSE)
                          (salience ?salience)
                          (conditional-elements $?conds)))
(defrule identify-defrule-constructs::extract-declare-expression:auto-focus-only
         (declare (salience 10))
         ?construct <- (object (is-a defrule-construct)
                               (conditional-elements ?declaration 
                                                     $?conds)
                               (salience FALSE)
                               (auto-focus UNKNOWN))
         ?a <- (object (is-a expression)
                       (name ?declaration)
                       (contents declare $?))
         (not (object (is-a expression)
                      (parent ?declaration)
                      (contents salience ?)))
         ?b <- (object (is-a expression)
                       (parent ?declaration)
                       (contents auto-focus ?af))
         =>
         (unmake-instance ?a 
                          ?b)
         (modify-instance ?construct
                          (auto-focus ?af)
                          (salience 0)
                          (conditional-elements $?conds)))

(defrule identify-defrule-constructs::extract-declare-expression:both
         (declare (salience 10))
         ?construct <- (object (is-a defrule-construct)
                               (conditional-elements ?declaration 
                                                     $?conds)
                               (salience FALSE)
                               (auto-focus UNKNOWN))
         ?a <- (object (is-a expression)
                       (name ?declaration)
                       (contents declare $?))
         ?c <- (object (is-a expression)
                      (parent ?declaration)
                      (contents salience ?salience))
         ?b <- (object (is-a expression)
                       (parent ?declaration)
                       (contents auto-focus ?af))
         =>
         (unmake-instance ?a 
                          ?b
                          ?c)
         (modify-instance ?construct
                          (auto-focus ?af)
                          (salience ?salience)
                          (conditional-elements $?conds)))

(defrule identify-defrule-constructs::extract-declare-expression:neither
         (declare (salience 10))
         ?construct <- (object (is-a defrule-construct)
                               (conditional-elements ?declaration 
                                                     $?conds)
                               (salience FALSE)
                               (auto-focus UNKNOWN))
         (not (object (is-a expression)
                      (name ?declaration)
                      (contents declare $?)))
         =>
         (modify-instance ?construct
                          (auto-focus FALSE)
                          (salience 0)
                          (conditional-elements $?conds)))
; ----
; [x] defclass construct
; ----
(defmodule identify-defclass-constructs
           (import clips-common
                   ?ALL))
(defrule identify-defclass-constructs::construct-defclass-slot
         (object (is-a defclass-construct)
                 (slots $? ?slot $?))
         ?f <- (object (is-a expression)
                       (name ?slot)
                       (parent ?p)
                       (translation-unit ?tu)
                       (contents ?kind 
                                 ?name
                                 $?facets))
         =>
         (unmake-instance ?f)
         (make-instance ?slot of defclass-slot
                        (kind ?kind)
                        (title ?name)
                        (parent ?p)
                        (translation-unit ?tu)
                        (facets $?facets)))

(defrule identify-defclass-constructs::handle-facet
         ?facet <- (object (is-a defclass-slot-facet)
                           (kind ?kind)
                           (value ?value)
                           (name ?slot)
                           (parent ?p))
         (object (is-a defclass-slot)
                 (name ?p)
                 (facets $?a ?slot $?b))
         =>
         (if (message-handler-existp clips-common::defclass-slot
                                     (bind ?get-msg
                                           (sym-cat get-
                                                    ?kind))) then
           (bind ?current-value
                 (send ?p
                       ?get-msg))
           (if ?current-value then
             (printout stderr
                       "ERROR: reassigning " ?kind " multiple times in a single defclass slot named " ?p 
                       ", right now it is " ?current-value " and it would've changed to: " ?value crlf
                       tab "halting..." crlf)
             (halt))
           (bind ?put-msg
                 (sym-cat put-
                          ?kind))
           (if (message-handler-existp clips-common::defclass-slot
                                       ?put-msg) then
             (unmake-instance ?facet)
             (send ?p
                   ?put-msg
                   ?value)
             (if (instancep ?value) then
               (send ?value
                     put-parent 
                     ?p))
             (modify-instance ?p
                              (facets $?a $?b)))))

(defrule identify-defclass-constructs::create-defclass-slot-facet
         (object (is-a defclass-slot)
                 (facets $? ?facet $?))
         ?f <- (object (is-a expression)
                       (name ?facet)
                       (parent ?p)
                       (translation-unit ?tu)
                       (contents ?kind $?value))
         =>
         (unmake-instance ?f)
         (make-instance ?facet of defclass-slot-facet
                        (parent ?p)
                        (translation-unit ?tu)
                        (kind ?kind)
                        (value $?value)))



(defrule identify-defclass-constructs::construct-defclass:full
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defclass 
                           ?name
                           ?comment
                           ?is-a
                           $?rest))
         ?isa <- (object (is-a expression)
                         (name ?is-a)
                         (contents is-a $?super-classes))
         =>
         (unmake-instance ?expr
                          ?isa)
         (make-instance ?expr of defclass-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment ?comment)
                        (superclasses $?super-classes)
                        (rest $?rest)))

(defrule identify-defclass-constructs::construct-defclass:no-comment
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defclass 
                           ?name
                           ?is-a
                           $?rest))
         ?isa <- (object (is-a expression)
                         (name ?is-a)
                         (contents is-a $?super-classes))
         =>
         (unmake-instance ?expr
                          ?isa)
         (make-instance ?expr of defclass-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment "")
                        (superclasses $?super-classes)
                        (rest $?rest)))
; after building the initial defclass-construct we can go through an identify the elements in rest
(defrule identify-defclass-constructs::identify-role
         (declare (salience 1))
         ?obj <- (object (is-a defclass-construct)
                         (rest ?role
                               $?rest))
         ?r <- (object (is-a expression)
                       (name ?role)
                       (contents role ?the-role))
         =>
         (unmake-instance ?r)
         (modify-instance ?obj
                          (role ?the-role)
                          (rest $?rest)))

(defrule identify-defclass-constructs::identify-pattern-match
         (declare (salience 1))
         ?obj <- (object (is-a defclass-construct)
                         (rest ?q
                               $?rest))
         (object (is-a expression)
                 (name ?q)
                 (contents pattern-match ?pm))
         =>
         (unmake-instance ?q)
         (modify-instance ?obj
                          (pattern-match-role ?pm)
                          (rest $?rest)))

(defrule identify-defclass-constructs::default-the-role
         (declare (salience -5000))
         ?x <- (object (is-a defclass-construct)
                       (role FALSE))
         =>
         (modify-instance ?x
                          (role concrete)))

(defrule identify-defclass-constructs::default-the-pattern-match
         (declare (salience -5000))
         ?x <- (object (is-a defclass-construct)
                       (pattern-match-role FALSE))
         =>
         (modify-instance ?x
                          (pattern-match-role reactive)))

(defrule identify-defclass-constructs::add-slot-declarations
         ?dc <- (object (is-a defclass-construct)
                        (rest ?target-slot
                              $?rest)
                        (slots $?slots))
         (object (is-a expression)
                 (name ?target-slot)
                 (contents slot|single-slot|multislot $?))
         =>
         (modify-instance ?dc
                          (rest $?rest)
                          (slots $?slots
                                 ?target-slot)))

(defrule identify-defclass-constructs::add-message-handlers
         "Add all of the remaining entries once we find the first message-handler expression"
         ?dc <- (object (is-a defclass-construct)
                        (rest ?target
                              $?docs)
                        (message-handlers $?handlers))
         (object (is-a expression)
                 (name ?target)
                 (contents message-handler $?))
         =>
         ; this is safe to do because clips requires message-handlers to come after all slots
         (modify-instance ?dc
                          (rest)
                          (message-handlers ?handlers
                                            ?target
                                            ?docs)))

; ----
; [x] defmethod construct
; ----
(defmodule identify-defmethod-constructs
           (import clips-common
                   ?ALL))
(defrule identify-defmethod-constructs::create-parameter-restriction:create-specific-parameter-restriction
         (object (is-a defmethod-construct)
                 (parameters ?params))
         (object (is-a expression)
                 (name ?params)
                 (contents $? ?target $?))
         (object (is-a expression)
                 (name ?target)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents ?var
                           $?rest))
         (object (is-a variable)
                 (name ?var))
         =>
         (unmake-instance ?target)
         (make-instance ?target of parameter-restriction
                        (parent ?p)
                        (translation-unit ?tu)
                        (target-variable ?var)
                        ; @todo implement support for differentiating between types and the query expression
                        (rest $?rest)))

(defrule identify-defmethod-constructs::create-defmethod-declaration
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmethod
                           ?name
                           ?params
                           $?actions))
         (object (is-a expression)
                 (name ?params))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmethod-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment "")
                        (parameters ?params)
                        (actions $?actions)))

(defrule identify-defmethod-constructs::create-defmethod-declaration:comment
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmethod
                           ?name
                           ?comment&:(stringp ?comment)
                           ?params
                           $?actions))
         (object (is-a expression)
                 (name ?params))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmethod-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment ?comment)
                        (parameters ?params)
                        (actions $?actions)))

(defrule identify-defmethod-constructs::create-defmethod-declaration:index
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmethod
                           ?name
                           ?index&:(integerp ?index)
                           ?params
                           $?actions))
         (object (is-a expression)
                 (name ?params))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmethod-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (index ?index)
                        (comment "")
                        (parameters ?params)
                        (actions $?actions)))

(defrule identify-defmethod-constructs::create-defmethod-declaration:index-and-comment
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmethod
                           ?name
                           ?index&:(integerp ?index)
                           ?comment&:(stringp ?comment)
                           ?params
                           $?actions))
         (object (is-a expression)
                 (name ?params))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmethod-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (index ?index)
                        (comment ?comment)
                        (parameters ?params)
                        (actions $?actions)))
(defrule identify-defmethod-constructs::connect-arguments
         (declare (salience -1))
         =>
         (focus identify-function-arguments))
; ----
; [x] definstances construct
; ----
(defmodule identify-definstances-constructs
           (import clips-common
                   ?ALL))
(defrule identify-definstances-constructs::make-instance-definition
         (object (is-a definstances-construct)
                 (instance-templates $? ?construct $?))
         (object (is-a expression)
                 (name ?construct)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents $?iname of ?class-name
                           $?overrides))
         =>
         (unmake-instance ?construct)
         (make-instance ?construct of instance-definition
                        (parent ?p)
                        (translation-unit ?tu)
                        (kind ?class-name)
                        (instance-name-expression ?iname)
                        (overrides ?overrides)))
(defrule identify-definstances-constructs::make-slot-override
         (object (is-a instance-definition)
                 (overrides $? ?override $?))
         (object (is-a expression)
                 (name ?override)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents ?slot-name-expression
                           $?expressions))
         =>
         (unmake-instance ?override)
         (make-instance ?override of slot-override
                        (parent ?p)
                        (translation-unit ?tu)
                        (kind ?slot-name-expression)
                        (expressions $?expressions)))



(defrule identify-definstances-constructs::create-definstances-construct:full
         (declare (salience 2))
         (object (is-a expression)
                 (contents definstances 
                           ?name
                           active
                           ?comment&:(stringp ?comment)
                           $?templates)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of definstances-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (do-active-make-instance TRUE)
                        (comment ?comment)
                        (instance-templates $?templates)))

(defrule identify-definstances-constructs::create-definstances-construct:no-active
         (declare (salience 2))
         (object (is-a expression)
                 (contents definstances 
                           ?name
                           ?comment&:(stringp ?comment)
                           $?templates)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of definstances-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment ?comment)
                        (instance-templates $?templates)))

(defrule identify-definstances-constructs::create-definstances-construct:active-only
         (declare (salience 1))
         (object (is-a expression)
                 (contents definstances 
                           ?name
                           active
                           $?templates)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of definstances-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (do-active-make-instance TRUE)
                        (title ?name)
                        (comment "")
                        (instance-templates $?templates)))

(defrule identify-definstances-constructs::create-definstances-construct
         (object (is-a expression)
                 (contents definstances 
                           ?name
                           $?templates)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of definstances-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment "")
                        (instance-templates $?templates)))


; ----
; [x] defmodule constructs
; ----
(defmodule identify-defmodule-constructs
           (import clips-common
                   ?ALL))

(defrule identify-defmodule-constructs::create-defmodule-with-doc-string
         (declare (salience 1))
         (object (is-a expression)
                 (translation-unit ?tu)
                 (name ?e)
                 (parent ?tu)
                 (contents defmodule 
                           ?module-name
                           ?doc-string&:(stringp ?doc-string)
                           $?specs))
         =>
         (unmake-instance ?e)
         (make-instance ?e of defmodule-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (comment ?doc-string)
                        (title ?module-name)
                        (port-specifications $?specs)))
(defrule identify-defmodule-constructs::create-defmodule
         (object (is-a expression)
                 (translation-unit ?tu)
                 (name ?e)
                 (parent ?tu)
                 (contents defmodule 
                           ?module-name
                           $?specs))
         =>
         (unmake-instance ?e)
         (make-instance ?e of defmodule-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (comment "")
                        (title ?module-name)
                        (port-specifications $?specs)))

(defrule identify-defmodule-constructs::identify-export-specification
         (object (is-a defmodule-construct)
                 (port-specifications $? ?target $?))
         (object (is-a expression)
                 (name ?target)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents export $?contents))
         =>
         (unmake-instance ?target)
         (make-instance ?target of export-specification
                        (parent ?p)
                        (translation-unit ?tu)
                        (port-item ?contents)))
(defrule identify-defmodule-constructs::identify-import-specification
         (object (is-a defmodule-construct)
                 (port-specifications $? ?target $?))
         (object (is-a expression)
                 (name ?target)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents import
                           ?module-name
                           $?contents))
         =>
         (unmake-instance ?target)
         (make-instance ?target of import-specification
                        (parent ?p)
                        (translation-unit ?tu)
                        (module-name ?module-name)
                        (port-item ?contents)))
; ----
; [x] defglobal construct
; ----

(defmodule identify-defglobal-constructs
           (import clips-common
                   ?ALL))

(defrule identify-defglobal-constructs::create-defglobal-construct-with-explicit-module
         (declare (salience 1))
         (object (is-a expression)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (contents defglobal 
                           ?module-name&:(symbolp ?module-name)
                           $?rest))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defglobal-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (defmodule-name ?module-name)
                        (assignments $?rest)))

(defrule identify-defglobal-constructs::create-defglobal-construct
         (object (is-a expression)
                 (name ?expr)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (contents defglobal 
                           $?rest))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defglobal-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (defmodule-name)
                        (assignments $?rest)))
(defrule identify-defglobal-constructs::create-assignment
         ?dgo <- (object (is-a defglobal-construct)
                         (name ?construct)
                         (translation-unit ?tu)
                         (assignments $?a ?var =(sym-cat "=") ?expr $?b))
         ?v <- (object (is-a expression)
                       (name ?expr))
         ?q <- (object (is-a variable)
                       (name ?var))
         =>
         (bind ?intermediary
               (make-instance of global-assignment
                              (parent ?construct)
                              (translation-unit ?tu)
                              (variable ?var)
                              (expression ?expr)))
         (modify-instance ?dgo
                          (assignments $?a ?intermediary $?b))
         (modify-instance ?v
                          (parent ?intermediary))
         (modify-instance ?q
                          (parent ?intermediary)))

; ----
; [x] deffunction construct
; ----
(defmodule identify-deffunction-constructs
           (import clips-common
                   ?ALL))
(defrule identify-deffunction-constructs::found-deffunction-full
         (declare (salience 2))
         ?q <- (object (is-a expression)
                       (contents deffunction 
                                 ?name
                                 ?comment&:(stringp ?comment)
                                 ?args
                                 $?actions)
                       (name ?expr)
                       (parent ?tu)
                       (translation-unit ?tu))
         =>
         (unmake-instance ?q)
         (make-instance ?expr of deffunction-construct
                        (comment ?comment)
                        (title ?name)
                        (translation-unit ?tu)
                        (parent ?tu)
                        (parameters ?args)
                        (actions $?actions))
         (focus identify-function-arguments))

(defrule identify-deffunction-constructs::found-deffunction-no-doc-string
         ?q <- (object (is-a expression)
                       (contents deffunction 
                                 ?name
                                 ?args
                                 $?actions)
                       (name ?expr)
                       (parent ?tu)
                       (translation-unit ?tu))
         =>
         (unmake-instance ?q)
         (make-instance ?expr of deffunction-construct
                        (comment "")
                        (title ?name)
                        (translation-unit ?tu)
                        (parent ?tu)
                        (parameters ?args)
                        (actions $?actions))
         ; opt in and identify those arguments
         (focus identify-function-arguments))

; ----
; [x] defgeneric construct
; ----

(defmodule identify-defgeneric-constructs
           (import clips-common
                   ?ALL))
(defrule identify-defgeneric-constructs::create-defgeneric-construct
         ?f <- (object (is-a expression)
                       (name ?expr)
                       (translation-unit ?tu)
                       (parent ?tu)
                       (contents defgeneric ?name))
         =>
         (unmake-instance ?f)
         (make-instance ?expr of defgeneric-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment "")))

(defrule identify-defgeneric-constructs::create-defgeneric-construct-with-comment
         (declare (salience 1))
         ?f <- (object (is-a expression)
                       (name ?expr)
                       (translation-unit ?tu)
                       (parent ?tu)
                       (contents defgeneric 
                                 ?name
                                 ?comment))

         =>
         (unmake-instance ?f)
         (make-instance ?expr of defgeneric-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?name)
                        (comment ?comment)))


; ----
; [x] common rules to decompose titles
; ----
(defmodule decompose-titles
           (import clips-common
                   ?ALL))
(defrule decompose-titles::try-decompose-title
         ?obj <- (object (is-a decomposable-title)
                         (title ?original-title)
                         (decomposed-title))
         =>
         ; split-once will return strings so we want to convert them back into fields
         (bind ?fields
               (create$))
         (progn$ (?a (split-once ?original-title
                                 ::))
                 (bind ?fields 
                       ?fields
                       (string-to-field ?a)))

         (modify-instance ?obj
                          (decomposed-title ?fields)))
; ----
; [x] deffacts construct
; ----

(defmodule identify-deffacts-constructs
           (import clips-common
                   ?ALL))

(defrule identify-deffacts-constructs::make-deffacts-construct:full
         (declare (salience 1))
         ?e <- (object (is-a expression)
                       (parent ?tu)
                       (translation-unit ?tu)
                       (name ?expr)
                       (contents deffacts
                                 ?name
                                 ?comment&:(stringp ?comment)
                                 $?patterns))
         =>
         (unmake-instance ?e)
         (make-instance ?expr of deffacts-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (patterns $?patterns)
                        (comment ?comment)))

(defrule identify-deffacts-constructs::make-deffacts-construct
         ?e <- (object (is-a expression)
                       (parent ?tu)
                       (translation-unit ?tu)
                       (name ?expr)
                       (contents deffacts
                                 ?name
                                 $?patterns))
         =>
         (unmake-instance ?e)
         (make-instance ?expr of deffacts-construct
                        (title ?name)
                        (parent ?tu)
                        (translation-unit ?tu)
                        (patterns $?patterns)
                        (comment "")))

(defrule identify-deffacts-constructs::make-rhs-pattern
         (object (is-a deffacts-construct)
                 (patterns $? ?rhs $?))
         (object (is-a expression)
                 (name ?rhs)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents ?first $?rest))
         =>
         (unmake-instance ?rhs)
         (make-instance ?rhs of rhs-pattern
                        (parent ?p)
                        (translation-unit ?tu)
                        (first ?first)
                        (rest $?rest)))

; in a later pass we need to connect deffacts up to the deftemplates and such
; ----
; [x] deftemplate construct
; ----
(defmodule identify-deftemplate-constructs
           (import clips-common
                   ?ALL))
(defrule identify-deftemplate-constructs::create-deftemplate-construct-full
         (declare (salience 1))
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents deftemplate
                           ?name
                           ?comment&:(stringp ?comment)
                           $?defs))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of deftemplate-construct
                        (title ?name)
                        (parent ?tu)
                        (translation-unit ?tu)
                        (comment ?comment)
                        (slot-definitions $?defs)))

(defrule identify-deftemplate-constructs::create-deftemplate-construct
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents deftemplate
                           ?name
                           $?defs))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of deftemplate-construct
                        (title ?name)
                        (parent ?tu)
                        (translation-unit ?tu)
                        (comment "")
                        (slot-definitions $?defs)))


(defrule identify-deftemplate-constructs::identify-deftemplate-slot
         (object (is-a deftemplate-construct)
                 (slot-definitions $? ?def $?))
         (object (is-a expression)
                 (name ?def)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents ?kind&slot|multislot $?rest))
         =>
         (unmake-instance ?def)
         (make-instance ?def of deftemplate-slot-definition
                        (parent ?p)
                        (translation-unit ?tu)
                        (kind ?kind)
                        (attributes $?rest)))
(defrule identify-deftemplate-constructs::identify-deftemplate-slot-attribute
         (object (is-a deftemplate-slot-definition)
                 (attributes $? ?x $?))
         (object (is-a expression)
                 (name ?x)
                 (parent ?p)
                 (translation-unit ?tu)
                 (contents ?kind $?rest))
         =>
         (unmake-instance ?x)
         (make-instance ?x of deftemplate-slot-attribute
                        (kind ?kind)
                        (parent ?p)
                        (translation-unit ?tu)
                        (value $?rest)))

; ----
; [x] defmessage-handler construct
; ----

(defmodule identify-defmessage-handler-constructs
           (import clips-common
                   ?ALL))
(defrule identify-defmessage-handler-constructs::make-deftemplate-handler-full
         (declare (salience 3))
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmessage-handler 
                           ?class-name
                           ?message-name
                           ?handler-type&:(symbolp ?handler-type)
                           ?comment&:(stringp ?comment)
                           ?parameters
                           $?actions))
         (object (is-a expression)
                 (name ?parameters))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmessage-handler-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?class-name)
                        (message-name ?message-name)
                        (handler-type ?handler-type)
                        (comment ?comment)
                        (parameters ?parameters)
                        (actions $?actions))
         (focus identify-function-arguments))

(defrule identify-defmessage-handler-constructs::make-deftemplate-handler:no-comment
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmessage-handler 
                           ?class-name
                           ?message-name
                           ?handler-type&:(symbolp ?handler-type)
                           ?parameters
                           $?actions))
         (object (is-a expression)
                 (name ?parameters))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmessage-handler-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?class-name)
                        (message-name ?message-name)
                        (handler-type ?handler-type)
                        (comment "")
                        (parameters ?parameters)
                        (actions $?actions))
         (focus identify-function-arguments))

(defrule identify-defmessage-handler-constructs::make-deftemplate-handler
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmessage-handler 
                           ?class-name
                           ?message-name
                           ?parameters
                           $?actions))
         (object (is-a expression)
                 (name ?parameters))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmessage-handler-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?class-name)
                        (message-name ?message-name)
                        (handler-type primary)
                        (comment "")
                        (parameters ?parameters)
                        (actions $?actions))
         (focus identify-function-arguments))

(defrule identify-defmessage-handler-constructs::make-deftemplate-handler:comment-only
         (object (is-a expression)
                 (parent ?tu)
                 (translation-unit ?tu)
                 (name ?expr)
                 (contents defmessage-handler 
                           ?class-name
                           ?message-name
                           ?comment&:(stringp ?comment)
                           ?parameters
                           $?actions))
         (object (is-a expression)
                 (name ?parameters))
         =>
         (unmake-instance ?expr)
         (make-instance ?expr of defmessage-handler-construct
                        (parent ?tu)
                        (translation-unit ?tu)
                        (title ?class-name)
                        (message-name ?message-name)
                        (handler-type primary)
                        (comment ?comment)
                        (parameters ?parameters)
                        (actions $?actions))
         (focus identify-function-arguments))



; ----
(defmodule identify-function-arguments
           (import clips-common
                   ?ALL))
(deftemplate identify-function-arguments::parameter-variable-link
             (slot owning-construct
                   (default ?NONE))
             (slot parameter-variable
                   (default ?NONE))
             (slot action-variable
                   (default ?NONE))
             (slot variable-title
                   (type SYMBOL)
                   (default ?NONE)))
(defrule identify-function-arguments::convert-defmethod-args:has-args
         (object (is-a has-parameters)
                 (parameters ?params))
         ?a <- (object (is-a expression)
                       (name ?params)
                       (parent ?p)
                       (translation-unit ?tu)
                       (contents $?singles 
                                 ?last))
         (object (is-a parameter-restriction)
                 (name ?last)
                 (target-variable ?x))
         (object (is-a variable)
                 (name ?x)
                 (is-multifield ?is-mf))
         =>
         (unmake-instance ?a)
         (make-instance ?params of function-arguments
                        (parent ?p)
                        (translation-unit ?tu)
                        (singlefield-arguments $?singles
                                               (if (not ?is-mf) then
                                                 ?last
                                                 else
                                                 (create$)))
                        (multifield-argument (if ?is-mf then ?last
                                               else
                                               (create$)))))
(defrule identify-function-arguments::convert-deffunctions-args:has-args
         (object (is-a has-parameters)
                 (parameters ?params))
         ?a <- (object (is-a expression)
                       (name ?params)
                       (parent ?p)
                       (translation-unit ?tu)
                       (contents $?singles 
                                 ?last))
         (object (is-a variable)
                 (name ?last)
                 (is-multifield ?is-mf))
         =>
         (unmake-instance ?a)
         (make-instance ?params of function-arguments
                        (parent ?p)
                        (translation-unit ?tu)
                        (singlefield-arguments $?singles
                                               (if (not ?is-mf) then
                                                 ?last
                                                 else
                                                 (create$)))
                        (multifield-argument (if ?is-mf then ?last
                                               else
                                               (create$)))))

(defrule identify-function-arguments::convert-deffunctions-args:has-no-args
         (object (is-a has-parameters)
                 (parameters ?params))
         ?a <- (object (is-a expression)
                       (name ?params)
                       (parent ?p)
                       (translation-unit ?tu)
                       (contents))
         =>
         (unmake-instance ?a)
         (make-instance ?params of function-arguments
                        (parent ?p)
                        (translation-unit ?tu)
                        (singlefield-arguments)
                        (multifield-argument)))

(defrule identify-function-arguments::connect-function-parameters-to-action-body
         (object (is-a function-arguments)
                 (parent ?function)
                 (name ?fa)
                 (singlefield-arguments $?
                                        ?var 
                                        $?))
         (object (is-a variable)
                 (name ?var)
                 (value ?proc-arg))
         (object (is-a variable)
                 (parent ?expr)
                 (value ?proc-arg)
                 (name ?target-variable))
         (test (and (send ?target-variable
                          isa-parent
                          ?function)
                    (not (send ?target-variable
                               isa-parent
                               ?fa))))
         =>
         (assert (parameter-variable-link (owning-construct ?function)
                                          (parameter-variable ?var)
                                          (action-variable ?target-variable)
                                          (variable-title ?proc-arg))))

(defrule identify-function-arguments::connect-method-parameters-to-action-body
         (object (is-a function-arguments)
                 (parent ?function)
                 (name ?fa)
                 (singlefield-arguments $?
                                        ?var 
                                        $?))
         (object (is-a parameter-restriction)
                 (name ?var)
                 (target-variable ?x))
         (object (is-a variable)
                 (name ?x)
                 (value ?proc-arg))
         (object (is-a variable)
                 (parent ?expr)
                 (value ?proc-arg)
                 (name ?target-variable))
         (test (and (send ?target-variable
                          isa-parent
                          ?function)
                    (not (send ?target-variable
                               isa-parent
                               ?fa))))
         =>
         (assert (parameter-variable-link (owning-construct ?function)
                                          (parameter-variable ?var)
                                          (action-variable ?target-variable)
                                          (variable-title ?proc-arg))))
            
(defrule identify-function-arguments::connect-wild-parameter
         (object (is-a function-arguments)
                 (parent ?function)
                 (name ?fa)
                 (multifield-argument $?
                                       ?var 
                                       $?))
         (object (is-a variable)
                 (name ?var)
                 (value ?proc-arg))
         (object (is-a variable)
                 (parent ?expr)
                 (value =(demultifield-variable ?proc-arg))
                 (name ?target-variable))
         (test (and (send ?target-variable
                          isa-parent
                          ?function)
                    (not (send ?target-variable
                               isa-parent
                               ?fa))))
         =>
         (assert (parameter-variable-link (owning-construct ?function)
                                          (parameter-variable ?var)
                                          (action-variable ?target-variable)
                                          (variable-title (demultifield-variable ?proc-arg)))))

(defrule identify-function-arguments::connect-wild-parameter:method
         (object (is-a function-arguments)
                 (parent ?function)
                 (name ?fa)
                 (multifield-argument $?
                                       ?var 
                                       $?))
         (object (is-a parameter-restriction)
                 (name ?var)
                 (target-variable ?x))
         (object (is-a variable)
                 (name ?x)
                 (value ?proc-arg))
         (object (is-a variable)
                 (parent ?expr)
                 (value =(demultifield-variable ?proc-arg))
                 (name ?target-variable))
         (test (and (send ?target-variable
                          isa-parent
                          ?function)
                    (not (send ?target-variable
                               isa-parent
                               ?fa))))
         =>
         (assert (parameter-variable-link (owning-construct ?function)
                                          (parameter-variable ?var)
                                          (action-variable ?target-variable)
                                          (variable-title (demultifield-variable ?proc-arg)))))

(defrule identify-function-arguments::perform-connection-linkage
         ?f <- (parameter-variable-link (parameter-variable ?var)
                                        (action-variable ?location)
                                        (variable-title ?title))
         ?v <- (object (is-a variable)
                       (name ?location)
                       (parent ?p)
                       (translation-unit ?tu))
         =>
         (retract ?f)
         (unmake-instance ?v)
         (make-instance ?location of argument-link
                        (parent ?p)
                        (translation-unit ?tu)
                        (argument ?var)
                        (variable-title ?title)))
; ----
(defmodule clips
           "top-level clips module that is used for parsing functionality"
           (import common
                   ?ALL)
           (import tokenizer
                   ?ALL)
           (import constraint-identification
                   ?ALL)
           (import wildcard-identification
                   ?ALL)
           (import variable-identification
                   ?ALL)
           (import clips-common
                   ?ALL)
           (export ?ALL))

(defglobal clips
           ?*constructs-to-identify* = (create$ identify-defmodule-constructs
                                                identify-defglobal-constructs
                                                identify-deffunction-constructs
                                                identify-defgeneric-constructs
                                                identify-deffacts-constructs
                                                identify-deftemplate-constructs
                                                identify-defrule-constructs
                                                identify-defmethod-constructs
                                                identify-defclass-constructs
                                                identify-definstances-constructs
                                                identify-defmessage-handler-constructs)
           ?*module-passes* = (create$ tokenizer
                                       raise-constants
                                       constraint-identification
                                       wildcard-identification
                                       variable-identification
                                       ?*constructs-to-identify*
                                       decompose-titles
                                       finish-translation-unit-processing))


(defrule clips::do-clips-parsing
         (object (is-a translation-unit)
                 (status UNPROCESSED)
                 (valid TRUE))
         =>
         ; this design should allow one to load files after the fact
         ; linkage would take place after parsing is done!
         (printout stderr
                   "Found an unprocessed translation-unit!" crlf)
         (focus (expand$ ?*module-passes*)))


(defrule clips::leave-clips
         (declare (salience -10000))
         =>
         (printout stderr
                   "leaving clips module" crlf))

(defrule clips::enter-clips
         (declare (salience 10000))
         =>
         (printout stderr
                   "entering clips module" crlf))

