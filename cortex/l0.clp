;maya
;Copyright (c) 2012-2026, Joshua Scoggins
;All rights reserved.
;
;Redistribution and use in source and binary forms, with or without ;modification, are permitted provided that the following conditions are met:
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
(defmodule lang0-common
           (import common
                   ?ALL)
           (import tokenizer
                   ?ALL)
           (export ?ALL))

;-----
(defclass lang0-common::has-named-body-field
  (is-a USER)
  (slot title
        (type INSTANCE-NAME)
        (visibility public)
        (default ?NONE)))
(defclass lang0-common::construct
  (is-a has-parent)
  (slot meaningful-parent
        (type INSTANCE
              SYMBOL)
        (visibility public)
        (allowed-symbols FALSE))
  (slot translation-unit
        (type INSTANCE
              SYMBOL)
        (allowed-symbols FALSE))
  (message-handler get-meaningful-parents primary))

(defmessage-handler lang0-common::construct
                    get-meaningful-parents primary
                    "get the meaningful parents of this construct (does not include this construct though!)"
                    ()
                    (create$ (send ?self:meaningful-parent
                                   get-meaningful-parents)
                             ?self:meaningful-parent))
(defmessage-handler tokenizer::translation-unit
                    get-meaningful-parents primary
                    ()
                    ; stop here
                    (create$))
; fallback
(defmessage-handler PRIMITIVE get-meaningful-parents primary () (create$))



(defclass lang0-common::named-construct
  (is-a construct
        has-named-body-field)
  (message-handler form-full-name primary))


(defclass lang0-common::routine-header
  (is-a named-construct
        has-comment)
  (role abstract)
  (pattern-match non-reactive)
  (slot result
        (type INSTANCE)
        (default ?NONE))
  (slot args
        (type INSTANCE)
        (default ?NONE)))

(defmessage-handler lang0-common::named-construct
                    form-full-name primary
                    ()
                    (format nil
                            "%s::[%s]"
                            (send ?self:meaningful-parent
                                  form-full-name)
                            (instance-name-to-symbol ?self:title)))

(defmessage-handler tokenizer::translation-unit
                    form-full-name primary
                    ()
                    ?self:path)

(defclass lang0-common::routine
  (is-a routine-header
        container)
  (role concrete)
  (pattern-match reactive))





(defclass lang0-common::extern-routine
  (is-a routine-header)
  (role concrete)
  (pattern-match reactive))

(defclass lang0-common::routine-argument-block
  (is-a container))

(defclass lang0-common::routine-result-information
  (is-a container))

(defclass lang0-common::routine-argument
  (is-a has-parent
        has-kind)
  (slot variable
        (type INSTANCE)
        (default ?NONE)))
; ---
; error handling
; ---
(defglobal lang0-common
           ?*display-info-messages* = FALSE)
(defclass lang0-common::diagnostic
          (is-a USER)
          (slot message-format-string
                (type STRING)
                (default ?NONE))
          (message-handler issue primary))
(deffunction lang0-common::convert-arg-to-valid-diagnostic-field
             (?arg)
             (if (lexemep ?arg) then 
               ?arg 
               else
               (if (instance-namep ?arg) then 
                         (format nil 
                                 "[%s]" 
                                 (instance-name-to-symbol ?arg))
                         else
                         (str-cat ?arg))))

(defmessage-handler lang0-common::diagnostic
                    issue primary
                    (?class $?args)
                    ; first process the arguments to make sure they are valid
                    (bind ?results
                          (create$))
                    (progn$ (?arg $?args) 
                            (bind ?results
                                  ?results
                                  (convert-arg-to-valid-diagnostic-field ?arg)))

                    (bind ?msg
                          (format nil
                                  ?self:message-format-string
                                  (expand$ ?results)))
                    (if (switch ?class
                                (case INFO then ?*display-info-messages*)
                                (default TRUE)) then
                      (printout stderr
                                ?class ": " (instance-name ?self) ": " ?msg crlf))
                    (if (eq ?class 
                            ERROR) then
                      (printout stderr 
                                "Halting..." crlf)
                      (halt)))








;-----
(definstances lang0-common::errors
              ([BAD-ROUTINE-ARGUMENT-BLOCK-ARGS] of diagnostic
                                            (message-format-string 
                                              "The routine %s has an invalid (or missing) argument body. The bad argument %s which is not a valid routine-argument sub-expression"))
              ([ROUTINE-MISSING-DOC-STRING] of diagnostic
                                            (message-format-string "Routine %g is missing it's doc-string. Please add it after the name (even if it is empty)"))
              )
(defmodule lang0-identify-routines
           (import lang0-common
                   ?ALL)
           (import variable-identification
                   ?ALL)
           (export ?ALL))
(defrule lang0-identify-routines::identify-routine
         "regardless of layer, identify a given routine"
         ?f <- (object (is-a expression)
                       (parent ?p)
                       (name ?expr)
                       (contents routine
                                 ?name
                                 ?documentation
                                 ?result
                                 ?args
                                 $?body))
         ?tok <- (object (is-a token)
                         (name ?name)
                         (kind INSTANCE_NAME)
                         (value ?real-name))
         ?ret-info <- (object (is-a expression)
                              (name ?result)
                              (contents result 
                                        $?result-info))
         ?a <- (object (is-a expression)
                          (name ?args)
                          (contents $?fields))
         =>
         (if (not (stringp ?documentation)) then
           (send [ROUTINE-MISSING-DOC-STRING] issue ERROR 
                 ?name))
         (unmake-instance ?f
                          ?tok
                          ?a
                          ?ret-info)
         (make-instance ?expr of routine
                        (parent ?p)
                        (title ?real-name)
                        (comment ?documentation)
                        (result (make-instance ?result of routine-result-information
                                               (parent ?expr)
                                               (contents $?result-info)))
                        (args (make-instance ?args of routine-argument-block
                                             (parent ?expr)
                                             (contents $?fields)))
                        (contents ?body)))
; ---
(defrule lang0-identify-routines::identify-routine-argument
         (object (is-a routine-argument-block)
                 (name ?rab)
                 (contents $? ?target $?))
         ?obj <- (object (is-a expression)
                         (name ?target)
                         (parent ?rab)
                         (contents ?variable 
                                   ?kind))
         (object (is-a variable)
                 (name ?variable))
         =>
         (unmake-instance ?obj)
         (make-instance ?target of routine-argument
                        (parent ?rab)
                        (variable ?variable)
                        (kind ?kind)))

(defrule lang0-identify-routines::identify-bad-routine-argument
         (object (is-a routine-argument-block)
                 (name ?rab)
                 (parent ?routine)
                 (contents $? ?target $?))
         (test (not (instancep ?target)))
         (object (is-a routine)
                 (name ?routine)
                 (title ?title))
         =>
         (send [BAD-ROUTINE-ARGUMENT-BLOCK-ARGS] issue 
               ERROR
               ?title 
               (str-cat ?target)))

; ---
(deftemplate lang0-identify-routines::meaningful-parent-finder
             (slot target-routine
                   (type INSTANCE)
                   (default ?NONE))
             (slot target-parent
                   (type INSTANCE
                         SYMBOL)
                   (default ?NONE)))

(defrule lang0-identify-routines::identify-meaningful-parent-start
         "Need to look for the closest parent expression scope that has meaning to us, do a recursive search through rules to find an appropriate parent"
         (object (is-a construct)
                 (parent ?parent)
                 (name ?routine)
                 (meaningful-parent FALSE))
         =>
         (assert (meaningful-parent-finder (target-routine ?routine)
                                           (target-parent ?parent))))
(defrule lang0-identify-routines::identify-meaningful-parent:match-routine
         "Found a parent routine or translation-unit!"
         (declare (salience 1))
         ?f <- (meaningful-parent-finder (target-routine ?routine)
                                         (target-parent ?parent))
         (object (is-a routine)
                 (name ?parent))
         ?k <- (object (is-a routine)
                       (name ?routine)
                       (meaningful-parent FALSE))
         =>
         (retract ?f)
         (modify-instance ?k
                          (meaningful-parent ?parent)))
(defrule lang0-identify-routines::identify-meaningful-parent:match-tu
         "Found a parent translation-unit!"
         (declare (salience 1))
         ?f <- (meaningful-parent-finder (target-routine ?routine)
                                         (target-parent ?parent))
         (object (is-a translation-unit)
                 (name ?parent))
         ?k <- (object (is-a routine)
                       (name ?routine)
                       (meaningful-parent FALSE))
         =>
         (retract ?f)
         (modify-instance ?k
                          (translation-unit ?parent)
                          (meaningful-parent ?parent)))
(defrule lang0-identify-routines::identify-meaningful-parent:no-match
         ?f <- (meaningful-parent-finder (target-routine ?routine)
                                         (target-parent ?parent))
         (object (name ?parent)
                 (parent ?next))
         =>
         (modify ?f
                 (target-parent ?next)))

; top level things have an appropriate translation-unit already specified so we can leverage that to walk down the chains to propagate the translation units
(defrule lang0-identify-routines::specify-translation-unit-to-nested-things
         ?routine <- (object (is-a construct)
                             (meaningful-parent ?p)
                             (translation-unit FALSE))
         (object (is-a construct)
                 (name ?p)
                 (translation-unit ?tu&~FALSE))
         =>
         (modify-instance ?routine
                          (translation-unit ?tu)))

; ---
(defmodule lang0-identify-builtin-expressions
           (import lang0-common
                   ?ALL)
           (import variable-identification
                   ?ALL)
           (export ?ALL))

(defclass lang0-common::builtin-expression
  (is-a container)
  (slot title
        (type SYMBOL)
        (storage local)
        (visibility public)
        (default ?NONE)))
(defclass lang0-common::call-expression
  (is-a builtin-expression)
  (slot title
        (source composite)
        (storage shared)
        (access initialize-only)
        (default call))
  (slot destination
        (type INSTANCE)
        (default ?NONE)))
(defclass lang0-common::target-named-body
  (is-a has-parent
        has-named-body-field))


(defrule lang0-identify-builtin-expressions::identify-call-expression
         ?obj <- (object (is-a expression)
                         (contents call 
                                   ?target ; variable or direct-name so we need to keep a hold onto it
                                   $?args)
                         (name ?expr)
                         (parent ?p))
         =>
         (unmake-instance ?obj)
         (make-instance ?expr of call-expression
                        (parent ?p)
                        (destination ?target)
                        (contents $?args)))
(defrule lang0-identify-builtin-expressions::convert-instance-name-token-from-destination-field
         (object (is-a call-expression)
                 (destination ?t))
         ?tok <- (object (is-a token)
                         (name ?t)
                         (parent ?p)
                         (kind INSTANCE_NAME)
                         (value ?real-name))
         =>
         ; cannot just place the instance-name in the slot as it would become ambiguous
         (unmake-instance ?tok)
         (make-instance ?t of target-named-body
                        (parent ?p)
                        (title ?real-name)))
; ---

(defmodule finish-lang0-parsing
           "Last stage in the lang0 processing setup which marks the translation-unit as parsed"
           (import lang0-common
                   ?ALL)
           (import tokenizer
                   defclass translation-unit))

(defrule finish-lang0-parsing::finish-up
         ?obj <- (object (is-a translation-unit)
                         (status TOKENIZED))
         =>
         (modify-instance ?obj
                          (status PARSED)))
; ---
(defmodule lang0-display-results
           (import tokenizer
                   defclass translation-unit expression)
           (import lang0-common
                   defclass routine))

(defrule lang0-display-results::display-routine
         ?routine <- (object (is-a routine)
                             (title ?title)
                             (meaningful-parent ?parent)
                             (translation-unit ?tu))
         (object (is-a translation-unit)
                 (name ?tu)
                 (path ?path))
         =>
         (printout stderr
                   "Routine: " ?title crlf
                   tab "translation unit: " ?path crlf
                   tab "Full name: " (send ?routine 
                                           form-full-name) crlf
                   tab "Locality: " (if (eq ?parent
                                            ?tu) 
                                      then top-level 
                                      else nested) crlf))




(defrule lang0-display-results::display-unknown-top-levels
         (object (is-a translation-unit)
                 (name ?tu)
                 (path ?path))
         (object (is-a expression)
                 (parent ?tu)
                 (name ?name)
                 (contents ?first $?))
         =>
         (printout stderr
                   "Unknown top-level expression: " ?path " :: " ?name " -> (" ?first " ...)" crlf))
; ---
(defmodule lang0
           "top-level lang0 module that is used for parsing functionality"
           (import common
                   ?ALL)
           (import tokenizer
                   ?ALL)
           (import lang0-common
                   ?ALL)
           (import lang0-identify-routines
                   ?ALL)
           (import lang0-identify-builtin-expressions
                   ?ALL)
           (export ?ALL))

(defglobal lang0
           ?*module-passes* = (create$ tokenizer
                                       raise-constants
                                       constraint-identification
                                       wildcard-identification
                                       variable-identification
                                       lang0-identify-routines
                                       lang0-identify-builtin-expressions
                                       ; diagnostics
                                       lang0-display-results
                                       ; last thing
                                       finish-lang0-parsing))


(defrule lang0::do-lang0-processing
         (object (is-a translation-unit)
                 (status UNPROCESSED)
                 (valid TRUE))
         =>
         ; this design should allow one to load files after the fact
         ; linkage would take place after parsing is done!
         (printout stderr
                   "Found an unprocessed translation-unit!" crlf)
         (focus (expand$ ?*module-passes*)))


(defrule lang0::leave-lang0
         (declare (salience -10000))
         =>
         (printout stderr
                   "leaving lang0 module" crlf))

(defrule lang0::enter-lang0
         (declare (salience 10000))
         =>
         (printout stderr
                   "entering lang0 module" crlf))

