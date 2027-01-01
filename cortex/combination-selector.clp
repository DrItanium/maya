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

; convert two sizes (4 and 8 byte into 0 and 1 respectively) to generate sequences of instructions
(include cortex/common.clp)
(defmodule MAIN
           (import common
                   ?ALL))
(defclass combination-generator
  (is-a USER)
  (slot zero
        (default ?NONE))
  (slot one
        (default ?NONE))
  (slot length
        (type INTEGER)
        (range 1 ?VARIABLE)
        (default ?NONE))
  (slot keep-intermediates
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE)))

(defclass combination
  (is-a has-parent)
  (multislot elements)
  (slot finished
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE)))

(defclass single-element
  (is-a USER)
  (slot value
        (default ?NONE)))
(defclass multi-element
  (is-a USER)
  (multislot contents
             (default ?NONE)))
(definstances combination-generators
              ([normal-i960-instruction] of single-element
                                    (value 4))
              ; it is the same as two i960 instructions
              ([memb-displacement-instruction] of multi-element
                                               (contents [normal-i960-instruction]
                                                         [normal-i960-instruction]))
              (of combination-generator
                  (zero [normal-i960-instruction])
                  (one [memb-displacement-instruction])
                  (length 8)
                  (keep-intermediates TRUE))
              )


(defrule generate-initial-combination
         (object (is-a combination-generator) 
                 (name ?id)
                 (zero ?zero)
                 (one ?one))
         =>
         (make-instance of combination
                        (parent ?id)
                        (elements ?zero))
         (make-instance of combination
                        (parent ?id)
                        (elements ?one)))

(defrule next-generation-combination
         ?f <- (object (is-a combination)
                       (parent ?id)
                       (elements $?items)
                       (finished FALSE))
         (object (is-a combination-generator)
                 (name ?id)
                 (length ?length)
                 (zero ?zero)
                 (one ?one)
                 (keep-intermediates ?ki))
         (test (< (length$ ?items)
                  ?length))
         =>
         (duplicate-instance ?f
                             (elements $?items
                                       ?one))
         (if ?ki then
           (duplicate-instance ?f
                               (elements $?items
                                         ?zero))
           (modify-instance ?f
                            (finished TRUE))
           else
           (modify-instance ?f
                            (elements $?items
                                      ?zero))))
(defrule mark-combination-finished
         ?f <- (object (is-a combination)
                       (parent ?generator)
                       (elements $?items)
                       (finished FALSE))
         (object (is-a combination-generator)
                 (name ?generator)
                 (length =(length$ ?items)))
         =>
         (modify-instance ?f
                          (finished TRUE)))


(defrule create-expanded-combination
         (object (is-a combination)
                 (parent ?generator)
                 (elements $?items)
                 (finished TRUE)
                 (name ?comb))
         (object (is-a combination-generator)
                 (name ?generator))
         =>
         ; create different algorithms to test
         (assert (expanded-combination (make-instance of combination
                                                      (parent ?comb)
                                                      (elements greedy $?items)
                                                      (finished FALSE))))
         )
; greedy algorithm
(defrule greedy-capture-four-elements
         (expanded-combination ?comb)
         ?v <- (object (is-a combination)
                       (parent ?orig)
                       (name ?comb)
                       (elements $?before greedy $?choice $?rest))
         (test (= (length$ ?choice) 
                  4))
         =>
         (modify-instance ?v
                          (elements $?before
                                    (make-instance of combination
                                                   (parent ?comb)
                                                   (elements $?choice)
                                                   (finished TRUE))

                                    (if (< 0 (length$ ?rest) 4) then
                                      (make-instance of combination
                                                     (parent ?comb)
                                                     (elements $?rest)
                                                     (finished TRUE))
                                      else
                                      (switch (length$ ?rest)
                                              (case 0 then (create$))
                                              (default (create$ greedy 
                                                                $?rest)))))))

(defrule finished-expanded-element
         (declare (salience -1000))
         (expanded-combination ?comb)
         ?v <- (object (is-a combination)
                       (parent ?orig)
                       (name ?comb)
                       (finished FALSE))
         =>
         (modify-instance ?v
                          (finished TRUE)))

