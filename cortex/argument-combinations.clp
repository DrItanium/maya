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

; given a series of symbols, we can construct the series of combinations
(deftemplate stage
             (slot current
                   (type SYMBOL)
                   (default ?NONE))
             (multislot rest
                        (type SYMBOL)
                        (default ?NONE)))
(deftemplate combination
             (slot sum
                   (type INTEGER)
                   (default ?NONE))
             (multislot contents
                        (type INTEGER)
                        (default ?NONE))
             (multislot unused-registers
                        (type SYMBOL))
             (multislot used-registers
                        (type SYMBOL))
             (multislot aligned-registers
                        (type SYMBOL))
             (multislot unaligned-registers
                        (type SYMBOL))
             (multislot free-registers
                        (type SYMBOL)
                        (default g0 g1 g2 g3 g4 g5 g6 g7 g8 g9 g10 g11)))

(deffacts base-combinations
          (stage (current build-register-combinations)
                 (rest construct-combinations
                       fuse-alignment
                       normalize-combinations
                       assign-registers
                       check-alignment
                       ))
          (aligned-registers g0 g1 g2 g3 
                             g4 g5 g6 g7 
                             g8 g9 g10 g11
                             g0g1 g2g3 
                             g4g5 g6g7 
                             g8g9 g10g11
                             g0g1g2
                             g4g5g6
                             g8g9g10
                             g0g1g2g3 
                             g4g5g6g7 
                             g8g9g10g11)
          (combination (sum 1)
                       (contents 1))
          (combination (sum 2)
                       (contents 2))
          ; base 3 is aligned on quad boundaries
          (combination (sum 3)
                       (contents 3 0))
          (combination (sum 4)
                       (contents 4))
          )


(defrule build-new-combination
         (stage (current construct-combinations))
         (combination (sum ?sa)
                      (contents $?a))
         (combination (sum ?sb)
                      (contents $?b))
         (test (<= (+ ?sa ?sb)
                   12))
         (test (<= (+ (length$ ?a)
                      (length$ ?b))
                   12))

         =>
         (assert (combination (sum (+ ?sa
                                      ?sb))
                              (contents ?a 
                                        ?b))))
(defrule fuse-single-to-zero
         (stage (current fuse-alignment))
         ; we can merge 0 1 into 1
         ?f <- (combination (contents $?a 0 1 $?b))
         =>
         (modify ?f
                 (contents $?a 1 $?b)))
(defrule add-zero-to-combination
         (stage (current normalize-combinations))
         ?f <- (combination (contents $?a))
         (test (< (length$ ?a)
                  12))
         =>
         (modify ?f
                 (contents $?a 0)))

(defrule map-zero-to-free
         (declare (salience 10))
         (stage (current assign-registers))
         ?f <- (combination (contents 0 $?a)
                            (unused-registers $?b)
                            (free-registers ?c 
                                            $?d))
         => 
         (modify ?f
                 (contents $?a)
                 (unused-registers $?b 
                                   ?c)
                 (free-registers $?d)))

(defrule map-zero-to-nothing
         "in some cases we have zero's that are not actually useful, so drop those cases"
         (stage (current assign-registers))
         ?f <- (combination (contents 0 $?a)
                            (free-registers))
         =>
         (modify ?f
                 (contents $?a)))

(defrule map-registers
         (stage (current assign-registers))
         ?f <- (combination (contents ?count&~0
                                      $?a)
                            (used-registers $?b)
                            (free-registers $?c
                                            $?d))
         (test (= (length$ ?c)
                  ?count))
         =>
         (modify ?f
                 (contents $?a)
                 (used-registers $?b 
                                 (sym-cat (expand$ ?c)))
                 (free-registers $?d)))

(defrule identify-aligned-register
         (stage (current check-alignment))
         ?f <- (combination (used-registers $? ?a $?)
                            (aligned-registers $?b))
         (test (not (member$ ?a
                             $?b)))
         (aligned-registers $? ?a $?)
         =>
         (modify ?f
                 (aligned-registers $?b 
                                    ?a)))

(defrule identify-unaligned-register
         (stage (current check-alignment))
         ?f <- (combination (used-registers $? ?a $?)
                            (unaligned-registers $?b))
         (aligned-registers $?c)
         (test (not (member$ ?a
                             $?b)))
         (test (not (member$ ?a
                             $?c)))
         =>
         (modify ?f 
                 (unaligned-registers $?b
                                      ?a)))

(defrule next-stage
         (declare (salience -10000))
         ?f <- (stage (rest ?next
                            $?rest))
         =>
         (modify ?f
                 (current ?next)
                 (rest $?rest)))
