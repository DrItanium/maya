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
(deftemplate combination-generator
             (slot id
                   (type SYMBOL)
                   (default-dynamic (gensym*)))
             (slot zero
                   (default ?NONE))
             (slot one
                   (default ?NONE))
             (slot length
                   (type INTEGER)
                   (range 1 ?VARIABLE)
                   (default ?NONE)))

(deftemplate combination
             (slot parent
                   (type SYMBOL)
                   (default ?NONE))
             (multislot elements)
             (slot sum
                   (type SYMBOL
                         INTEGER)
                   (allowed-symbols FALSE)))

(deffacts generator-expressions
          (combination-generator (id four-instructions:words)
                                 (zero 1)
                                 (one 2)
                                 (length 4))
          (combination-generator (id eight-instructions:words)
                                 (zero 1)
                                 (one 2)
                                 (length 8))
          (combination-generator (id four-instructions:bytes)
                                 (zero 4)
                                 (one 8)
                                 (length 4))
          (combination-generator (id eight-instructions:bytes)
                                 (zero 4)
                                 (one 8)
                                 (length 8)))

(defrule generate-initial-combination
         (combination-generator (id ?id)
                                (zero ?zero)
                                (one ?one))
         =>
         (assert (combination (parent ?id)
                              (elements ?zero))
                 (combination (parent ?id)
                              (elements ?one))))

(defrule next-generation-combination
         ?f <- (combination (parent ?id)
                            (elements $?items))
         (combination-generator (id ?id)
                                (length ?length)
                                (zero ?zero)
                                (one ?one))
         (test (< (length$ ?items)
                  ?length))
         =>
         (duplicate ?f
                    (elements $?items 
                              ?zero))
         (modify ?f
                 (elements $?items 
                           ?one)))

(defrule do-summation
         ?f <- (combination (parent ?id)
                            (elements $?items)
                            (sum FALSE))
         (combination-generator (id ?id)
                                (length =(length$ ?items))
                                (zero ?zero&:(numberp ?zero))
                                (one ?one&:(numberp ?one)))
         =>
         (modify ?f 
                 (sum (+ (expand$ ?items)))))
