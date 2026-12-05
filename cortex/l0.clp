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

(defclass lang0::register
  (is-a USER)
  (slot group
        (type SYMBOL)
        (storage shared)
        (visibility public)
        (access read-only)
        (default MUST-OVERRIDE-IN-CHILD-CLASS))
  (slot index
        (type INTEGER)
        (storage local)
        (visibility public)
        (range 0 31)
        (access initialize-only)
        (default ?NONE)))

(defclass lang0::general-purpose-register
  (is-a register)
  (slot group
        (source composite)
        (default general-purpose-register))
  (slot is-local
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE)
        (storage local)
        (visibility public)
        (access initialize-only))
  (message-handler init after))

(defmessage-handler lang0::general-purpose-register
                    init
                    after
                    ()
                    (bind ?self:is-local
                          (< ?self:index 
                             16)))
(defclass lang0::floating-point-register
  (is-a register)
  (slot group
        (source composite)
        (default floating-point-register)))

(definstances lang0::registers
              (pfp of general-purpose-register (index 0))
              (sp of general-purpose-register (index 1))
              (rip of general-purpose-register (index 2))
              (r3 of general-purpose-register (index 3))
              (r4 of general-purpose-register (index 4))
              (r5 of general-purpose-register (index 5))
              (r6 of general-purpose-register (index 6))
              (r7 of general-purpose-register (index 7))
              (r8 of general-purpose-register (index 8))
              (r9 of general-purpose-register (index 9))
              (r10 of general-purpose-register (index 10))
              (r11 of general-purpose-register (index 11))
              (r12 of general-purpose-register (index 12))
              (r13 of general-purpose-register (index 13))
              (r14 of general-purpose-register (index 14))
              (r15 of general-purpose-register (index 15))
              (g0 of general-purpose-register (index 16))
              (g1 of general-purpose-register (index 17))
              (g2 of general-purpose-register (index 18))
              (g3 of general-purpose-register (index 19))
              (g4 of general-purpose-register (index 20))
              (g5 of general-purpose-register (index 21))
              (g6 of general-purpose-register (index 22))
              (g7 of general-purpose-register (index 23))
              (g8 of general-purpose-register (index 24))
              (g9 of general-purpose-register (index 25))
              (g10 of general-purpose-register (index 26))
              (g11 of general-purpose-register (index 27))
              (g12 of general-purpose-register (index 28))
              (g13 of general-purpose-register (index 29))
              (g14 of general-purpose-register (index 30))
              (fp of general-purpose-register (index 31))
              (fp0 of floating-point-register (index 0))
              (fp1 of floating-point-register (index 1))
              (fp2 of floating-point-register (index 2))
              (fp3 of floating-point-register (index 3)))

(defclass lang0::package
  "describes a package of execution that defers the identification of destination registers until way later in the process, this design allows one to use nesting to describe assembly instructions without having to keep track of the destinations in your head"
  (is-a has-parent)
  (slot operation
        (type LEXEME)
        (storage local)
        (default ?NONE))
  (slot has-destination
        (type SYMBOL)
        (allowed-symbols FALSE
                         TRUE)
        (access initialize-only)
        (storage local)
        (visibility public)
        (default-dynamic TRUE)))

(defclass lang0::binary-package
  (is-a package)
  (slot src1
        (storage local)
        (default ?NONE))
  (slot src2
        (storage local)
        (default ?NONE)))
(defclass lang0::unary-package
  (is-a package)
  (slot src1
        (storage local)
        (default ?NONE)))
(defclass lang0::complex-package
  (is-a package)
  (multislot contents
             (storage local)
             (default ?NONE)))

(defrule lang0::identify-binary-package
         ?o <- (object (is-a expression)
                       (name ?expr)
                       (parent ?parent)
                       (contents ?operation 
                                 ?src1
                                 ?src2))
         =>
         (unmake-instance ?o)
         (make-instance ?expr of binary-package
                        (parent ?parent)
                        (operation ?operation)
                        (src1 ?src1)
                        (src2 ?src2)))

(defrule lang0::identify-unary-package
         ?o <- (object (is-a expression)
                       (name ?expr)
                       (parent ?parent)
                       (contents ?operation 
                                 ?src1))
         =>
         (unmake-instance ?o)
         (make-instance ?expr of binary-package
                        (parent ?parent)
                        (operation ?operation)
                        (src1 ?src1)))

