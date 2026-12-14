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
; ----
; i960 instruction and other facet knowledge base

(include cortex/common.clp)
; --- 

(defmodule i960
           (import common
                   ?ALL)
           (export ?ALL))

(deftemplate i960::instruction-declaration
             "Describes an i960 instruction"
             (slot title
                   (type SYMBOL)
                   (default ?NONE))
             (slot class
                   (type SYMBOL)
                   (allowed-symbols REG
                                    MEM
                                    COBR
                                    CTRL)
                   (default ?NONE))
             (slot architecture-level
                   (type SYMBOL)
                   (allowed-symbols CORE
                                    NUMERICS
                                    PROTECTED)
                   (default CORE))
             (slot opcode ; instruction numeric code
                   (type INTEGER
                         SYMBOL)
                   (default ?NONE))
             (slot affects-condition-code
                   (type SYMBOL)
                   (allowed-symbols FALSE
                                    TRUE)
                   (default FALSE))
             (slot uses-condition-code
                   (type SYMBOL)
                   (allowed-symbols FALSE
                                    TRUE)
                   (default FALSE))
             (multislot raisable-fault-kinds
                        ; faults that can be raised by this instruction
                        (type SYMBOL))
             (multislot args
                        (type SYMBOL))
             (multislot arg-kinds
                        (type SYMBOL)))

(deffacts i960::ctrl-instructions
          (instruction-declaration (title b)
                                   (class CTRL)
                                   (opcode 8)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title call)
                                   (class CTRL)
                                   (opcode 9)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title ret)
                                   (class CTRL)
                                   (opcode 10))
          (instruction-declaration (title ret)
                                   (class CTRL)
                                   (opcode 11)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bno)
                                   (class CTRL)
                                   (opcode 16)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bg)
                                   (class CTRL)
                                   (opcode 17)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title be)
                                   (class CTRL)
                                   (opcode 18)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bge)
                                   (class CTRL)
                                   (opcode 19)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bl)
                                   (class CTRL)
                                   (opcode 20)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bne)
                                   (class CTRL)
                                   (opcode 21)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title ble)
                                   (class CTRL)
                                   (opcode 22)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bo)
                                   (class CTRL)
                                   (opcode 23)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title faultno)
                                   (class CTRL)
                                   (opcode 24)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faultg)
                                   (class CTRL)
                                   (opcode 25)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faulte)
                                   (class CTRL)
                                   (opcode 26)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faultge)
                                   (class CTRL)
                                   (opcode 27)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faultl)
                                   (class CTRL)
                                   (opcode 28)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faultne)
                                   (class CTRL)
                                   (opcode 29)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faultle)
                                   (class CTRL)
                                   (opcode 30)
                                   (uses-condition-code TRUE))
          (instruction-declaration (title faulto)
                                   (class CTRL)
                                   (opcode 31)
                                   (uses-condition-code TRUE))

    )

(deffacts i960::cobr-instructions
          (instruction-declaration (title testno)
                                   (class COBR)
                                   (opcode 32)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testg)
                                   (class COBR)
                                   (opcode 33)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title teste)
                                   (class COBR)
                                   (opcode 34)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testge)
                                   (class COBR)
                                   (opcode 35)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testl)
                                   (class COBR)
                                   (opcode 36)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testne)
                                   (class COBR)
                                   (opcode 37)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testle)
                                   (class COBR)
                                   (opcode 38)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))
          (instruction-declaration (title testo)
                                   (class COBR)
                                   (opcode 39)
                                   (uses-condition-code TRUE)
                                   (args dest)
                                   (arg-kinds reg))


    )
