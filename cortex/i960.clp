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
                   (default ?NONE))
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
                        (type SYMBOL)
                        (default ?NONE))
             (multislot args
                        (type SYMBOL)
                        (default ?NONE))
             (multislot arg-kinds
                        (type SYMBOL)
                        (default ?NONE)))

(deffacts i960::ctrl-instructions
          (instruction-declaration (title b)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 8)
                                   (raisable-fault-kinds)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title call)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 9)
                                   (raisable-fault-kinds)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title ret)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 10)
                                   (raisable-fault-kinds)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title ret)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 11)
                                   (raisable-fault-kinds)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bno)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 16)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bg)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 17)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title be)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 18)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bge)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 19)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bl)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 20)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bne)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 21)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title ble)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 22)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title bo)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 23)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args targ)
                                   (arg-kinds displacement))
          (instruction-declaration (title faultno)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 24)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faultg)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 25)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faulte)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 26)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faultge)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 27)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faultl)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 28)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faultne)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 29)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faultle)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 30)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))
          (instruction-declaration (title faulto)
                                   (class CTRL)
                                   (architecture-level CORE)
                                   (opcode 31)
                                   (raisable-fault-kinds)
                                   (uses-condition-code TRUE)
                                   (args)
                                   (arg-kinds))

    )
