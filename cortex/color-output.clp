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
          
(defgeneric make-escape-sequence)
(defmethod make-escape-sequence
  ((?value INTEGER
           LEXEME))
  (format nil
          "%c%c"
          (hexidecimal->decimal 0x1b)
          ?value))
(defglobal MAIN
           ?*ESC* = (hexidecimal->decimal 0x1b)
           ?*SS2* = (make-escape-sequence N)
           ?*SS3* = (make-escape-sequence O)
           ?*DCS* = (make-escape-sequence P)
           ?*CSI* = (make-escape-sequence "[")
           ?*ST* = (make-escape-sequence \)
           ?*OSC* = (make-escape-sequence "]")
           ?*SOS* = (make-escape-sequence X)
           ?*PM* = (make-escape-sequence ^)
           ?*APC* = (make-escape-sequence _)
           )
(deffunction ansi-control-modifier:single-arg
             (?n ?code)
             (format nil
                     "%s%d%c"
                     ?*CSI*
                     ?n
                     ?code))
(deffunction ansi-control-modifier:two-arg
             (?a ?b ?code)
             (format nil
                     "%s%d;%d%c"
                     ?*CSI*
                     ?a
                     ?b
                     ?code))
(deffunction cursor:up (?n) (ansi-control-modifier:single-arg ?n A))
(deffunction cursor:down (?n) (ansi-control-modifier:single-arg ?n B))
(deffunction cursor:forward (?n) (ansi-control-modifier:single-arg ?n C))
(deffunction cursor:back (?n) (ansi-control-modifier:single-arg ?n D))
(deffunction cursor:next-line (?n) (ansi-control-modifier:single-arg ?n E))
(deffunction cursor:previous-line (?n) (ansi-control-modifier:single-arg ?n F))
(deffunction cursor:horizontal-absolute (?n) (ansi-control-modifier:single-arg ?n G))

(deffunction cursor:position
             (?row ?column)
             (ansi-control-modifier:two-arg ?row
                                            ?column
                                            H))

(deffunction erase-in-display (?n) (ansi-control-modifier:single-arg ?n J))
(deffunction erase-in-line (?n) (ansi-control-modifier:single-arg ?n K))
(deffunction scroll-up (?n) (ansi-control-modifier:single-arg ?n S))
(deffunction scroll-down (?n) (ansi-control-modifier:single-arg ?n T))
(deffunction horizontal-vertical-position
             (?row ?column)
             (ansi-control-modifier:two-arg ?row
                                            ?column
                                            f))

(defmethod select-graphic-rendition-operation
             ((?n LEXEME))
             (format nil
                     "%s%sm"
                     ?*CSI*
                     ?n))
(defmethod select-graphic-rendition-operation
  ((?n INTEGER))
  (format nil
          "%s%dm"
          ?*CSI*
          ?n))
(defmethod select-graphic-rendition-operation
  ((?fg INTEGER)
   (?bg INTEGER))
  (select-graphic-rendition-operation (format nil
                                              "%d;%d"
                                              ?fg
                                              ?bg)))

(deffunction generate-color-sequence
             (?fg ?bg)
             (select-graphic-rendition-operation ?fg
                                                 ?bg))

(deffunction sgr:reset-all () (select-graphic-rendition-operation 0))
(deffunction sgr:bold-font () (select-graphic-rendition-operation 1))
(deffunction sgr:dim-font () (select-graphic-rendition-operation 2))
(deffunction sgr:italic () (select-graphic-rendition-operation 3))
(deffunction sgr:underline () (select-graphic-rendition-operation 4))
(deffunction sgr:slow-blink () (select-graphic-rendition-operation 5))
(deffunction sgr:fast-blink () (select-graphic-rendition-operation 6))
(deffunction sgr:invert () (select-graphic-rendition-operation 7))
(deffunction sgr:conceal () (select-graphic-rendition-operation 8))
(deffunction sgr:strike () (select-graphic-rendition-operation 9))
(deffunction sgr:primary-font () (select-graphic-rendition-operation 10))
(deffunction sgr:alternative-font (?n) (select-graphic-rendition-operation (+ ?n 10)))
(deffunction sgr:double-underline () (select-graphic-rendition-operation 21))
(deffunction sgr:not-bold () (select-graphic-rendition-operation 21))
(deffunction sgr:normal-font () (select-graphic-rendition-operation 22))
(deffunction sgr:italic-off () (select-graphic-rendition-operation 23))
(deffunction sgr:underline-off () (select-graphic-rendition-operation 24))
(deffunction sgr:blink-off () (select-graphic-rendition-operation 25))
(deffunction sgr:not-reversed () (select-graphic-rendition-operation 27))
(deffunction sgr:reveal () (select-graphic-rendition-operation 28))
(deffunction sgr:not-crossed-out () (select-graphic-rendition-operation 29))
(deffunction sgr:reset-colors () (generate-color-sequence 39 49))
(defglobal MAIN
           ?*reset-colors* = (sgr:reset-colors)
           ?*background-sequences* = (create$ 40 41 42 43 44 45 46 47
                                              100 101 102 103 104 105 106 107)
           ?*foreground-sequences* = (create$ 30 31 32 33 34 35 36 37
                                              90 91 92 93 94 95 96 97)
           )


(deffunction color-swatch-test
             (?router)
             (progn$ (?bg ?*background-sequences*)
                     (progn$ (?fg ?*foreground-sequences*)
                             (printout ?router
                                       (generate-color-sequence ?fg
                                                                ?bg)
                                       "x"
                                       ?*reset-colors*))
                     (printout stdout
                               crlf)))
(defmethod rgb-to-indexed-color
             ((?r INTEGER)
              (?g INTEGER)
              (?b INTEGER))
             (+ (* 36
                   (mod ?r
                        6))
                (* 6
                   (mod ?g
                        6))
                (mod ?b 
                     6)
                16))
(deffunction set-background-color:8bit
             (?index)
             (format nil 
                     "%s48;5;%dm"
                     ?*CSI*
                     ?index))
(deffunction set-foreground-color:8bit
             (?index)
             (format nil 
                     "%s38;5;%dm"
                     ?*CSI*
                     ?index))
(deffunction color-swatch-test:8bit
             (?router)
             (loop-for-count (?idx 0 255)
                             (if (= (mod ?idx 16) 0) then
                               (printout ?router crlf))
                            (printout ?router
                                      (set-background-color:8bit ?idx)
                                      (set-foreground-color:8bit
                                              (if (or (<= 8 ?idx 15)
                                                      (<= 34 ?idx 51)
                                                      (<= 70 ?idx 87)
                                                      (<= 106 ?idx 123)
                                                      (<= 142 ?idx 159)
                                                      (<= 178 ?idx 195)
                                                      (<= 214 ?idx 231)
                                                      (<= 244 ?idx 255)) then 0 else 15))


                                      "x"
                                      ?*reset-colors*))
             (printout ?router
                       crlf))

(deffunction color-swatch-test:8bit-2
             (?router)
             (loop-for-count (?r 0 5) do
                             (loop-for-count (?g 0 5) do
                                             (printout ?router (set-foreground-color:8bit (if (<= 3 ?g 5) then 232 else 255)))
                                             (loop-for-count (?b 0 5) do
                                                             (bind ?idx
                                                                   (rgb-to-indexed-color ?r 
                                                                                         ?g 
                                                                                         ?b))
                                                             (printout ?router
                                                                       (set-background-color:8bit ?idx)
                                                                       (format nil
                                                                               " %3d" 
                                                                               ?idx))))
                             (printout ?router
                                       ?*reset-colors*
                                       crlf)))

(defglobal MAIN
           ?*24bit-mask* = (hexidecimal->decimal 0xFFFFFF)
           ?*8bit-mask* = (hexidecimal->decimal 0xFF))
(deffunction is-8bit-value
             (?value)
             (<= 0 
                 ?value 
                 ?*8bit-mask*))
(deffunction make-8bit-value
             (?value)
             (bitwise-and (hexidecimal->decimal 0xFF)
                          ?value))
(deffunction set-rgb-color
             (?loc ?r ?g ?b)
             (format nil
                     "%s%d;2;%d;%d;%dm"
                     ?*CSI*
                     ?loc
                     (make-8bit-value ?r)
                     (make-8bit-value ?g)
                     (make-8bit-value ?b)))

(defgeneric make-color24)

(defmethod make-color24
  ((?r INTEGER)
   (?g INTEGER)
   (?b INTEGER))
  (bitwise-or (bitwise-left-shift (make-8bit-value ?r)
                          16)
              (bitwise-or (bitwise-left-shift (make-8bit-value ?g)
                                      8)
                          (make-8bit-value ?b))))

(defgeneric decompose-into-rgb)
(defmethod decompose-into-rgb
  ((?value INTEGER))
  (create$ (make-8bit-value (bitwise-right-shift ?value 
                                                 16))
           (make-8bit-value (bitwise-right-shift ?value
                                                 8))
           (make-8bit-value ?value)))
(defmethod decompose-into-rgb
  ((?value LEXEME))
  (if (bind ?converted-value
        (hexidecimal->decimal ?value)) then
    (decompose-into-rgb ?converted-value)))


(defmethod set-rgb-foreground-color
  ((?r INTEGER
       (is-8bit-value ?current-argument))
   (?g INTEGER
       (is-8bit-value ?current-argument))
   (?b INTEGER
       (is-8bit-value ?current-argument)))
  (set-rgb-color 38 
                 ?r ?g ?b))
(defmethod set-rgb-foreground-color
  ((?value INTEGER
           LEXEME))
  (set-rgb-foreground-color (expand$ (decompose-into-rgb ?value))))

(defmethod set-rgb-background-color
  ((?r INTEGER
       (<= 0 ?current-argument 255))
   (?g INTEGER
       (<= 0 ?current-argument 255))
   (?b INTEGER
       (<= 0 ?current-argument 255)))
  (set-rgb-color 48 
                 ?r ?g ?b))
(defmethod set-rgb-background-color
  ((?value INTEGER
           LEXEME))
  (set-rgb-background-color (expand$ (decompose-into-rgb ?value))))
(defmethod set-rgb-background-color
  ((?value LEXEME))
  (if (bind ?converted-number
            (hexidecimal->decimal ?value)) then
    (set-rgb-background-color ?converted-number)))
(defmethod set-rgb-foreground-color
  ((?value LEXEME))
  (if (bind ?converted-number
            (hexidecimal->decimal ?value)) then
    (set-rgb-foreground-color ?converted-number)))

  

(deffunction print-color-quad
             (?router ?dominant ?supporting ?neutral ?accent)
             (loop-for-count (?i 1 50) do
                             (printout ?router
                                       (set-rgb-background-color ?dominant)
                                       " "))
             (loop-for-count (?i 1 30) do
                             (printout ?router
                                       (set-rgb-background-color ?supporting)
                                       " "))
             (loop-for-count (?i 1 15) do
                             (printout ?router
                                       (set-rgb-background-color ?neutral)
                                       " "))
             (loop-for-count (?i 1 5) do
                             (printout ?router
                                       (set-rgb-background-color ?accent)
                                       " "))

             (printout ?router
                       ?*reset-colors*
                       crlf))


(defglobal MAIN
           ?*terracotta-e-terra* = (create$ 0xC66E3C
                                            0x8C4A28
                                            0xEAE5E0
                                            0x787D82)
           ?*pietra-serena* = (create$ 0x787D82
                                       0x50555A
                                       0xD2C8BC
                                       0xEAE5E0)
           ?*blu-mediterraneo* = (create$ 0x2d5a82
                                          0x1b365d
                                          0xc66e3c
                                          0xe6ccb2)
           )
(deffunction generate-color-combos
             "takes in a 24-bit color and returns all possible numeric combinations that are possible"
             (?color)
             (if (bind ?decomposition
                       (decompose-into-rgb ?color)) then
               (bind ?r
                     (nth$ 1 
                           ?decomposition))
               (bind ?g
                     (nth$ 2
                           ?decomposition))
               (bind ?b
                     (nth$ 3
                           ?decomposition))
               (bind ?result
                     (create$))
               (progn$ (?a (create$ (make-color24 ?r ?g ?b) ; original
                                    (make-color24 ?r ?b ?g) 
                                    (make-color24 ?g ?b ?r) 
                                    (make-color24 ?g ?r ?b)
                                    (make-color24 ?b ?g ?r)
                                    (make-color24 ?b ?r ?g)))
                       (if (not (member$ ?a
                                         ?result)) then
                         (bind ?result
                               ?result
                               ?a)))
               ?result))
                         
(defmethod display-color-combos-vertically
  ((?router SYMBOL)
   (?color INTEGER
           SYMBOL))
  (if (bind ?result
            (generate-color-combos ?color)) then
    (progn$ (?value ?result) 
            (format ?router
                    "0x%06x: "
                    ?value)
            (loop-for-count (?i 1 10) do
                            (printout ?router
                                      (set-rgb-background-color ?value)
                                      " "))
            (printout ?router 
                      ?*reset-colors* 
                      crlf)
            )))
(defmethod display-color-combos-vertically
  ((?router SYMBOL)
   ($?colors INTEGER
             LEXEME))
  (progn$ (?color ?colors)
          (display-color-combos-vertically ?router
                                           ?color)))






(defmethod display-color-swatch
  ((?router SYMBOL)
   (?color INTEGER
           LEXEME))
  (loop-for-count (?i 1 10) do
                  (printout ?router
                            (set-rgb-background-color ?color)
                            " "
                            ?*reset-colors*)))
(defmethod display-colors-vertically 
  ((?router SYMBOL)
   ($?colors INTEGER
            LEXEME))
  (progn$ (?color $?colors)
          (display-color-swatch ?router
                                ?color)
          (printout ?router 
                    crlf)))
(defmethod display-colors-vertically
  ((?router SYMBOL)
   (?colors MULTIFIELD))
  (display-colors-vertically ?router
                             (expand$ ?colors)))

(defmethod display-colors-horizontally
  ((?router SYMBOL)
   ($?colors INTEGER
             LEXEME))
  (printout ?router 
            "| ")
  (progn$ (?color $?colors)
          (display-color-swatch ?router
                                ?color)
          (printout ?router 
                    " | "))
  (printout ?router
            crlf))
(defmethod display-colors-horizontally
  ((?router SYMBOL)
   (?colors MULTIFIELD))
  (display-colors-horizontally ?router
                               (expand$ ?colors)))

(defmethod display-color-combos-horizontally
  ((?router SYMBOL)
   (?color INTEGER))
  (if (bind ?result
            (generate-color-combos ?color)) then
    (format ?router
            "0x%06x:"
            ?color)
    (display-colors-horizontally ?router
                                 ?result)))

(defmethod display-color-combos-horizontally
  ((?router SYMBOL)
   (?color LEXEME))
  (if (bind ?converted
            (hexidecimal->decimal ?color)) then
    (display-color-combos-horizontally ?router
                                       ?converted)))

(defmethod display-color-combos-horizontally
  ((?router SYMBOL)
   ($?colors INTEGER
             LEXEME))
  (progn$ (?color ?colors)
          (display-color-combos-horizontally ?router
                                             ?color)))


(defmethod symbol->simple-foreground-color
  ((?color-name SYMBOL))
  (switch (lowcase ?color-name)
          (case black then 30)
          (case red then 31)
          (case green then 32)
          (case yellow then 33)
          (case blue then 34)
          (case magenta then 35)
          (case cyan then 36)
          (case white then 37)
          (case grey then 90)
          (case bright-red then 91)
          (case bright-green then 92)
          (case bright-yellow then 93)
          (case bright-blue then 94)
          (case bright-magenta then 95)
          (case bright-cyan then 96)
          (case bright-white then 97)
          (default FALSE)))

(defmethod symbol->simple-background-color
  ((?color-name SYMBOL))
  (if (bind ?result
            (symbol->simple-foreground-color ?color-name)) then
    (+ ?result 10)))


(defmethod symbol->simple-indexed-color
  ((?color-name SYMBOL))
  (switch (lowcase ?color-name)
          (case black then 0)
          (case red then 1)
          (case green then 2)
          (case yellow then 3)
          (case blue then 4)
          (case magenta then 5)
          (case cyan then 6)
          (case white then 7)
          (case grey then 8)
          (case bright-red then 9)
          (case bright-green then 10)
          (case bright-yellow then 11)
          (case bright-blue then 12)
          (case bright-magenta then 13)
          (case bright-cyan then 14)
          (case bright-white then 15)
          (default FALSE)))

(defmethod symbol->rgb-color
  ((?color-name SYMBOL))
  (switch (lowcase ?color-name)
          ; xterm colors
          (case black then (create$ 0 0 0))
          (case red then (create$ 205 0 0))
          (case green then (create$ 0 205 0))
          (case yellow then (create$ 205 205 0))
          (case blue then (create$ 0 0 205))
          (case magenta then (create$ 205 0 205))
          (case cyan then (create$ 0 205 205))
          (case white then (create$ 229 229 229))
          (case grey then (create$ 127 127 127))
          (case bright-red then (create$ 255 0 0))
          (case bright-green then (create$ 0 255 0))
          (case bright-yellow then (create$ 255 255 0))
          (case bright-blue then (create$ 92 92 255))
          (case bright-magenta then (create$ 255 0 255))
          (case bright-cyan then (create$ 0 255 255))
          (case bright-white then (create$ 255 255 255))
          (default FALSE)))
