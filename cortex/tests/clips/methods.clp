(defgeneric foo)
(defmethod foo ())
(defmethod foo (?a ?b ?c ?d))
(defmethod foo ((?a SYMBOL
                    STRING)
                (?b LEXEME)
                (?c NUMBER)
                (?d MULTIFIELD)))
(defmethod foo ((?a LEXEME)
                (?b NUMBER)
                (?c INSTANCE)
                $?d))
(defmethod foo ((?a LEXEME)
                (?b NUMBER)
                (?c INSTANCE)
                ($?d NUMBER
                     LEXEME)))


(defmethod drop-first-character
  ((?str LEXEME
         (< (str-length ?current-argument)
            2)))
  "")
(defmethod drop-first-character
  ((?str LEXEME))
  (sub-string 2 
              (length$ ?str)
              ?str))

