
(in-package :bit-smasher)

(defun %make-alias (alias name)
  "Make ALIAS another name for the function NAME, with the same docstring.
The docstring is read first and set again for both names, because some Lisps
keep it with the name, and ABCL 1.9.2 drops it when the function gets another."
  (let ((docstring (documentation name 'function)))
    (setf (fdefinition alias) (fdefinition name))
    (when docstring
      (setf (documentation name 'function) docstring
            (documentation alias 'function) docstring))
    alias))

(%make-alias 'bit+ 'bit-sum)

(%make-alias 'bit- 'bit-difference)

(%make-alias 'bit* 'bit-product)

(%make-alias 'bit/ 'bit-quotient)

(%make-alias '<< 'lshift)

(%make-alias '>> 'rshift)
