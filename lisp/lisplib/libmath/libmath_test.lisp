; Copyright © 2026 The ELPS authors

(use-package 'testing)

; The math functions and pow give one result on every CPU, the one Go's
; math package gives on arm64 (internal/detmath).  CI runs these on arm64
; and on amd64.  For each ln and exp case below, Go's math package gave a
; different result on amd64 than on arm64.

(test "ln gives one result on every CPU"
  ; Go's math.Log gave 8.001552661236913 on amd64.
  (assert-string= "8.00155266123691" (to-string (math:ln 2985.59)))
  ; The first amount in cents for which Go's math.Log split.
  (assert-string= "-0.44628710262841953" (to-string (math:ln 0.64))))

(test "exp of a large number"
  ; Go's amd64 math.Exp returns +Inf here, though the result fits a float.
  (assert-string= "1.6549840276802644e+308" (to-string (math:exp 709.7))))

(test "exp of a number just above the underflow bound"
  ; Go's amd64 math.Exp returns 5e-324, the nearest float.  Its arm64
  ; math.Exp returns 0, and so does math:exp on every CPU.
  (assert-string= "0" (to-string (math:exp -745.0))))

(test "pow with a fractional exponent"
  ; pow calls exp and ln for the fractional part of the exponent.
  (assert-string= "1.2690587062858836" (to-string (pow 1.1 2.5))))
