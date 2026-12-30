;;;; Instructions for lanes that the reader has to know, and others that have to stay unknown.

(in-package :arm64-lane-effects)

;; An instruction with a + in front also reads the register that it writes.
(defparameter *known-texts*
  "
saddw v3.4s, v4.4s, v5.4h | uaddw2 v3.8h, v4.8h, v5.16b | usubw v3.2d, v4.2d, v5.2s
add v3.4s, v17.4s, v29.4s | sub v3.16b, v4.16b, v5.16b | mul v3.8h, v4.8h, v5.8h
+mla v3.8h, v4.8h, v5.8h | +mls v3.4s, v4.4s, v5.4s | cmgt v3.2d, v4.2d, v5.2d
cmhi v3.16b, v4.16b, v5.16b | cmeq v3.4s, v4.4s, v5.4s | cmtst v3.4s, v4.4s, v4.4s
sshl v3.4s, v4.4s, v5.4s | ushl v3.2d, v4.2d, v5.2d | smin v3.4s, v4.4s, v5.4s
umax v3.16b, v4.16b, v5.16b | addp v3.2s, v4.2s, v4.2s | sminp v3.2s, v4.2s, v4.2s
and v3.16b, v4.16b, v5.16b | bic v3.16b, v4.16b, v5.16b | orr v3.16b, v4.16b, v5.16b
eor v3.16b, v4.16b, v5.16b | +bsl v3.16b, v4.16b, v5.16b | +bit v3.16b, v4.16b, v5.16b
+bif v3.16b, v4.16b, v5.16b | uzp1 v3.8h, v4.8h, v5.8h | rev64 v3.4s, v4.4s
saddlp v3.8h, v4.16b
uaddlp v3.2d, v4.4s | +sadalp v3.8h, v4.16b | +uadalp v3.2d, v4.4s | cmgt v3.4s, v4.4s, #0
cmeq v3.8h, v4.8h, #0 | cmlt v3.2d, v4.2d, #0 | neg v3.2d, v4.2d | mvn v3.16b, v4.16b
xtn v3.4h, v4.4s | +xtn2 v3.8h, v4.4s | addv s3, v4.4s | addv b3, v4.8b | sminv h3, v4.8h
umaxv b3, v4.16b | addp d3, v4.2d | +smlal v3.4s, v4.4h, v5.4h | +umlal2 v3.2d, v4.4s, v5.4s
+smlsl2 v3.4s, v4.8h, v5.8h | smull v3.8h, v4.8b, v5.8b | umull2 v3.2d, v4.4s, v5.4s
shl v3.4s, v4.4s, #7 | ushr v3.16b, v4.16b, #7 | sshr v3.2d, v4.2d, #63 | +usra v3.8h, v4.8h, #3
+ssra v3.2d, v4.2d, #1 | shrn v3.8b, v4.8h, #8 | +shrn2 v3.4s, v4.2d, #32 | sxtl v3.8h, v4.8b
uxtl2 v3.2d, v4.4s | mov b3, v4.b[0] | mov d3, v4.d[1] | dup v3.16b, w4 | dup v3.2d, x28
+mov v3.h[0], w4 | +mov v3.d[1], x4 | umov w3, v4.b[0] | umov x3, v4.d[0] | smov x3, v4.h[0]
fmov d3, x4 | fmov s3, w4 | fmov x3, d4 | add v30.4s, v4.4s, v5.4s | movi v3.16b, #0
movi v3.4s, #1, lsl #8 | mvni v3.4s, #1, msl #8 | movi v3.2d, #0xff
")

;; Their time may depend on their values, as for one that holds a sum at the end of its type.
(defparameter *unknown-texts*
  "
sqadd v3.4s, v4.4s, v5.4s | uqsub v3.16b, v4.16b, v5.16b | sqxtn v3.4h, v4.4s
sqxtun2 v3.16b, v4.8h | sqshrn v3.4h, v4.4s, #3 | sqshrun v3.8b, v4.8h, #3
fadd v3.4s, v4.4s, v5.4s | fmla v3.2d, v4.2d, v5.2d | fsqrt v3.4s, v4.4s | scvtf v3.4s, v4.4s
fmul v3.4s, v4.4s, v5.4s | fadd s3, s4, s5 | sqdmulh v3.4s, v4.4s, v5.4s
")
