!!proprietary or closed source code
!

FUNCTION gausex(Exprob)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: gausex
   REAL, INTENT(IN) :: Exprob
   !
   ! Local variable declarations
   !
   REAL, SAVE :: c0, c1, c2, d1, d2, d3
   REAL :: p, pr, t
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This function returns the Gaussian or standard normal deviate
   !     with exceedance probability (tail probability) EXPROB.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     EXPROB - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA c0, c1, c2/2.51551700, 0.8028530000, 0.0103280000/
   DATA d1, d2, d3/1.432788000, 0.1892690000, 0.0013080000/

   !     + + + END SPECIFICATIONS + + +

   !     GAUSSIAN PROBABILITY FUNCTIONS   W.KIRBY  JUNE 71
   !     GAUSEX=VALUE EXCEEDED WITH PROB EXPROB
   !     GAUSCF MODIFIED 740906 WK -- REPLACED ERF FCN REF BY RATIONAL APPR
   !     ALSO REMOVED DOUBLE PRECISION FROM GAUSEX AND GAUSAB.
   !     76-05-04 WK -- TRAP UNDERFLOWS IN EXP IN GUASCF AND DY.

   p = Exprob
   IF (p >= 1.0) THEN
      !       SET TO MINIMUM
      gausex = -10.0
   ELSE IF (p <= 0.0) THEN
      !       SET AT MAXIMUM
      gausex = +10.0
   ELSE
      !       COMPUTE VALUE
      pr = p
      IF (p > 0.5) pr = 1.00 - pr
      t = sqrt(-2.00 * alog(pr))
      gausex = t - (c0 + t * (c1 + t * c2)) / (1.0D0 + t * (d1 + t * (d2 + t * d3)))
      IF (p > 0.5) gausex = -gausex
   END IF

END FUNCTION gausex


!!proprietary or closed source code

FUNCTION gausab(Cumprb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: gausab
   REAL, INTENT(IN) :: Cumprb
   !
   ! Local variable declarations
   !
   REAL, SAVE :: c0, c1, c2, d1, d2, d3
   REAL :: p, pr, t
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     GAUSSIAN PROBABILITY FUNCTIONS   W.KIRBY  JUNE 71
   !     GAUSEX=VALUE EXCEEDED WITH PROB EXPROB
   !     GAUSCF MODIFIED 740906 WK -- REPLACED ERF FCN REF BY RATIONAL APPR
   !     ALSO REMOVED DOUBLE PRECISION FROM GAUSEX AND GAUSAB.
   !     76-05-04 WK -- TRAP UNDERFLOWS IN EXP IN GUASCF AND DY.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CUMPRB - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA c0, c1, c2/2.51551700, 0.8028530000, 0.0103280000/
   DATA d1, d2, d3/1.432788000, 0.1892690000, 0.0013080000/

   !     + + + END SPECIFICATIONS + + +

   gausab = 0.0
   p = 1.0 - Cumprb
   IF (p >= 1.0) THEN
      !       SET TO MINIMUM
      gausab = -10.0
   ELSE IF (p <= 0.0) THEN
      !       SET AT MAXIMUM
      gausab = +10.0
   ELSE
      !       COMPUTE VALUE
      pr = p
      IF (p > 0.5) pr = 1.00 - pr
      t = sqrt(-2.00 * alog(pr))
      gausab = t - (c0 + t * (c1 + t * c2)) / (1.0D0 + t * (d1 + t * (d2 + t * d3)))
      IF (p > 0.5) gausab = -gausab
   END IF

END FUNCTION gausab


!!proprietary or closed source code

FUNCTION gausdy(Xx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: gausdy
   REAL, INTENT(IN) :: Xx
   !
   ! Local variable declarations
   !
   REAL, SAVE :: xlim
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     GAUSSIAN PROBABILITY FUNCTIONS   W.KIRBY  JUNE 71
   !     GAUSEX=VALUE EXCEEDED WITH PROB EXPROB
   !     GAUSCF MODIFIED 740906 WK -- REPLACED ERF FCN REF BY RATIONAL APPR
   !     ALSO REMOVED DOUBLE PRECISION FROM GAUSEX AND GAUSAB.
   !     76-05-04 WK -- TRAP UNDERFLOWS IN EXP IN GUASCF AND DY.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XX     - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA xlim/18.3/

   !     + + + END SPECIFICATIONS + + +

   gausdy = 0.0
   IF (abs(Xx) <= xlim) gausdy = 0.3989423 * exp(-0.5 * Xx * Xx)

END FUNCTION gausdy


!!proprietary or closed source code

FUNCTION gauscf(Xx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: gauscf
   REAL, INTENT(IN) :: Xx
   !
   ! Local variable declarations
   !
   REAL :: ax, d, t, xlim
   !
   ! End of declarations
   !

   !     + + + DUMMY ARGUMENT + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XX     - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   xlim = 18.3
   ax = abs(Xx)
   gauscf = 1.0
   IF (ax <= xlim) THEN
      t = 1.0 / (1.0 + 0.2316419 * ax)
      d = 0.3989423 * exp(-0.5 * Xx * Xx)
      gauscf = 1.0 - d * t * ((( &
            (1.330274 * t - 1.821256) * t + 1.781478) * t - 0.3565638) * t + 0.3193815)
   END IF

   IF (Xx < 0.0) gauscf = 1.0 - gauscf

END FUNCTION gauscf
