SUBROUTINE sd32r(I2, R)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT) :: I2
   REAL, INTENT(OUT) :: R
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: i1024, i4
   INTEGER :: iexpon, imant, ip, itmp
   LOGICAL :: lneg
   REAL :: ra
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !

   ! ------
   ! ------ Form real number R from a compacted 3 significant digit
   ! ------ 2 byte representation.  Number will always be rounded to
   ! ------ 3 decimal digits.
   ! ------
   ! ------    Range of R : -d.dd E+16 to -d.dd E-14
   ! ------                  0.00                         (1001)
   ! ------                 +d.dd E-14 to +d.dd E+16
   ! ------
   ! ------    Negative overflow   = -1.00 E+38           (1005)
   ! ------    Negative underflow  = -1.00 E-38           (1003)
   ! ------    Positive underflow  = +1.00 E-38           (1002)
   ! ------    Positive overflow   = +1.00 E+38           (1004)
   ! ------

   !     INTEGER*3 I4, I2, I1024
   ! ------
   i4 = 0

   CALL gethol(I2, 1, itmp)
   !     CALL PUTHOL ( I4, 2, ITMP )
   CALL puthol(i4, 1, itmp)

   CALL gethol(I2, 2, itmp)
   !     CALL PUTHOL ( I4, 3, ITMP )
   CALL puthol(i4, 2, itmp)

   IF (i4 == 1001) THEN
      R = 0.0
   ELSE IF (i4 > 1023) THEN
      iexpon = i4 / 1024
      lneg = .FALSE.
      IF (iexpon > 32) THEN
         lneg = .TRUE.
         iexpon = iexpon - 32
      END IF
      i1024 = 1024
      imant = mod(i4, i1024)
      ip = iexpon - 15
      ra = imant
      R = ra * 10.0**ip
      IF (lneg) R = -R
   ELSE IF (i4 == 1002) THEN
      !     R = +1.0 E-38
      R = +1.0E-37
   ELSE IF (i4 == 1003) THEN
      !     R = -1.0 E-38
      R = -1.0E-37
   ELSE IF (i4 == 1004) THEN
      !     R = +1.0 E+38
      R = +1.0E+37
   ELSE IF (i4 == 1005) THEN
      !     R = -1.0 E+38
      R = -1.0E+37
   END IF
END SUBROUTINE sd32r
