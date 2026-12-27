SUBROUTINE r2sd3(R, I2)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: R
   INTEGER(KIND=INT32), INTENT(INOUT) :: I2
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: i4
   INTEGER :: iexpon, imant, ip, isgn, itmp
   REAL :: ra, rl
   EXTERNAL gethol, puthol
   !
   ! End of declarations
   !

   ! ------
   ! ------ Form real number R into a compacted 3 significant digit
   ! ------ 2 byte representation.  Number will always be rounded to
   ! ------ 3 decimal digits.
   ! ------
   ! ------    S E E E E E M M M M M M M M M M
   ! ------
   ! ------    S - Sign of mantissa (0,1)
   ! ------    E - Biased exponent (1-31) (0 Special case)
   ! ------    M - Binary coded decimal digits (100-999) (1001-1005 Res)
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

   !     INTEGER*3 I4, I2
   ! ------
   IF (R == 0.0) THEN
      i4 = 1001
   ELSE
      isgn = 0
      IF (R < 0.0) isgn = 32
      ra = abs(R)
      rl = log10(ra)
      ip = int(rl) - 2
      iexpon = ip + 15
      IF (iexpon < 1) THEN
         ! ------ Underflow
         i4 = 1002
         IF (isgn > 0) i4 = i4 + 1
      ELSE IF (iexpon > 31) THEN
         ! ------ Overflow
         i4 = 1004
         IF (isgn > 0) i4 = i4 + 1
      ELSE
         ! ------ OK Number
         !     WRITE (*,*) ' RA = ',RA,'  IP = ',IP
         ra = ra / 10.0**ip
         imant = nint(ra)
         IF (imant == 1000) THEN
            imant = 100
            iexpon = iexpon + 1
         END IF
         iexpon = iexpon + isgn
         i4 = imant + iexpon * 1024
      END IF
   END IF
   ! ------

   !     CALL GETHOL ( I4, 2, ITMP )
   CALL gethol(i4, 1, itmp)
   CALL puthol(I2, 1, itmp)

   !     CALL GETHOL ( I4, 3, ITMP )
   CALL gethol(i4, 2, itmp)
   CALL puthol(I2, 2, itmp)

END SUBROUTINE r2sd3
