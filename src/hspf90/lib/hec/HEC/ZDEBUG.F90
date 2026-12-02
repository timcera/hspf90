SUBROUTINE zdebug(Munit, Iarray, Iadd, Ilen)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16, &
         INT32
   USE hec_word_state, ONLY: IWord
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Munit
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Iarray
   INTEGER(KIND=INT32), INTENT(IN) :: Iadd
   INTEGER, INTENT(IN) :: Ilen
   !
   ! Local variable declarations
   !
   CHARACTER(24) :: c1
   CHARACTER(12) :: creal
   INTEGER :: i, j, jwrd, k, n, nwpw
   INTEGER(KIND=INT32) :: i6, jadd, jrec
   INTEGER, DIMENSION(10) :: ibytes
   INTEGER(KIND=INT16), DIMENSION(2) :: ishort
   REAL :: r
   EXTERNAL gethol, hol2ch, xrealc, zgetrw
   !
   ! End of declarations
   !

   !     Prints coded information in IARRAY (usually IFLTAB)
   !     to unit MUNIT.
   !     IADD is the beginning address
   !     ILEN is the length of the array to print.

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IARRAY(*), I6, IADD, JADD
   !     INTEGER IARRAY(*)
   WRITE(Munit, 99001)
   99001 FORMAT(t5, "Address", t16, "Rec Word  Offset", t38, "Large Int", t48, "Char", t61, &
         "Real", t69, "Small Ints", t85, "Bytes")

   c1 = "  "
   nwpw = IWord(2) / IWord(1)

   DO i = 1, Ilen
      CALL hol2ch(Iarray(i), c1, nwpw)
      DO j = 1, IWord(2)
         n = ichar(c1(j:j))
         IF ((n < 32) .OR. (n > 126)) c1(j:j) = "~"
      END DO

      jadd = Iadd + i - 1
      CALL zgetrw(jadd, jrec, jwrd)

      i6 = Iarray(i)
      r = TRANSFER(i6, r)
      ishort = TRANSFER(i6, ishort)

      DO n = 1, IWord(2)
         CALL gethol(i6, n, ibytes(n))
      END DO
      IF (ibytes(4) < 254) THEN
         CALL xrealc(r, creal, 1, 12, 2)
      ELSE
         creal = "============"
      END IF
      WRITE(Munit, 99002) jadd, jrec, jwrd, i, Iarray(i), c1(1:IWord(2)), creal, ishort, &
            & (ibytes(k), k = 1, IWord(2))
      99002 FORMAT(1X, i10, i8, i4, "  (", i3, ")", i16, 1X, a, 1X, a, 1X, 2I8, 1X, 10I4)
   END DO

END SUBROUTINE zdebug
