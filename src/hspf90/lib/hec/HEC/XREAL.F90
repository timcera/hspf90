FUNCTION xreal(Cline, Nbeg, Nlen, Ierr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: xreal
   CHARACTER(*), INTENT(IN) :: Cline
   INTEGER, INTENT(IN) :: Nbeg
   INTEGER, INTENT(IN) :: Nlen
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(7) :: cformt
   INTEGER :: nend
   !
   ! End of declarations
   !

   !     CONVERT A NUMERIC STRING OF CHARACTERS TO A REAL NUMBER
   !     EXPONENTIAL NUMBERS ALLOWED (BUT BE CAREFUL)

   !     INPUT:
   !         NBEG - BEGINNING CHARACTER LOCATION
   !         NLEN - NUMBER OF CHARACTERS TO BE CONVERTED
   !         IERR - STATUS; 0 = OK, -1 = ERROR OCCURED

   !     OUTPUT:
   !         XREAL - REAL NUMBER FOUND (-1.0 IF ERROR)

   Ierr = 0

   !     CHECK FOR ERROR CONDITION
   IF ((Nbeg > 0) .AND. (Nlen >= 0) .AND. (Nlen <= 99)) THEN

      IF (Nlen < 10) THEN
         WRITE(cformt, 99001, ERR=100) Nlen
         99001 FORMAT(i3)
         cformt(4:7) = ".0) "
      ELSE
         WRITE(cformt, 99002, ERR=100) Nlen
         99002 FORMAT(i4)
         cformt(5:7) = ".0)"
      END IF
      cformt(1:2) = "(F"

      nend = Nbeg + Nlen - 1
      READ(Cline(Nbeg:nend), cformt, ERR=100) xreal
      RETURN
   END IF

   100 Ierr = -1
   xreal = -1.0
END FUNCTION xreal
