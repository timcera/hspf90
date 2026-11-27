FUNCTION intgr(Cline, Nbeg, Nlen, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32) :: intgr
   CHARACTER(*), INTENT(IN) :: Cline
   INTEGER, INTENT(IN) :: Nbeg
   INTEGER, INTENT(IN) :: Nlen
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(5) :: cformt
   INTEGER :: nend
   !
   ! End of declarations
   !

   !     CONVERT A NUMERIC STRING OF CHARACTERS TO AN INTEGER NUMBER

   !     INPUT:
   !         NBEG - BEGINNING CHARACTER LOCATION
   !         NLEN - NUMBER OF CHARACTERS TO BE CONVERTED
   !         IERR - STATUS; 0 = OK, -1 = ERROR OCCURED

   !     OUTPUT:
   !         INTGR - INTEGER NUMBER FOUND (-1 IF ERROR)

   !     INTEGER INTGR

   Ierr = 0

   !     CHECK FOR ERROR CONDITION
   IF ((Nbeg > 0) .AND. (Nlen > 0) .AND. (Nlen <= 50)) THEN

      IF (Nlen < 10) THEN
         WRITE(cformt, 99001, ERR=100) Nlen
         99001 FORMAT(i3)
      ELSE
         WRITE(cformt, 99002, ERR=100) Nlen
         99002 FORMAT(i4)
      END IF
      cformt(1:2) = "(I"
      cformt(5:5) = ")"

      nend = Nbeg + Nlen - 1
      READ(Cline(Nbeg:nend), cformt, ERR=100) intgr
      RETURN
   END IF

   100 Ierr = -1
   intgr = -1
END FUNCTION intgr
