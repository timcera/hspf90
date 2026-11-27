FUNCTION numlin(Cfname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: numlin
   CHARACTER(*), INTENT(IN) :: Cfname
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: cline
   INTEGER :: i, iunit
   LOGICAL :: lopen
   !
   ! End of declarations
   !

   !     This routine returns the number of
   !     lines in an ASCII file.

   iunit = 99
   !     NWORD = 2058
   INQUIRE(FILE=Cfname, OPENED=lopen, NUMBER=iunit)
   IF (.NOT.lopen) OPEN(iunit, FILE=Cfname)
   !     CALL DKBFOP (IH,CFNAME,IBUF,NWORD,ISTAT)
   i = 0
   DO
      i = i + 1
      !     CALL DKBFRD (IH,CLINE,NLINE,IBUF,ISTAT)
      !     IF (ISTAT .NE. 0) GOTO 90
      READ(iunit, "(A)", END=100) cline
   END DO
   100 numlin = i - 1
   IF (.NOT.lopen) CLOSE(iunit)
   !     CALL DKBFCL (IH, IBUF, ISTAT)
END FUNCTION numlin
