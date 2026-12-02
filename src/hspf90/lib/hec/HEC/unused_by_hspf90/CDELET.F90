SUBROUTINE cdelet(Cname, Ierr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cname
   INTEGER, INTENT(INOUT) :: Ierr
   !
   ! End of declarations
   !

   !     CHARACTER CNAM*80
   !     INTEGER NAME(6)

   !     DO 10 I = 1,6
   !     NAME(I) = 3H
   !10   CONTINUE
   !     ILEN = 18
   !     J = LEN(CNAME)
   !     IF (J .LT. ILEN) ILEN = J
   !     CALL CHRHOL(CNAME,1,ILEN,NAME,1)
   !     CALL DELETE(NAME,IERR)

   !     CNAM = CNAME
   !     CALL CHRLNB (CNAM, J)
   !     CALL ERASF(CNAM(1:J)//CHAR(0),IERR)

   OPEN(UNIT = 99, FILE=Cname, IOSTAT=Ierr)
   IF (Ierr == 0) CLOSE(UNIT = 99, STATUS="DELETE")

END SUBROUTINE cdelet
