SUBROUTINE ccreat(Cname, Igran, Ipack, Itype, Ierr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cname
   INTEGER, INTENT(INOUT) :: Igran
   INTEGER, INTENT(INOUT) :: Ipack
   INTEGER, INTENT(INOUT) :: Itype
   INTEGER, INTENT(INOUT) :: Ierr
   !
   ! Local variable declarations
   !
   INTEGER :: i
   LOGICAL :: l
   !
   ! End of declarations
   !

   !     CHARACTER CNAM*20
   !     INTEGER NAME(6)

   !     DO 10 I = 1,6
   !     NAME(I) = 3H
   !10   CONTINUE

   !     ILEN = 18
   !     J = LEN(CNAME)
   !     IF (J .LT. ILEN) ILEN = J
   !     CALL CHRHOL(CNAME,1,ILEN,NAME,1)
   !     CALL CREATE(NAME,IGRAN,IPACK,ITYPE,IERR)

   !     CNAM = CNAME
   !     J = NINDXR(CNAM,' ')
   !     CALL CREAF(CNAM(1:J)//CHAR(0),0,IH,IERR)
   !     CALL CLOSF(IH,IERR)

   DO i = 50, 90
      INQUIRE(UNIT = i, OPENED=l)
      IF (.NOT.l) THEN
         OPEN(UNIT = i, FILE=Cname, IOSTAT=Ierr)
         CLOSE(UNIT = i)
         RETURN
      END IF
   END DO

END SUBROUTINE ccreat
