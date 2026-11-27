SUBROUTINE getnam(Ilfn, Cname, Iflag)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ilfn
   CHARACTER(*), INTENT(OUT) :: Cname
   INTEGER, INTENT(INOUT) :: Iflag
   !
   ! End of declarations
   !

   !       THIS ROUTINE COPIED FROM QL=HECC ON 21 MAY 85 FOR USE
   !       WITH MODIFICATIONS TO PREAD FUNCTION FILE ASSIGNMENTS
   !       BY DON HANSEN.  ( HECC IS A TEMPORARY REPOSITORY OF
   !       CHARACTER MANIPULATIONS ROUTINES BEING WRITTEN AT THIS
   !       TIME.
   !                         DENNIS HUFF 22MAY85

   !     INTEGER NAME1(6)

   !     CHARACTER CNAME1*18
   !     EQUIVALENCE (NAME1,CNAME1)

   !     NOTE: INQUIRE DOES NOT WORK WELL ON HARRIS
   INQUIRE(UNIT = Ilfn, NAME=Cname, IOSTAT=Iflag)

   !     CALL LFNAME (ILFN,NAME1,IFLAG)

   !     IF (IFLAG.EQ.-1)THEN
   !     ELSE IF(IFLAG.EQ.1) THEN
   !     IFLAG=NAME1(1)
   !     RETURN
   !     ENDIF

   !     CNAME(1:8) = CNAME1(10:17)
   !     CALL CHRLNB (CNAME(1:8),IPOS)
   !     IPOS = IPOS + 1
   !     CNAME(IPOS:IPOS) = '*'
   !     IPOS = IPOS + 1
   !     JPOS = IPOS + 7
   !     CNAME(IPOS:JPOS) = CNAME1(1:8)
   !     IF (JPOS.LT.17) THEN
   !     JPOS = JPOS + 1
   !     CNAME(JPOS:17) = ' '
   !     ENDIF

   !     RETURN
END SUBROUTINE getnam
