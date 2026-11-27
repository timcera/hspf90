SUBROUTINE zfver(Cfname, Cver, Iver)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT) :: Cfname
   REAL, INTENT(OUT) :: Cver
   INTEGER, INTENT(OUT) :: Iver
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: cname
   INTEGER :: i, ilen, istat, junit
   INTEGER(KIND=INT32), DIMENSION(5) :: irec
   LOGICAL :: lexist, lopen
   EXTERNAL holchr, zfname
   !
   ! End of declarations
   !

   !     Determine a DSS file's version number
   !     CVER is returned with the 4 character version (6-FD)
   !     IVER is returned with:
   !        -3:  Not a DSS file
   !        -2:  Unable to access file (but it exists)
   !        -1:  File does not exist
   !         4:  Version 4 file
   !         5:  Version 5 file
   !         6:  Version 6 file

   !     INTEGER*6 IREC(5)

   Cver = " "

   CALL zfname(Cfname, cname, ilen, lexist)
   IF (.NOT.lexist) THEN

      Iver = -1
   ELSE

      !     Try to find a unit to attach to the DSS file
      junit = 80
      DO i = 1, 10
         INQUIRE(UNIT = junit, OPENED=lopen)
         IF (.NOT.lopen) GOTO 50
         junit = junit + 1
      END DO

      junit = 70
      INQUIRE(UNIT = junit, OPENED=lopen)
      IF (lopen) THEN

         Iver = -2
         GOTO 100
      END IF

      !     CALL ASSIGS (JUNIT, CFNAME, IERR)
      !     IF (IERR.NE.0) THEN
      !     CLOSE (UNIT=JUNIT)
      !     GO TO 920
      !     ENDIF

      !     OPEN (UNIT=JUNIT,ACCESS='DIRECT',RECL=2688,IOSTAT=ISTAT)
      50 OPEN(UNIT = junit, FILE=cname(1:ilen), ACCESS="DIRECT", RECL=20, IOSTAT=istat)
      IF (istat/=0) THEN
         Iver = -2
      ELSE
         !     READ (UNIT=JUNIT, REC=1, END=930, ERR=930) IREC
         READ(UNIT=junit, REC=1, ERR=200) irec
         CLOSE(UNIT = junit)

         cname = " "
         CALL holchr(irec(5), 1, 4, cname, 1)

         IF (cname(2:2)/="-") GOTO 200

         Cver = cname

         IF (cname(1:1) == "4") THEN
            Iver = 4
         ELSE IF (cname(1:1) == "5") THEN
            Iver = 5
         ELSE IF (cname(1:1) == "6") THEN
            Iver = 6
         ELSE IF (cname(1:1) == "7") THEN
            Iver = 7
         ELSE
            GOTO 200
         END IF
      END IF
   END IF

   100 RETURN

   200 Iver = -3
   GOTO 100

END SUBROUTINE zfver
