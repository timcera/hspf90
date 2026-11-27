SUBROUTINE zlahey(Cname, Iunit)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cname
   INTEGER, INTENT(OUT) :: Iunit
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: ch
   INTEGER(KIND=INT32) :: iadd, itemp, ivalue
   INTEGER :: istat
   EXTERNAL holchr
   !
   ! End of declarations
   !

   OPEN(UNIT = Iunit, ACCESS="DIRECT", RECL=4, FILE=Cname, STATUS="OLD", IOSTAT=istat)

   !     Check that this is a DSS file
   READ(UNIT=Iunit, REC=1, ERR=100, IOSTAT=istat) ivalue
   CALL holchr(ivalue, 1, 4, ch, 1)
   IF (ch == "ZDSS") THEN

      !     Check that this is a version 6 DSS file
      READ(UNIT=Iunit, REC=5, ERR=100, IOSTAT=istat) ivalue
      CALL holchr(ivalue, 1, 4, ch, 1)
      IF (ch(1:2) == "6-") THEN

         !     Get the current file size.
         READ(UNIT=Iunit, REC=6, ERR=100, IOSTAT=istat) iadd
         !     Compute the location of the last word in the file
         itemp = (iadd - 1) / 127
         iadd = (itemp + 1) * 128

         !     See if this word exists
         READ(UNIT=Iunit, REC=iadd, IOSTAT=istat) ivalue
         !     If it does not (ISTAT set to -1), write it (as a zero value)
         IF (istat < 0) THEN
            ivalue = 0
            WRITE(UNIT=Iunit, REC=iadd) ivalue
         END IF
      END IF
   END IF

   !     Now close the file
   100 CLOSE(UNIT = Iunit)
END SUBROUTINE zlahey
