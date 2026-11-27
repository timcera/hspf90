SUBROUTINE zprtc(Munit, Ibuff, Next)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Munit
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ibuff
   INTEGER, INTENT(INOUT) :: Next
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: cline
   REAL :: dbase
   INTEGER :: i, ibase, ilen, imeth, ipart, ipos, jline, nbytes, nparts, npre
   EXTERNAL chgtyp, gethol, holchr
   !
   ! End of declarations
   !

   !     Print Data Compression information (for time series data

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IBUFF(*)
   !     INTEGER IBUFF(*)

   !     Get compression scheme, base, etc. for this set
   CALL chgtyp(Ibuff(Next + 1), dbase)
   CALL gethol(Ibuff(Next + 2), 1, imeth)
   CALL gethol(Ibuff(Next + 2), 2, ibase)
   CALL gethol(Ibuff(Next + 2), 3, nbytes)
   CALL gethol(Ibuff(Next + 2), 4, npre)
   CALL gethol(Ibuff(Next + 2), 5, nparts)
   !     (NPRE is offset by 50 so that negative
   !     numbers can be stored in one byte)
   npre = npre - 50

   !     Get required parts and their lengths
   ipos = 6
   jline = 1
   cline = " "
   DO i = 1, nparts
      CALL gethol(Ibuff(Next + 2), ipos, ipart)
      ipos = ipos + 1
      CALL gethol(Ibuff(Next + 2), ipos, ilen)
      ipos = ipos + 1
      cline(jline:jline + 3) = "  " // char(64 + ipart) // "="
      IF (jline > 1) cline(jline:jline) = ","
      jline = jline + 4
      IF (ilen > 0) THEN
         CALL holchr(Ibuff(Next + 2), ipos, ilen, cline(jline:), 1)
         jline = jline + ilen
         ipos = ipos + ilen
      END IF
   END DO

   WRITE(Munit, 99001) cline(1:jline)
   99001 FORMAT(/, " Pathname Parts:", a)

   cline = " "
   IF (imeth == 1) cline = "Repeat"
   IF (imeth == 2) cline = "Delta"
   IF (imeth == 3) cline = "Repeat + Delta"
   IF (imeth == 4) cline = "Significant Digits"
   IF (imeth == 5) cline = "Repeat + Significant Digits"
   WRITE(Munit, 99002) imeth, cline(1:30)
   99002 FORMAT(" Compression Method:", i3, ";  ", a)

   IF ((imeth == 2) .OR. (imeth == 3)) THEN
      WRITE(Munit, 99003) npre
      99003 FORMAT(" Precision:", i3)
      IF (ibase > 0) WRITE(Munit, 99004) dbase
      99004 FORMAT(" Base Value Set to:", f8.3)
      IF (nbytes == 2) THEN
         WRITE(Munit, 99005)
         99005 FORMAT(" Two bytes allocated for each value.")
      ELSE
         WRITE(Munit, 99006)
         99006 FORMAT(" Compression Software selects allocation space", &
               " for the Delta scheme.")
      END IF
   END IF

END SUBROUTINE zprtc
