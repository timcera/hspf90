SUBROUTINE datymd(Cdate, Iyr, Imon, Iday, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cdate
   INTEGER, INTENT(OUT) :: Iyr
   INTEGER, INTENT(OUT) :: Imon
   INTEGER, INTENT(OUT) :: Iday
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(3), DIMENSION(12), SAVE :: cmon
   CHARACTER(40) :: cstrng
   INTEGER :: i, ibeg, ich, idum1, ilen, inum, islash, istat, j, jslash, k, num
   INTEGER(KIND=INT32) :: ilarge
   INTEGER, EXTERNAL :: intgr, iscan, nscan
   EXTERNAL chrflb, chrlnb, datime, upcase
   !
   ! End of declarations
   !

   !     This subroutine takes a date, in a variety of styles,
   !     and converts it into an integer Year, Month, Day style date.
   !     If no year is provided, the current year is assumed.
   !     If no day is provided, the first of the month is assumed.

   !     Valid style dates include:
   !         March 21, 1982
   !         21 MAR 82
   !         21MAR82
   !         March 21, 1882
   !         March 82  (return julian date for March 21, 1982)
   !         21 March  (return julian date for March 21 of the current year
   !         [Note: March 21 will return julian date for March 1, 1921, not
   !          the 21st of March]
   !         3/21/82  or  3-21-82

   !     See the subroutine YMDDAT for a complete list

   DATA cmon(01)/"JAN"/
   DATA cmon(02)/"FEB"/
   DATA cmon(03)/"MAR"/
   DATA cmon(04)/"APR"/
   DATA cmon(05)/"MAY"/
   DATA cmon(06)/"JUN"/
   DATA cmon(07)/"JUL"/
   DATA cmon(08)/"AUG"/
   DATA cmon(09)/"SEP"/
   DATA cmon(10)/"OCT"/
   DATA cmon(11)/"NOV"/
   DATA cmon(12)/"DEC"/

   !     Determine the length of the input date, and transfer to CSTRNG
   CALL chrlnb(Cdate, ilen)
   IF ((ilen > 40) .OR. (ilen < 3)) THEN

      !     Error Processing
      Ierr = -1
   ELSE
      cstrng = Cdate(1:ilen)

      !     Convert any null or control characters to blanks
      DO i = 1, ilen
         ich = ichar(cstrng(i:i))
         IF (ich < 32) cstrng(i:i) = " "
      END DO
      j = ilen
      CALL chrlnb(cstrng(1:j), ilen)

      !     Convert all characters to upper case
      CALL upcase(cstrng(1:ilen))

      !     Scan for a Month, Day, Year style date
      !     (e.g. 3/24/82, or 3-24-82)
      islash = iscan(cstrng, 1, ilen, "/-", 1, 2, k)
      IF (islash <= 0) THEN

         !     Must be a normal style date (e.g. March 3, 1986)

         !     For all style dates, the year is always the last piece
         !     of information.  Read it first (then erase it)
         !     Look backwards for the first non-digit.
         i = nscan(cstrng, ilen, -ilen, "0123456789", 1, 10)
         inum = ilen - i

         IF (inum == 0) THEN
            !     If INUM = 0, No year given;  use current year
            CALL datime(Iyr, idum1, ilarge)

         ELSE IF ((i == 0) .OR. (inum <= 1) .OR. (inum > 4)) THEN
            Ierr = -1
            RETURN
         ELSE
            Iyr = intgr(cstrng, i + 1, inum, istat)
            IF (istat/=0) THEN
               Ierr = -1
               RETURN
            ELSE
               !     If the length of the date is 2 digits, 1900 is assumed
               !     (Using this logic, the year 8 A.D. is represented by 0008)
               IF (inum < 4) Iyr = Iyr + 2000
               !     Now erase the year (effectively done by resetting the length)
               ilen = i
            END IF
         END IF

         !     Scan for the Month
         DO j = 1, 12
            k = index(cstrng(1:ilen), cmon(j))
            IF (k > 0) THEN
               Imon = j
               GOTO 20
            END IF
         END DO
         !     No Month Found
         Ierr = -1
         RETURN

         !     Erase all non-numeric characters (this will leave us only the day)
         20 DO i = 1, ilen
            ich = ichar(cstrng(i:i))
            IF ((ich < 48) .OR. (ich > 57)) cstrng(i:i) = " "
         END DO

         !     Make sure this looks like a valid day
         CALL chrflb(cstrng(1:ilen), ibeg, num)

         !     If no day is provided (NUM=0), use the first day of the month
         IF (num == 0) THEN
            Iday = 1
         ELSE IF (num > 2) THEN
            Ierr = -1
            RETURN
         ELSE
            Iday = intgr(cstrng, ibeg, num, istat)
            IF (istat/=0) THEN
               Ierr = -1
               RETURN
            ELSE IF ((Iday < 1) .OR. (Iday > 31)) THEN
               Ierr = -1
               RETURN
            END IF
         END IF

         !     Dates in the Month, Day, Year style
      ELSE IF (islash == 1) THEN
         Ierr = -1
         RETURN
      ELSE
         Imon = intgr(cstrng, 1, islash - 1, istat)
         IF (istat/=0) THEN
            Ierr = -1
            RETURN
         ELSE IF ((Imon < 1) .OR. (Imon > 12)) THEN
            Ierr = -1
            RETURN
         ELSE

            jslash = iscan(cstrng, islash + 1, ilen - islash, "/-", 1, 2, k)
            IF (jslash == 0) jslash = ilen + 1
            Iday = intgr(cstrng, islash + 1, jslash - islash - 1, istat)
            IF (istat/=0) THEN
               Ierr = -1
               RETURN
            ELSE IF ((Iday < 1) .OR. (Iday > 31)) THEN
               Ierr = -1
               RETURN

            ELSE IF (jslash >= ilen) THEN
               CALL datime(Iyr, idum1, ilarge)
            ELSE

               Iyr = intgr(cstrng, jslash + 1, ilen - jslash, istat)
               IF (istat/=0) THEN
                  Ierr = -1
                  RETURN
               ELSE
                  IF (ilen - jslash == 2) Iyr = Iyr + 2000
               END IF
            END IF
         END IF

      END IF

      Ierr = 0

      RETURN
   END IF
END SUBROUTINE datymd
