SUBROUTINE ymddat(Iyr, Imon, Iday, Istyle, Cdate, Ndate, Ierr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iyr
   INTEGER, INTENT(INOUT) :: Imon
   INTEGER, INTENT(INOUT) :: Iday
   INTEGER, INTENT(IN) :: Istyle
   CHARACTER(*) :: Cdate
   INTEGER, INTENT(OUT) :: Ndate
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(3) :: cday
   CHARACTER(1) :: cdelim
   CHARACTER(10) :: cmon
   CHARACTER(10), DIMENSION(12), SAVE :: cmons
   CHARACTER(20) :: ctdate
   CHARACTER(4) :: ctemp, cyr
   INTEGER :: ibstyl, ipos, jlen, jstyle, jyr, k, nday, nmon, nyr
   LOGICAL :: l4chyr, lcaps
   INTEGER, DIMENSION(12), SAVE :: nmons
   EXTERNAL chrlnb, remblk, upcase
   !
   ! End of declarations
   !

   !     YMDDAT Converts a date in a Year, Month, Day integer form
   !     into a Character date, availabe in several styles
   !     Input:
   !        IYR:  The integer year, either 2 or 4 digits
   !        IMON: The integer month
   !        IDAY: The integer day
   !        ISTYLE:  The output style form, as shown below
   !     Output:
   !        CDATE:  A character variable to contain the date (should be
   !                long enough to hold the date
   !        NDATE:  The number of characters in CDATE
   !        IERR:   Status flag, 0=OK, -1=ERROR.  Generally, the only
   !                Errors occur from integer dates outside the valid range

   !  ISTYLE  Form   ISTYLE   Form      ISTYLE   Form      ISTYLE   Form
   !      LC, 4 CH YR       LC, 2 CH YR     UC, 4 CH YR      UC, 2 CH YR
   !  0:  June 2, 1985  10:  June 2, 85  100:  JUNE 2, 1985  110:  JUNE 2,
   !  1:  Jun 2, 1985   11:  Jun 2, 85   101:  JUN 2, 1985   111:  JUN 2, 8
   !  2:  2 June 1985   12:  2 June 85   102:  2 JUNE 1985   112:  2 JUNE 8
   !  3:  June 1985     13:  June 85     103:  JUNE 1985     113:  JUNE 85
   !  4:  02Jun1985     14:  02Jun85     104:  02JUN1985     114:  02JUN85
   !  5:  2Jun1985      15:  2Jun85      105:  2JUN1985      115:  2JUN85
   !  6:  Jun1985       16:  Jun85       106:  JUN1985       116:  JUN85
   !  7:  02 Jun 1985   17:  02 Jun 85   107:  02 JUN 1985   117:  02 JUN 8
   !  8:  2 Jun 1985    18:  2 Jun 85    108:  2 JUN 1985    118:  2 JUN 85
   !  9:  Jun 1985      19:  Jun 85      109:  JUN 1985      119:  JUN 85

   !     ISTYLE=-1:  CDATE = 6/2/85       ISTYLE=-11:  CDATE = 06/02/85
   !     ISTYLE=-2:  CDATE = 6-2-85       ISTYLE=-12:  CDATE = 06-02-85

   DATA cmons(1)/"January   "/, nmons(1)/7/
   DATA cmons(2)/"February  "/, nmons(2)/8/
   DATA cmons(3)/"March     "/, nmons(3)/5/
   DATA cmons(4)/"April     "/, nmons(4)/5/
   DATA cmons(5)/"May       "/, nmons(5)/3/
   DATA cmons(6)/"June      "/, nmons(6)/4/
   DATA cmons(7)/"July      "/, nmons(7)/4/
   DATA cmons(8)/"August    "/, nmons(8)/6/
   DATA cmons(9)/"September "/, nmons(9)/9/
   DATA cmons(10)/"October   "/, nmons(10)/7/
   DATA cmons(11)/"November  "/, nmons(11)/8/
   DATA cmons(12)/"December  "/, nmons(12)/8/

   !     CHECK FOR ERRORS
   IF ((Imon < 1) .OR. (Imon > 12)) THEN

      !     ERROR
      Ierr = -1
   ELSE IF ((Iday < 1) .OR. (Iday > 31)) THEN
      Ierr = -1
   ELSE IF ((Iyr < 0) .OR. (Iyr > 9999)) THEN
      Ierr = -1
   ELSE

      Ierr = 0
      ctdate(1:20) = " "

      IF (Istyle < 0) THEN
         IF ((Istyle == -2) .OR. (Istyle == -12)) THEN
            cdelim = "-"
         ELSE
            cdelim = "/"
         END IF

         jyr = Iyr
         IF (Iyr > 1900) jyr = Iyr - 1900
         IF (Istyle < -10) THEN
            WRITE(cday(1:2), 99001) Iday
            WRITE(cmon(1:2), 99001) Imon
            WRITE(cyr(1:2), 99001) jyr
         ELSE
            WRITE(cday(1:2), 99002) Iday
            WRITE(cmon(1:2), 99002) Imon
            WRITE(cyr(1:2), 99002) jyr
         END IF

         ctdate = cmon(1:2) // cdelim // cday(1:2) // cdelim // cyr(1:2)
         CALL remblk(ctdate(1:8), Cdate, Ndate)

      ELSE

         jstyle = Istyle
         IF (jstyle >= 100) THEN
            lcaps = .TRUE.
            jstyle = jstyle - 100
         ELSE
            lcaps = .FALSE.
         END IF

         IF (jstyle >= 10) THEN
            l4chyr = .FALSE.
         ELSE
            l4chyr = .TRUE.
         END IF

         ibstyl = mod(jstyle, 10)

         !     GET MONTH
         cmon = cmons(Imon)
         IF ((ibstyl > 6) .OR. (ibstyl == 1)) THEN
            nmon = 4
            cmon(4:4) = " "
         ELSE IF (ibstyl < 4) THEN
            nmon = nmons(Imon) + 1
         ELSE
            nmon = 3
         END IF

         !     GET YEAR
         jyr = Iyr
         IF (Iyr < 100) jyr = jyr + 1900
         WRITE(ctemp(1:4), "(I4.4)") jyr
         IF (l4chyr) THEN
            cyr = ctemp
            nyr = 4
         ELSE
            cyr = ctemp(3:4)
            nyr = 2
         END IF

         !     GET DAY
         cday(1:3) = "   "
         k = mod(ibstyl, 3)
         IF ((k == 1) .AND. (ibstyl > 1)) THEN
            WRITE(cday(1:2), "(I2.2)") Iday
            nday = 2
         ELSE IF ((k == 2) .OR. (ibstyl <= 1)) THEN
            IF (Iday > 9) THEN
               WRITE(cday(1:2), "(I2)") Iday
               nday = 2
            ELSE
               WRITE(cday(1:1), "(I1)") Iday
               nday = 1
            END IF
         ELSE
            nday = 0
         END IF

         !     SHOULD A BLANK FOLLOW THE DAY?
         IF ((ibstyl == 2) .OR. (ibstyl == 7) .OR. (ibstyl == 8)) nday = nday + 1

         !     NOW PUT TOGETHER DATE
         IF (ibstyl > 1) THEN
            ipos = 1
            IF (nday > 0) THEN
               ctdate(ipos:nday) = cday(1:nday)
               ipos = ipos + nday
            END IF
            ctdate(ipos:) = cmon(1:nmon) // cyr(1:nyr)

         ELSE
            ctdate = cmon(1:nmon) // cday(1:nday) // ", " // cyr(1:nyr)
         END IF

         IF (lcaps) CALL upcase(ctdate)
         CALL chrlnb(ctdate(1:20), Ndate)
         jlen = len(Cdate)
         IF (Ndate > jlen) Ndate = jlen
         Cdate = ctdate

      END IF

      RETURN
   END IF
   99001 FORMAT(i2.2)
   99002 FORMAT(i2)
END SUBROUTINE ymddat
