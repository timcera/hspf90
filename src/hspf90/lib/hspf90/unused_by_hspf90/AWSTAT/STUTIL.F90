!

SUBROUTINE wdgttm(Wdmfl, Dsn, Datbgn, Datend, Tsstep, Tcode, Tsfill, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT), DIMENSION(6) :: Datbgn
   INTEGER, INTENT(OUT), DIMENSION(6) :: Datend
   INTEGER, INTENT(OUT) :: Tsstep
   INTEGER, INTENT(OUT) :: Tcode
   REAL, INTENT(OUT) :: Tsfill
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(12) :: date
   INTEGER :: gpflg, index, ret, tdsfrc
   INTEGER, SAVE :: len1, len6, zero
   EXTERNAL copyi, wdbsgi, wdbsgr, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get period of record, time step, and missing value indicator
   !     from a data set.  Note that if either time step or time code
   !     is not present, they will be defaulted to 1 day (4).

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the wdm file
   !     DSN    - number of the data set
   !     DATBGN - starting date of data in DSN
   !     DATEND - ending date of data in DSN
   !     TSSTEP - time step, in TCODE units of the data in DSN
   !              defaults to 1, if not present
   !     TCODE  - time units of the data in DSN
   !              defaults to 4 (day), if not present
   !     TSFILL - missing value indicator
   !              defaults to 0.0, if not present
   !     RETC   - return code
   !                 0 - everything is ok
   !                -6 - no data present in data set
   !               -81 - data set does not exist
   !               -82 - data set exists but is not time series
   !               -85 - trying to write to a read-only data set

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len6, zero/1, 6, 0/

   !     + + + END SPECIFICATIONS + + +

   !     get period of record
   gpflg = 1
   CALL wtfndt(Wdmfl, Dsn, gpflg, tdsfrc, date(1), date(7), ret)
   IF (ret == 0) THEN
      !       data is present
      CALL copyi(len6, date(1), Datbgn)
      CALL copyi(len6, date(7), Datend)
      !       get time step
      index = 33
      CALL wdbsgi(Wdmfl, Dsn, index, len1, Tsstep, ret)
      IF (ret == 0) THEN
         !         time step present, get time code
         index = 17
         CALL wdbsgi(Wdmfl, Dsn, index, len1, Tcode, ret)
      END IF
      IF (ret == -107) THEN
         !         time step or time code is not present, default to 1 day
         Tsstep = 1
         Tcode = 4
         ret = 0
      END IF
      !       get missing value filler
      index = 32
      CALL wdbsgr(Wdmfl, Dsn, index, len1, Tsfill, ret)
      IF (ret == -107) THEN
         !         default to 0.0
         Tsfill = 0.0
         ret = 0
      END IF
      Retc = 0
   ELSE
      !       no data present
      CALL copyi(len6, zero, Datbgn)
      CALL copyi(len6, zero, Datend)
      Retc = ret
   END IF

END SUBROUTINE wdgttm


SUBROUTINE dsinfo(Wdmfl, Dsn, Len, Text)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Len
   INTEGER :: Wdmfl
   INTEGER :: Dsn
   CHARACTER(1), DIMENSION(Len) :: Text
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(16), SAVE :: cdsn
   INTEGER :: i0, i16, i6, i8, i80, ipos, istaid, olen, retcod, saind, salen
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(16) :: staid
   CHARACTER(1), DIMENSION(48) :: stanam
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL chrchr, intchr, wdbsgc, wdbsgi, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine creates a character string describing a data
   !     set.  The expected content of TEXT is attributes STAID and
   !     STANAM; this assumes LEN is long enough to accomodate both.
   !     If attribute STAID is not present or LEN is < 16 attribute
   !     ISTAID will be used.  If STANAM is not available or the
   !     remaining space is less than 48, attribute TSTYPE will be
   !     used if there is room.  If STAID, ISTAID, STANAM, and TSTYPE
   !     cannot be retrieved, the data set number is used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of wdm file
   !     DSN    - data set number
   !     LEN    - length of character string
   !     TEXT   - character string to be filled

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cdsn/"D", "a", "t", "a", " ", "s", "e", "t", " ", "n", "u", "m", "b", "e", "r", " "/, &
         & blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i6 = 6
   i8 = 8
   i16 = 16
   i80 = 80
   CALL zipc(Len, blnk, Text)

   !     try character station id
   saind = 2
   salen = 16
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, staid, retcod)
   IF (retcod == 0 .AND. 16 < Len) THEN
      !       station id found
      CALL chrchr(salen, staid, Text(1))
   ELSE
      !       try integer station id
      saind = 51
      salen = 1
      CALL wdbsgi(Wdmfl, Dsn, saind, salen, istaid, retcod)
      !         station id found
      IF (retcod == 0 .AND. 8 < Len) CALL intchr(istaid, i8, i0, olen, Text(1))
   END IF
   !     find current length
   ipos = lenstr(Len, Text(1))
   IF (ipos > 0) THEN
      ipos = ipos + 2
   ELSE
      ipos = 1
   END IF
   !     try station description
   saind = 45
   salen = 48
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, stanam, retcod)
   IF (retcod == 0 .AND. ipos + salen < Len) THEN
      !       station name found, put in title
      CALL chrchr(salen, stanam, Text(ipos))
   ELSE
      !       put time-series type in title
      saind = 1
      salen = 4
      CALL wdbsgc(Wdmfl, Dsn, saind, salen, tstype, retcod)
      IF (retcod == 0 .AND. ipos + salen < Len) THEN
         CALL chrchr(salen, tstype, Text(ipos))
         !         use data set number
      ELSE IF (ipos + 22 < Len) THEN
         CALL chrchr(i16, cdsn, Text(ipos))
         CALL intchr(Dsn, i6, i0, olen, Text(ipos + 16))
      END IF
   END IF

END SUBROUTINE dsinfo


SUBROUTINE dsinf1(Wdmfl, Dsn, Len, Text)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Len
   INTEGER :: Wdmfl
   INTEGER :: Dsn
   CHARACTER(1), DIMENSION(Len) :: Text
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk, star
   INTEGER :: i0, i8, istaid, olen, retcod, saind, salen
   CHARACTER(1), DIMENSION(16) :: staid
   EXTERNAL chrchr, intchr, wdbsgc, wdbsgi, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine attempts to retrieve the station number of
   !     the data set.  TEXT will contain the attribute STAID if
   !     it is present in the data set and LEN is at least 16.
   !     If STAID is not present or LEN is < 16, TEXT will contain
   !     the attribute ISTAID (assuming it is present and LEN is
   !     at least 8).  If neither STAID nor ISTAID is present,
   !     and LEN is at least 8, TEXT will be returned with the
   !     string 'no info.'

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of wdm file
   !     DSN    - data set number
   !     LEN    - length of character string
   !     TEXT   - character string to be filled

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk, star/" ", "*"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i8 = 8
   CALL zipc(Len, blnk, Text)
   IF (Len >= 16) THEN
      !       character station id will fit, try to get it
      saind = 2
      salen = 16
      CALL wdbsgc(Wdmfl, Dsn, saind, salen, staid, retcod)
      !         found station id, use it
      IF (retcod == 0) CALL chrchr(salen, staid, Text)
   ELSE
      !       not enough room, try integer station id
      retcod = -1
   END IF
   IF (Len >= 8 .AND. retcod/=0) THEN
      !       no character station id, integer will fit, try to get it
      saind = 51
      salen = 1
      CALL wdbsgi(Wdmfl, Dsn, saind, salen, istaid, retcod)
      IF (retcod == 0) THEN
         !         found station id
         CALL intchr(istaid, i8, i0, olen, Text)
      ELSE
         !         no information, fill with *
         CALL zipc(Len, star, Text)
      END IF
   END IF

END SUBROUTINE dsinf1


SUBROUTINE dsinf2(Wdmfl, Dsn, Lent1, Lent2, Lent3, Datbgn, Datend, Title1, Title2, Period)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lent1
   INTEGER, INTENT(IN) :: Lent2
   INTEGER :: Lent3
   INTEGER :: Wdmfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN), DIMENSION(3) :: Datbgn
   INTEGER, INTENT(IN), DIMENSION(3) :: Datend
   CHARACTER(1), DIMENSION(Lent1) :: Title1
   CHARACTER(1), DIMENSION(Lent2) :: Title2
   CHARACTER(1), DIMENSION(Lent3) :: Period
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: c8
   CHARACTER(16), SAVE :: cdsn
   CHARACTER(35) :: ctemp
   CHARACTER(4), SAVE :: ctype
   INTEGER :: found, istaid, justr, loc, olen, retcod, saind, salen
   INTEGER, SAVE :: i15, i4, i5, i8
   CHARACTER(1), DIMENSION(16) :: staid
   CHARACTER(1), DIMENSION(48) :: stanam
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL chrchr, cvarar, intchr, wdbsgc, wdbsgi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Fill a character string with information describing the data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of wdm file
   !     DSN    - data set number
   !     LENT1  - length of first title
   !     LENT2  - length of second title
   !     LENT3  - length of period of record
   !     TITLE1 - first title, contains station name if available,
   !              else contains station id if available,
   !              else contains dsn and, if available, TSTYPE.
   !     TITLE2 - second title, contains station id if available and
   !              if station name was available for TITLE1,
   !              else left blank
   !     PERIOD - period of record

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i4, i5, i8, i15, cdsn, ctype/4, 5, 8, 15, "Data set number ", "type"/

   !     + + + END SPECIFICATIONS + + +

   found = 0
   justr = 0

   !     look for station name
   saind = 45
   salen = 48
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, stanam, retcod)
   IF (retcod == 0) THEN
      !       station name found, put in title
      CALL chrchr(salen, stanam, Title1)
      found = 1
   END IF

   !     look for character station id
   saind = 2
   salen = 16
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, staid, retcod)
   IF (retcod/=0) THEN
      !       character station id not found, try integer
      saind = 51
      salen = 1
      CALL wdbsgi(Wdmfl, Dsn, saind, salen, istaid, retcod)
      IF (retcod == 0) THEN
         !         integer station id found
         IF (found == 0) THEN
            !           put in first title since still empty
            WRITE(c8, 99001) istaid

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(i8)
            CALL cvarar(i8, c8, i8, Title1)
            found = 1
         ELSE
            !           put station id in second title
            CALL intchr(istaid, i8, justr, olen, Title2)
         END IF
      END IF
      !       character station id found
   ELSE IF (found == 0) THEN
      !         put station id in first title since station name not found
      CALL chrchr(salen, staid, Title1)
      found = 1
   ELSE
      !         put station id in second title
      CALL chrchr(salen, staid, Title2)
   END IF

   IF (found == 0) THEN
      !       both titles still empty, put dsn in first title
      CALL cvarar(i15, cdsn, i15, Title1)
      CALL intchr(Dsn, i5, justr, olen, Title1(16))
      loc = 16 + olen
      !       try to add tstype
      saind = 1
      salen = 4
      CALL wdbsgc(Wdmfl, Dsn, saind, salen, tstype, retcod)
      IF (retcod == 0) THEN
         !         add type
         CALL cvarar(i4, ctype, i4, Title1(loc))
         loc = loc + 5
         CALL chrchr(salen, tstype, Title1(loc))
      END IF
   END IF

   !     period of record
   WRITE(ctemp, 99002) Datbgn, Datend
   99002 FORMAT("For period ", i4, "/", i2, "/", i2, " to ", i4, "/", i2, "/", i2)
   CALL cvarar(Lent3, ctemp, Lent3, Period)

END SUBROUTINE dsinf2


SUBROUTINE gtinfo(Wdmfl, Dsn, Staid, Stanam, Tstype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmfl
   INTEGER :: Dsn
   CHARACTER(1), DIMENSION(16) :: Staid
   CHARACTER(1), DIMENSION(48) :: Stanam
   CHARACTER(1), DIMENSION(4) :: Tstype
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80) :: descrp
   INTEGER :: istaid, len, olen, retcod, saind, salen
   INTEGER, SAVE :: justl
   EXTERNAL chrchr, intchr, wdbsgc, wdbsgi, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This rourine returns desscriptive information about the
   !     requested data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of wdm file
   !     DSN    - data set number
   !     STAID  - station id (first tries for attribute staid,
   !              then tries istaid; istaid is left justified)
   !     STANAM - station name (first tries for attribute stanam,
   !              then tries descrp; descrp is truncated to 48
   !              characters)
   !     TSTYPE - tstype

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk, justl/" ", 1/

   !     + + + END SPECIFICATIONS + + +

   !     try character station id
   saind = 2
   salen = 16
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, Staid, retcod)
   IF (retcod/=0) THEN
      !       try integer station id
      saind = 51
      salen = 1
      CALL wdbsgi(Wdmfl, Dsn, saind, salen, istaid, retcod)
      IF (retcod == 0) THEN
         !         station id found
         len = 16
         CALL intchr(istaid, len, justl, olen, Staid)
      ELSE
         !         nothing, make sure it is blank
         len = 16
         CALL zipc(len, blnk, Staid)
      END IF
   END IF

   !     try station description
   saind = 45
   salen = 48
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, Stanam, retcod)
   IF (retcod/=0) THEN
      !       station name not found, try descrp
      saind = 10
      salen = 80
      CALL wdbsgc(Wdmfl, Dsn, saind, salen, descrp, retcod)
      IF (retcod == 0) THEN
         !         descrp found, user first 48 characters
         len = 48
         CALL chrchr(len, descrp, Stanam)
      ELSE
         !         nothing, make sure it is blank
         len = 48
         CALL zipc(len, blnk, Stanam)
      END IF
   END IF

   !     try tstype
   saind = 1
   salen = 4
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, Tstype, retcod)
   IF (retcod/=0) THEN
      !       nothing, make sure it is blank
      len = 4
      CALL zipc(len, blnk, Tstype)
   END IF

END SUBROUTINE gtinfo
