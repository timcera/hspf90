!

SUBROUTINE cvwtat(messfl, parmcd, tstype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: parmcd
   CHARACTER(1), INTENT(OUT), DIMENSION(4) :: tstype
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   INTEGER :: cont, i, indx, init, len, sgrp
   INTEGER, SAVE :: first, sclu
   CHARACTER(11) :: temp
   CHARACTER(1), DIMENSION(72) :: txt
   CHARACTER(1), DIMENSION(4, 100), SAVE :: type
   EXTERNAL wmsgtt, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Supply a tstype based on the parameter code

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     PARMCD - Watstore parameter code
   !     TSTYPE - 4-character descriptor based on PARMCD

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sclu, blnk, first/106, " ", 1/

   !     + + + END SPECIFICATIONS + + +

   IF (first == 1) THEN
      !       first time, blank out tstype array
      len = 400
      CALL zipc(len, blnk, type)
      !       get known tstypes
      sgrp = 2
      init = 1
      loop_1_1: DO
         !         get next line from the message file
         len = 11
         CALL wmsgtt(messfl, sclu, sgrp, init, len, txt, cont)
         WRITE(temp, 99003)(txt(i), i = 1, 11)

         !     + + + OUTPUT FORMATS + + +
         99003 FORMAT(11A1)
         init = 0
         READ(temp(7:11), 99001) indx

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i5)
         IF (0 < indx .AND. indx < 101) THEN
            !           within expected parameter range
            READ(temp(1:4), 99002)(type(i, indx), i = 1, 4)
            99002 FORMAT(4A1)
         END IF
         IF (cont/=1) THEN
            first = 2
            EXIT loop_1_1
         END IF
      END DO loop_1_1
   END IF

   !     determine tstype that corresponds to parameter code
   IF (0 < parmcd .AND. parmcd <= 100) THEN
      !       may know this parameter
      tstype(1) = type(1, parmcd)
      tstype(2) = type(2, parmcd)
      tstype(3) = type(3, parmcd)
      tstype(4) = type(4, parmcd)
   ELSE
      !       do not know this parameter
      len = 4
      CALL zipc(len, blnk, tstype)
   END IF

END SUBROUTINE cvwtat


SUBROUTINE inhrmn(delt, hr, mn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: delt
   INTEGER, INTENT(INOUT) :: hr
   INTEGER, INTENT(INOUT) :: mn
   !
   ! Local variable declarations
   !
   INTEGER :: time
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine converts the hour and minute from the end
   !     of a timestep to hour and minute at the beginning of the
   !     timestep.  Generally used with WATSTORE unit values card
   !     image input.  If both HR and MN are zero, they will not be
   !     changed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - time step in minutes
   !     HR     - input as hour at end of timestep
   !              output as hour at start of timestep
   !     MN     - input as minute at end of timestep
   !              output as minute at start of timestep

   !     + + + LOCAL VARIABLES

   !     + + + END SPECIFICATIONS + + +

   IF (hr/=0 .OR. mn/=0) THEN
      time = hr * 60 + mn - delt
      hr = time / 60
      mn = time - hr * 60
   END IF

END SUBROUTINE inhrmn


SUBROUTINE ioclnd(calnd, clndyr, mnth, year)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(2) :: calnd
   INTEGER, INTENT(IN) :: clndyr
   INTEGER, INTENT(IN) :: mnth
   INTEGER, INTENT(OUT) :: year
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Given a calendar year and month returns the water, climate,
   !     calendar, or other year, as appropriate for the beginning and
   !     ending months of the year or season.  The year returned is the
   !     year at the end of the season.  For example, if CALND(1) = 10
   !     (October) and CALND(2) = 9 (September) for a water year, for
   !     CLNDYR = 1989 and MNTH = 11 (November), the subroutine returns
   !     the value 1990 for YEAR.
   !     For calendar year: CALND(1) = 1  and CALND(2) = 12
   !     For water year:    CALND(1) = 10 and CALND(2) = 9
   !     For climatic year: CALND(1) = 4  and CALND(2) = 3

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARUGMENT DEFINITIONS + + +
   !     CALND  - calender months for year or season
   !              (1) - beginning month (1-Jan,...12-Dec)
   !              (2) - ending month (1-Jan,...12-Dec)
   !     CLNDYR - calendar year
   !     MNTH   - calendar month, if zero, YEAR = CLNDYR
   !     YEAR   - climatic or seasonal year containing CLNDYR, MNTH

   !     + + + END SPECIFICATIONS + + +

   !     initialize year to invalid
   year = 0
   IF (1 <= calnd(1) .AND. calnd(1) <= 12 .AND. 1 <= calnd(2) .AND. calnd(2) <= 12 .AND. 0 < clndyr&
         .AND. &
         & clndyr <= 2100) THEN
      !       valid months for calendar and valid year for date
      IF (1 <= mnth .AND. mnth <= 12) THEN
         !         valid month
         IF (calnd(1) <= calnd(2)) THEN
            !           calendar year or partial year within calendar year
            !             month is within year or part of year
            IF (calnd(1) <= mnth .AND. mnth <= calnd(2)) year = clndyr
         ELSE IF (mnth < calnd(1) .OR. mnth > calnd(2)) THEN
            !           year or season that crosses the Dec/Jan boundry
            IF (mnth > calnd(2)) THEN
               !             adjust calendar year for season or year
               year = clndyr + 1
            ELSE
               !             no adjustment needed for year
               year = clndyr
            END IF
         END IF
      ELSE IF (mnth == 0) THEN
         !         no month, go with calendar year
         year = clndyr
      END IF
   END IF

END SUBROUTINE ioclnd


FUNCTION pkqlty(lenq, qflags)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: lenq
   INTEGER :: pkqlty
   CHARACTER(1), DIMENSION(lenq) :: qflags
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: break, len1, miss, nstr, off
   INTEGER, EXTERNAL :: chkstr, lenstr
   INTEGER :: i, len, qmax, qrel, qual
   CHARACTER(1), DIMENSION(14), SAVE :: qf
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Given Watstore peak flow qualification codes, returns a
   !     single wdm time series quality code.

   !     + + + DUMMY ARUGMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LENQ   - number of qualificaton codes that may be present
   !     QFLAGS - array of watstore peak flow qualification codes

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNAL + + +

   !     + + + DATA INITIALZATIONS + + +
   DATA len1, nstr, break, miss, off/1, 14, 9, 15, 10/
   DATA qf/"1", "2", "7", "A", "B", "D", "E", "9", "C", "3", "5", "6", "4", "8"/

   !     + + + END SPECIFICATIONS + + +

   !     determine actual number of qualification codes
   len = lenstr(lenq, qflags)
   IF (len == 0) THEN
      !       no qualification codes, assume good
      qual = 0
   ELSE
      !       qualification code(s) present, check each one
      qmax = 0
      DO i = 1, len
         !         get relative severity for qualification code
         qrel = chkstr(len1, nstr, qflags(i), qf)
         !           this qualification code more serious than previous
         IF (qrel > qmax) qmax = qrel
      END DO
      !       determine quality code
      IF (qmax == 0) THEN
         !         found an unknown qualification code
         qual = miss
      ELSE IF (qmax > break) THEN
         !         increase quality code for unacceptable qualification code
         qual = qmax + off
      ELSE
         !         acceptable quality code
         qual = qmax
      END IF
   END IF

   pkqlty = qual

END FUNCTION pkqlty


SUBROUTINE inwsta(sta, stac, stai)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(15), INTENT(IN) :: sta
   CHARACTER(1), DIMENSION(16) :: stac
   INTEGER, INTENT(OUT) :: stai
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: bad, len
   INTEGER, EXTERNAL :: crinte, lenstr
   INTEGER :: i, lenc
   EXTERNAL lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     From a character*15 variable containing a station number,
   !     determine the character array station id and, if possible,
   !     the integer station id.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     STA    - station id as a character variable
   !     STAC   - station id as a character array, 16th positon is
   !              set to blank
   !     STAI   - integer version of station id
   !              0 - station id contains non-numeric characters or
   !                  is larger than can be represented as an integer
   !              non-zero - station id can be represented as an integer

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA bad, len/ -999, 16/

   !     + + + END SPECIFICATIONS + + +

   !     fill character station id
   READ(sta, 99001)(stac(i), i = 1, 15)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(15A1)
   stac(16) = " "

   !     left justify station
   CALL lftstr(len, stac)

   !     set integer station id
   lenc = lenstr(len, stac)
   IF (lenc > 0) THEN
      stai = crinte(bad, lenc, stac)
   ELSE
      stai = bad
   END IF

END SUBROUTINE inwsta


SUBROUTINE ndytst(ndys, tstype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(5), INTENT(IN) :: ndys
   CHARACTER(1), INTENT(OUT), DIMENSION(4) :: tstype
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Convert a 5-character n-day designation to a 4-character
   !     TSTYPE.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NDYS   - n-day identification
   !              1:2 - high or low indication
   !                    " 2" - low flow
   !                    " 3" - high flow
   !                    others - unknown
   !              3:5 - number of days for flow
   !     TSTYPE - type of data
   !              1:1 - "L" if NDYS(1:2) is " 2"
   !                  - "H" if NDYS(1:2) is " 3"
   !                    "U" for all other values
   !              2:4 - number of days for flow

   !     + + + END SPECIFICATIONS + + +

   IF (ndys(1:2) == " 2") THEN
      !       low flow n-day
      tstype(1) = "L"
   ELSE IF (ndys(1:2) == " 3") THEN
      !       high flow n-day
      tstype(1) = "H"
   ELSE
      !       unknown code
      tstype(1) = "U"
   END IF
   tstype(2) = ndys(3:3)
   tstype(3) = ndys(4:4)
   tstype(4) = ndys(5:5)

END SUBROUTINE ndytst
