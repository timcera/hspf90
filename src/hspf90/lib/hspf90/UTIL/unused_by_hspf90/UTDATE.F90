! SUBROUTINE datnxt was moved from '../UTDATE.F90'
SUBROUTINE datnxt(Intrvl, Upback, Date)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Based on the value of UPBACK, this routine adds or subtracts
   !     the time interval INTRVL from the current date and time DATE.
   !     The time convention has midnite as 24:00 of previous day, not
   !     as 00:00 of next day.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Intrvl
   INTEGER, INTENT(IN) :: Upback
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INTRVL - time step, in minutes
   !     UPBACK - flag indicating direction in time to move:
   !              >0  - move forward in time
   !              <=0 - move back in time
   !     DATE   - date to be modified

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, hr, min, month, sec, year
   INTEGER(KIND=INT32) :: dhr, dmin, i4t0, i4t24, i4t60, tt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4t24 = 24
   i4t60 = 60
   i4t0 = 0

   year = Date(1)
   month = Date(2)
   day = Date(3)
   hr = Date(4)
   min = Date(5)
   sec = Date(6)

   dmin = min
   dhr = hr

   IF (Upback > 0) THEN
      !       move forward in time
      dmin = dmin + Intrvl
      IF (dmin >= i4t60 .OR. dhr >= i4t24) THEN
         tt = dmin / 60
         dmin = dmin - tt * 60
         dhr = dhr + tt
         IF (dhr >= i4t24) THEN
            IF (dhr/=i4t24 .OR. dmin/=i4t0) THEN
               tt = dhr / 24
               !           special case for daily timestep to keep convention
               IF (mod(dhr, i4t24) == 0 .AND. dmin == i4t0) tt = tt - 1
               dhr = dhr - tt * 24
               day = day + tt
               DO WHILE (day > daymon(year, month))
                  day = day - daymon(year, month)
                  month = month + 1
                  IF (month > 12) THEN
                     month = 1
                     year = year + 1
                  END IF
               END DO
            END IF
         END IF
      END IF
   ELSE
      !       move back in time
      dmin = dmin - Intrvl
      IF (dmin <= i4t0) THEN
         tt = dmin / 60 - 1
         dmin = dmin - tt * 60
         dhr = dhr + tt
         IF (dmin == i4t60) THEN
            dmin = 0
            dhr = dhr + 1
         END IF
         IF (dhr <= i4t0) THEN
            tt = dhr / 24 - 1
            dhr = dhr - tt * 24
            day = day + tt
            DO WHILE (day <= 0)
               month = month - 1
               IF (month <= 0) THEN
                  month = 12
                  year = year - 1
               END IF
               day = daymon(year, month) + day
            END DO
         END IF
      END IF
   END IF

   min = dmin
   hr = dhr
   Date(1) = year
   Date(2) = month
   Date(3) = day
   Date(4) = hr
   Date(5) = min
   Date(6) = sec

END SUBROUTINE datnxt


! SUBROUTINE jdmody was moved from '../UTDATE.F90'
SUBROUTINE jdmody(Year, Jday, Mon, Day)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a julian day to month and day, leap year taken
   !     into account.  YEAR and JDAY are assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(IN) :: Jday
   INTEGER, INTENT(INOUT) :: Mon
   INTEGER, INTENT(OUT) :: Day

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YEAR   - year
   !     JDAY   - julian date
   !     MON    - month
   !     DAY    - day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(12, 2), SAVE :: mocum

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lpfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA mocum/31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334, 365, 31, 60, 91, 121, 152, 182, &
         213, 244, 274, 305, 335, 366/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check for leap year
   lpfg = 1
   !y2k  IF (MOD(YEAR,4).EQ.0.AND.MOD(YEAR,100).NE.0) LPFG= 2
   IF (mod(Year, 4) == 0 .AND. (mod(Year, 100)/=0 .OR. mod(Year, 400) == 0)) lpfg = 2

   Mon = 0
   Loop_1_1: DO
      Mon = Mon + 1
      IF (Jday <= mocum(Mon, lpfg)) THEN

         Day = Jday
         IF (Mon > 1) Day = Jday - mocum(Mon - 1, lpfg)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE jdmody


! SUBROUTINE dtmcmn was moved from '../UTDATE.F90'
SUBROUTINE dtmcmn(Ndat, Strt, Stop, Tstep, Tcode, Sdat, Edat, Ts, Tc, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the time period common to a number of pairs of dates.
   !     Determine the smallest common time step and unit.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndat
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Strt
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Stop
   INTEGER, INTENT(IN), DIMENSION(Ndat) :: Tstep
   INTEGER, INTENT(IN), DIMENSION(Ndat) :: Tcode
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdat
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edat
   INTEGER, INTENT(OUT) :: Ts
   INTEGER, INTENT(OUT) :: Tc
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDAT   - number of pairs of dates
   !     STRT   - array of beginning dates
   !     STOP   - array of ending dates
   !     TSTEP  - array of time steps
   !     TCODE  - array of time units codes
   !              1 - second        4 - day
   !              2 - minute        5 - month
   !              3 - hour          6 - year
   !     SDAT   - common starting date
   !     EDAT   - common ending date
   !     TS     - smallest common time step
   !     TC     - smallest common time units
   !              1 - second        4 - day
   !              2 - minute        5 - month
   !              3 - hour          6 - year
   !     RETCOD - return code
   !               0 - there is a common time period and time step and units
   !              -1 - there is no common time period
   !              -2 - there is a common time period, but the time step and
   !                    time units are not compatible

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ln, n, retc, tcdcmp, tstepf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cmptim, datcmn, zipi

   !     + + + LOCAL DEFINITIONS + + +
   !     TSTEPF - time step compatibility flag
   !              0 - compatible time steps
   !              1 - incompatible time steps
   !     TCDCMP - flag indicating order of time steps
   !               0 - time steps are the same
   !               1 - first time step is smaller
   !               2 - second time step is smaller
   !              -1 - time units span day-month boundry

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   retc = 0
   !     get common time period
   CALL datcmn(Ndat, Strt, Stop, Sdat, Edat, retc)
   IF (retc == 0) THEN
      !       get common time step and units
      Ts = Tstep(1)
      Tc = Tcode(1)
      IF (Ndat > 1) THEN
         !         check others
         n = 1
         Loop_1_1: DO
            !           look for smallest common time step and unit
            n = n + 1
            CALL cmptim(Tcode(n), Tstep(n), Tc, Ts, tstepf, tcdcmp)
            IF (tstepf/=0 .OR. tcdcmp == -1) THEN
               !             incompatible time steps or time units span day-month boundry
               retc = -2
               !             compatible time steps, do not span day-month boundry
            ELSE IF (tcdcmp == 2) THEN
               !               new larger time step
               Ts = Tstep(n)
               Tc = Tcode(n)
            END IF
            IF (n >= Ndat .OR. retc/=0) THEN
               IF (retc == -2) THEN
                  !           time step and time units are not all compatible
                  Ts = 0
                  Tc = 0
               END IF
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   ELSE
      !       no common time period
      retc = -1
      ln = 6
      n = 0
      CALL zipi(ln, n, Sdat)
      CALL zipi(ln, n, Edat)
      Ts = 0
      Tc = 0
   END IF
   Retcod = retc

END SUBROUTINE dtmcmn


! SUBROUTINE gtmonc was moved from '../UTDATE.F90'
SUBROUTINE gtmonc(Indx, Len, Loru, Leno, Month)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Given the number of the month and a length, returns the
   !     character string for that month.
   !     For LEN >= 9, the full month is returned.
   !     For LEN  = 3, the standard 3-character abbreviation is returned.
   !     For LEN  = 1, the first character of the month is returned
   !     For LEN  = 2, the first 2 characters of the standard 3-character
   !                   abbreviation are returned
   !     For LEN < 9 & > 4, the first LEN characters of the full month
   !                   are returned.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Indx
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Loru
   INTEGER, INTENT(OUT) :: Leno
   CHARACTER(1), INTENT(OUT), DIMENSION(Len) :: Month

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INDX   - index number of the month (1-jan,2-feb,...,12-dec)
   !     LEN    - available length for month
   !     LORU   - flag for case
   !              1 - first letter upper case, remaining letters lower case
   !              2 - all letters upper case
   !     LENO   - actual characters in month
   !              returns 0 if indx not a valid month or len < 1
   !     MONTH  - character string of lenght LEN containing name of month

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(9), DIMENSION(12, 2), SAVE :: mol
   CHARACTER(3), DIMENSION(12, 2), SAVE :: mos
   INTEGER, DIMENSION(12), SAVE :: noc

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: case, i, lenl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA mos/"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec", &
         "JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC"/
   DATA mol/"January  ", "February ", "March    ", "April    ", "May      ", "June     ", &
         "July     ", "August   ", "September", "October  ", "November ", "December ", "JANUARY  "&
         , &
         "FEBRUARY ", "MARCH    ", "APRIL    ", "MAY      ", "JUNE     ", "JULY     ", "AUGUST   "&
         , &
         "SEPTEMBER", "OCTOBER  ", "NOVEMBER ", "DECEMBER "/
   DATA noc/7, 8, 5, 5, 3, 4, 4, 6, 9, 7, 8, 8/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Loru == 1 .OR. Loru == 2) THEN
      !       valid case flag
      case = Loru
   ELSE
      !       invalid case flag, default to mixed case
      case = 1
   END IF

   IF (Indx < 1 .OR. Indx > 12) THEN
      !       invalid month
      Leno = 0
   ELSE IF (Len < 1) THEN
      !       invalid length, return nothing
      Leno = 0
   ELSE IF (Len >= 1 .AND. Len <= 3) THEN
      !       return short month
      READ(mos(Indx, case), 99001)(Month(i), i = 1, Len)
      Leno = Len
   ELSE IF (Len >= 9) THEN
      !       return full month
      lenl = 9
      READ(mol(Indx, case), 99001)(Month(i), i = 1, lenl)
      Leno = noc(Indx)
   ELSE
      !       return as much of full month as allowed
      READ(mol(Indx, case), 99001)(Month(i), i = 1, Len)
      IF (Len < noc(Indx)) THEN
         !         not enough room for full length
         Leno = Len
      ELSE
         !         month fit
         Leno = noc(Indx)
      END IF
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(9A1)

END SUBROUTINE gtmonc


! SUBROUTINE dhleap was moved from '../UTDATE.F90'
SUBROUTINE dhleap(Datbgn, Stmo, Edmo, Lpday, Lpyrs)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Given a starting date and the season begin and end months,
   !     determine where leap day occurs in the series and determine
   !     when the the first leap year occurs.  Assumptions: (1) datbgn
   !     is a valid date and (2) the STMO and EDMO months define a season
   !     equal to or shorter than a full year.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Datbgn
   INTEGER, INTENT(IN) :: Stmo
   INTEGER, INTENT(IN) :: Edmo
   INTEGER, INTENT(INOUT) :: Lpday
   INTEGER, INTENT(OUT) :: Lpyrs

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATBGN - beginning date
   !     STMO   - beginning month of season
   !     EDMO   - ending month of season
   !     LPDAY  - postion in season where leap day occurs,
   !              returns 0 if leap day not contained in season
   !     LPYRS  - offset to first leap year in time series
   !              0 - current season contains leap day
   !              1 - second season in series will contain leap day
   !              2 - third season in series will contain leap day
   !              3 - fourth season in series will contain leap day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6), SAVE :: datlep

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tsstep, tunits

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: dhlpyr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA datlep/0, 2, 28, 24, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL timdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tunits = 4
   tsstep = 1

   IF ((Stmo == 2 .OR. Edmo == 2) .OR. (Stmo > 2 .AND. Edmo >= 2 .AND. Stmo > Edmo) .OR. &
         (Stmo == 1 .AND. Edmo >= 2)) THEN
      !       February is included in season, which positon is leap day
      IF (Stmo <= 2) THEN
         !         February in starting year of season
         datlep(1) = Datbgn(1)
         !y2k      LPYRS = MOD ( DATBGN(1), 4 )
         Lpyrs = dhlpyr(Datbgn(1))
      ELSE
         !         February in second year of season
         datlep(1) = Datbgn(1) + 1
         !y2k      LPYRS = MOD ( DATBGN(1)+1, 4 )
         Lpyrs = dhlpyr(Datbgn(1) + 1)
      END IF
      !       find Feb 28 and increment by 1 to the 29th
      CALL timdif(Datbgn, datlep, tunits, tsstep, Lpday)
      Lpday = Lpday + 1
   ELSE
      !       February is not included in season
      Lpday = 0
      !y2k    LPYRS = MOD ( DATBGN(1), 4 )
      Lpyrs = dhlpyr(Datbgn(1))
   END IF

END SUBROUTINE dhleap


! SUBROUTINE dhbegn was moved from '../UTDATE.F90'
SUBROUTINE dhbegn(Datbgn, Datend, Stmo, Edmo, Season, Seasbg, Seasnd, Ipt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Given a period of record and the beginning and ending months of
   !     the season to be analyzed, determine the start and end dates
   !     of the first season.  Assumptions:  (1) the dates input
   !     are valid, (2) the STMO and EDMO months define a season
   !     equal to or shorter than a full year, (3) full months are
   !     used, and (4) the first season will end at the end of the season.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Datbgn
   INTEGER, INTENT(IN), DIMENSION(6) :: Datend
   INTEGER, INTENT(IN) :: Stmo
   INTEGER, INTENT(IN) :: Edmo
   INTEGER, INTENT(OUT), DIMENSION(12) :: Season
   INTEGER, INTENT(OUT), DIMENSION(6) :: Seasbg
   INTEGER, INTENT(OUT), DIMENSION(6) :: Seasnd
   INTEGER, INTENT(INOUT) :: Ipt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATBGN - beginning date of time series
   !     DATEND - ending date of time series
   !     STMO   - beginning month of season
   !     EDMO   - ending month of season
   !     SEASON - available begin date and end date for first season
   !     SEASBG - start date for first season
   !     SEASND - start date for last season
   !     IPT    - pointer to position in time series for first data
   !              value in first season

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i6, tsstep, tunits

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tunits = 4
   tsstep = 1
   i6 = 6

   CALL copyi(i6, Datbgn, Season)
   Season(8) = Edmo
   Season(10) = 24
   Season(11) = 0
   Season(12) = 0
   Seasbg(2) = Stmo
   Seasbg(3) = 1
   Seasbg(4) = 0
   Seasbg(5) = 0
   Seasbg(6) = 0
   Seasnd(2) = Stmo
   Seasnd(3) = 1
   Seasnd(4) = 0
   Seasnd(5) = 0
   Seasnd(6) = 0
   IF (Stmo <= Edmo) THEN
      !       season begins and ends in same calendar year
      IF (Datbgn(2) <= Edmo) THEN
         !         start date begins before end of season
         Season(7) = Datbgn(1)
         Seasbg(1) = Datbgn(1)
      ELSE
         !         start date begins after end of season, next year
         Season(1) = Datbgn(1) + 1
         Season(2) = Stmo
         Season(7) = Datbgn(1) + 1
         Seasbg(1) = Datbgn(1) + 1
      END IF
      IF (Datend(2) >= Stmo) THEN
         !         end date ends after end of season
         Seasnd(1) = Datend(1)
      ELSE
         !         end date ends before beginning of season, previous year
         Seasnd(1) = Datend(1) - 1
      END IF
   ELSE
      !       season spans calendar years
      IF (Datbgn(2) >= Stmo) THEN
         !         start date begins before Jan 1, season ends in next year
         Season(7) = Datbgn(1) + 1
         Seasbg(1) = Datbgn(1)
      ELSE
         !         start date begins after Jan 1, season ends in same year
         Season(7) = Datbgn(1)
         Seasbg(1) = Datbgn(1) - 1
      END IF
      IF (Datend(2) <= Edmo) THEN
         !         end date is after Jan 1, last season begins in previous year
         Seasnd(1) = Datend(1) - 1
      ELSE
         !         end date is before Jan 1, last season begins in same year
         Seasnd(1) = Datend(1)
      END IF
   END IF
   Season(9) = daymon(Season(7), Season(8))

   !     where in season does data begin
   CALL timdif(Seasbg, Season, tunits, tsstep, Ipt)
   Ipt = Ipt + 1

END SUBROUTINE dhbegn


! SUBROUTINE dhincr was moved from '../UTDATE.F90'
SUBROUTINE dhincr(Seasbg, Seasnd, Datbgn, Datend, Season, More)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Increment begin and end dates to next season.  Assumes that a
   !     season is one year or shorter in length.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Seasbg
   INTEGER, INTENT(IN), DIMENSION(6) :: Seasnd
   INTEGER, INTENT(IN), DIMENSION(6) :: Datbgn
   INTEGER, INTENT(IN), DIMENSION(6) :: Datend
   INTEGER, INTENT(INOUT), DIMENSION(12) :: Season
   INTEGER, INTENT(OUT) :: More

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SEASBG - start date for first season
   !     SEASND - start date for last season
   !     DATBGN - beginning date of time series
   !     DATEND - ending date of time series
   !     SEASON - input as previous time period, incremented to next
   !     MORE   - indicator for time period
   !              -1 - new time period defined
   !               0 - already at end of time period

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Season(1) == Datbgn(1) .AND. Season(2) == Datbgn(2)) THEN
      !       first season may not have been full, make sure next is
      Season(1) = Seasbg(1)
      Season(2) = Seasbg(2)
      Season(3) = 1
   END IF

   IF (Season(1) == Seasnd(1) .AND. Season(2) == Seasnd(2)) THEN
      !       have reached end of time period, done
      More = 0
   ELSE
      !       not at end, increment dates
      More = -1
      Season(1) = Season(1) + 1
      IF (Season(1) == Seasnd(1) .AND. Season(2) == Seasnd(2)) THEN
         !         last season may not be full year
         Season(7) = Datend(1)
         Season(8) = Datend(2)
         Season(9) = Datend(3)
      ELSE
         !         increment end year
         Season(7) = Season(7) + 1
      END IF
   END IF

END SUBROUTINE dhincr


! SUBROUTINE dbndry was moved from '../UTDATE.F90'
SUBROUTINE dbndry(Fwdbak, Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Force a date to a day boundary

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fwdbak
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FWDBAK - indicator flag for action to be taken is not day boundary
   !              1 - move forward to next day
   !              2 - move back to previous day
   !     DATE   - date (year,month,day,hour,minute,second)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: len6, nval, tcode, tstep

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: date2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tcode, tstep, nval, len6/4, 1, 1, 6/

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timadd, timbak

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Fwdbak == 1 .AND. (Date(4)/=0 .OR. Date(5)/=0 .OR. Date(6)/=0)) THEN
      !       start date does not begin at 00:00:00
      Date(4) = 0
      Date(5) = 0
      Date(6) = 0
      CALL timadd(Date, tcode, tstep, nval, date2)
      CALL copyi(len6, date2, Date)
   ELSE IF (Fwdbak == 2 .AND. (Date(4)/=24 .OR. Date(5)/=0 .OR. Date(6)/=0)) THEN
      Date(4) = 24
      Date(5) = 0
      Date(6) = 0
      CALL timbak(tcode, Date)
   END IF

END SUBROUTINE dbndry


! SUBROUTINE dcalct was moved from '../UTDATE.F90'
SUBROUTINE dcalct(Ind)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     count calls to selected date routines

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ind

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IND    - index of counter to incremnt, <0:other

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(5), SAVE :: cnt

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + DUMMY ARGUEMENTS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ind > 0) THEN
      cnt(Ind) = cnt(Ind) + 1
   ELSE IF (Ind == 0) THEN
      cnt(1) = 0
      cnt(2) = 0
      cnt(3) = 0
      cnt(4) = 0
      cnt(5) = 0
   ELSE IF (Ind == -1) THEN
      WRITE(98, 99001) cnt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(20I8)
      cnt(1) = 0
      cnt(2) = 0
      cnt(3) = 0
      cnt(4) = 0
      cnt(5) = 0
   END IF

END SUBROUTINE dcalct


! SUBROUTINE sbndry was moved from '../UTDATE.F90'
SUBROUTINE sbndry(Fwdbak, Mon, Day, Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Force a date to a season boundary.  Does not consider
   !     hour, minute, or second.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fwdbak
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FWDBAK - indicator flag for action to be taken
   !              1 - move forward to start of season
   !              2 - move back to end of season
   !     MON    - month season begins (fwdbak=1) or ends (fwdbak=2)
   !     DAY    - day season begins (fwdbak=1) or ends (fwdbak=2)
   !     DATE   - date (year,month,day)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Fwdbak == 1) THEN
      !       force date to start at season boundary
      IF (Date(2) > Mon) THEN
         !         date is after start of season, advance to next year
         Date(1) = Date(1) + 1
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(2) < Mon) THEN
         !         date month is before start of season, advance to season
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(3) > Day) THEN
         !         month ok, but day after requested start, advance next year
         Date(1) = Date(1) + 1
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(3) < Day) THEN
         !         start day is before start of season, advance to season
         Date(3) = Day
      END IF
   ELSE IF (Fwdbak == 2) THEN
      !       force date to end at season boundary
      IF (Date(2) < Mon) THEN
         !         date is before end of season, fall back a year
         Date(1) = Date(1) - 1
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(2) > Mon) THEN
         !         date month is after end of season, fall back to season
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(3) < Day) THEN
         !         month ok, but day is before requested end, fall back a year
         Date(1) = Date(1) - 1
         Date(2) = Mon
         Date(3) = Day
      ELSE IF (Date(3) > Day) THEN
         !         end day is after end of season, fall back to season
         Date(3) = Day
      END IF
   END IF

END SUBROUTINE sbndry
