!include 'macros.f95'
MODULE moddatetime
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: Y_M_D = 0, M_D_Y = 1, D_M_Y = 2, NO_DATE = -693594, DATE_STR_SIZE = 12, &
         & TIME_STR_SIZE = 9
   CHARACTER(3), PARAMETER, DIMENSION(12) :: MONTHTXT = ["JAN", "FEB", "MAR", "APR", "MAY", &
         "JUN", &
         &"JUL", "AUG", "SEP", "OCT", "NOV", "DEC"]
   INTEGER, PARAMETER, DIMENSION(12, 2) :: DAYSPERMONTH = reshape([31, 28, 31, 30, 31, 30, 31, 31, &
         & 30, 31, 30, 31, 31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31], [12, 2])
   INTEGER, PARAMETER :: DATEDELTA = 693594
   REAL(KIND=REAL64), PARAMETER :: SECSPERDAY = 86400.0
   !
   ! Local variable declarations
   !
   INTEGER :: dateformat
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   datetime.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !   Author:   L. Rossman
   !
   !   real(kind=dp) functions.
   !-----------------------------------------------------------------------------
   !typedef double DateTime;

   !-----------------------------------------------------------------------------
   !  Constants
   !-----------------------------------------------------------------------------
   ! 1/1/0001
   ! ! days per month
   ! ! normal years
   ! ! leap years
   ! days since 01/01/00

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------
CONTAINS ! seconds per day
   !=============================================================================
   ! Macro to convert charcter x to upper case
   !#define UCHAR(x) (((x) >= 'a' && (x) <= 'z') ? ((x)&~32) : (x))

   SUBROUTINE divmod(N, D, Aresult, Remainder)

      !  Input:   n = numerator
      !           d = denominator
      !  Output:  result = integer part of n/d
      !           remainder = remainder of n/d
      !  Purpose: finds integer part and remainder of n/d.

      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: N
      INTEGER, INTENT(IN) :: D
      INTEGER, INTENT(INOUT) :: Aresult
      INTEGER, INTENT(INOUT) :: Remainder
      !
      ! End of declarations
      !

      IF (D == 0) THEN
         Aresult = 0
         Remainder = 0
      ELSE
         Aresult = N / D
         Remainder = N - D * Aresult
      END IF
   END SUBROUTINE divmod


   !=============================================================================

   FUNCTION isleapyear(Year)

      !  Input:   year = a year
      !  Output:  returns 1 if year is a leap year, 0 if not
      !  Purpose: determines if year is a leap year.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: isleapyear
      INTEGER, INTENT(IN) :: Year
      !
      ! End of declarations
      !
      IF ((mod(Year, 4) == 0) .AND. ((mod(Year, 100)/=0) .OR. (mod(Year, 400) == 0))) THEN
         isleapyear = 1
      ELSE
         isleapyear = 0
      END IF
   END FUNCTION isleapyear


   !=============================================================================

   FUNCTION datetime_findmonth(Month)

      !  Input:   month = month of year as character string
      !  Output:  returns: month of year as a number (1-12)
      !  Purpose: finds number (1-12) of month.

      USE macros
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_findmonth
      CHARACTER(*), INTENT(IN) :: Month
      !
      ! Local variable declarations
      !
      INTEGER :: i
      !
      ! End of declarations
      !
      DO i = 1, 12
         IF (uchar(Month(1:1)) == MONTHTXT(i)(1:1) .AND. uchar(Month(2:2)) == MONTHTXT(i)(2:2) &
               .AND. &
               & uchar(Month(3:3)) == MONTHTXT(i)(3:3)) THEN
            datetime_findmonth = i
            RETURN
         END IF
      END DO
      datetime_findmonth = 0
   END FUNCTION datetime_findmonth


   !=============================================================================

   FUNCTION datetime_encodedate(Year, Month, Day)

      !  Input:   year = a year
      !           month = a month (1 to 12)
      !           day = a day of month
      !  Output:  returns encoded value of year-month-day
      !  Purpose: encodes year-month-day to a real(kind=dpd) value.

      !
      ! Function and Dummy argument declarations
      !
      REAL :: datetime_encodedate
      INTEGER, INTENT(IN) :: Year
      INTEGER, INTENT(IN) :: Month
      INTEGER, INTENT(IN) :: Day
      !
      ! Local variable declarations
      !
      INTEGER :: i, j, mday
      !
      ! End of declarations
      !
      mday = Day
      i = isleapyear(Year)
      i = i + 1
      IF ((Year >= 1) .AND. (Year <= 9999) .AND. (Month >= 1) .AND. (Month <= 12) .AND. (mday >= 1)&
            .AND. &
            & (mday <= DAYSPERMONTH(Month, i))) THEN
         DO j = 1, Month - 2
            mday = mday + DAYSPERMONTH(j, i)
         END DO
         i = Year - 1
         datetime_encodedate = i * 365 + i / 4 - i / 100 + i / 400 + mday - DATEDELTA
      ELSE
         datetime_encodedate = -DATEDELTA
      END IF
   END FUNCTION datetime_encodedate


   !=============================================================================

   FUNCTION datetime_encodetime(Hour, Minute, Second)

      !  Input:   hour = hour of day (0-24)
      !           minute = minute of hour (0-60)
      !           second = seconds of minute (0-60)
      !  Output:  returns time encoded as fractional part of a day
      !  Purpose: encodes hour:minute:second to a real(kind=dpd) value

      !
      ! Function and Dummy argument declarations
      !
      REAL :: datetime_encodetime
      INTEGER, INTENT(IN) :: Hour
      INTEGER, INTENT(IN) :: Minute
      INTEGER, INTENT(IN) :: Second
      !
      ! Local variable declarations
      !
      INTEGER :: s
      !
      ! End of declarations
      !
      IF ((Hour >= 0) .AND. (Minute >= 0) .AND. (Second >= 0)) THEN
         s = (Hour * 3600 + Minute * 60 + Second)
         datetime_encodetime = REAL(s / SECSPERDAY, KIND=KIND(datetime_encodetime))
      ELSE
         datetime_encodetime = 0.0
      END IF
   END FUNCTION datetime_encodetime


   !=============================================================================

   SUBROUTINE datetime_decodedate(Date, Year, Month, Day)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = encoded date/time value
      !  Output:  year = 4-digit year
      !           month = month of year (1-12)
      !           day   = day of month
      !  Purpose: decodes real(kind=dpd) value to year-month-day.

      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Date
      INTEGER, INTENT(INOUT) :: Year
      INTEGER, INTENT(INOUT) :: Month
      INTEGER, INTENT(INOUT) :: Day
      !
      ! Local variable declarations
      !
      INTEGER :: d, d1, d100, d4, d400, i, k, m, t, y
      !
      ! End of declarations
      !

      d1 = 365 !365
      d4 = d1 * 4 + 1 !1461
      d100 = d4 * 25 - 1 !36524
      d400 = d100 * 4 + 1 !146097

      t = int(floor(Date)) + DATEDELTA
      IF (t <= 0) THEN
         Year = 0
         Month = 1
         Day = 1
      ELSE
         t = t - 1
         y = 1
         DO WHILE (t >= d400)
            t = t - d400
            y = y + 400
         END DO
         CALL divmod(t, d100, i, d)
         IF (i == 4) THEN
            i = i - 1
            d = d + d100
         END IF
         y = y + i * 100
         CALL divmod(d, d4, i, d)
         y = y + i * 4
         CALL divmod(d, d1, i, d)
         IF (i == 4) THEN
            i = i - 1
            d = d + d1
         END IF
         y = y + i
         k = isleapyear(y) !returns either 1 or 0
         k = k + 1 !fortran array subscript starts from 1
         m = 1
         Loop_1_1: DO WHILE (.TRUE.)
            i = DAYSPERMONTH(m, k)
            IF (d < i) EXIT Loop_1_1
            !break
            d = d - i
            m = m + 1
         END DO Loop_1_1
         Year = y
         Month = m
         Day = d + 1
      END IF
   END SUBROUTINE datetime_decodedate


   !=============================================================================

   SUBROUTINE datetime_decodetime(Time, H, M, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   time = decimal fraction of a day
      !  Output:  h = hour of day (0-24)
      !           m = minute of hour (0-60)
      !           s = second of minute (0-60)
      !  Purpose: decodes real(kind=dpd) value to hour:minute:second.

      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Time
      INTEGER, INTENT(INOUT) :: H
      INTEGER, INTENT(INOUT) :: M
      INTEGER, INTENT(INOUT) :: S
      !
      ! Local variable declarations
      !
      INTEGER :: mins, secs
      !
      ! End of declarations
      !
      secs = int(floor((Time - floor(Time)) * SECSPERDAY + 0.5))
      CALL divmod(secs, 60, mins, S)
      CALL divmod(mins, 60, H, M)
   END SUBROUTINE datetime_decodetime


   !=============================================================================

   SUBROUTINE datetime_datetostr(Date, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = encoded date/time value
      !  Output:  s = formatted date string
      !  Purpose: represents real(kind=dpd) date value as a formatted string.

      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Date
      CHARACTER(*), INTENT(INOUT) :: S
      !
      ! Local variable declarations
      !
      INTEGER :: d, m, y
      CHARACTER(DATE_STR_SIZE) :: datestr
      CHARACTER(2) :: strday
      CHARACTER(3) :: strmonth
      CHARACTER(4) :: stryear
      !
      ! End of declarations
      !
      CALL datetime_decodedate(Date, y, m, d)
      WRITE(stryear, "(i4)") y

      IF (d < 10) THEN
         WRITE(strday, 99001) d
         99001 FORMAT("0", (i1))
      ELSE
         WRITE(strday, "(i2)") d
      END IF
      strmonth = MONTHTXT(m)
      SELECT CASE (DAteformat)
      CASE (Y_M_D)
         !sprintf(dateStr, "%4d-%3s-%02d", y, MonthTxt(m-1), d)
         datestr = stryear // "-" // strmonth // "-" // strday
         !break
      CASE (M_D_Y)
         !sprintf(dateStr, "%3s-%02d-%4d", MonthTxt(m-1), d, y)
         datestr = strmonth // "-" // strday // "-" // stryear
         !break
      CASE DEFAULT
         !sprintf(dateStr, "%02d-%3s-%4d", d, MonthTxt(m-1), y)
         datestr = strday // "-" // strmonth // "-" // stryear
      END SELECT
      S = datestr
   END SUBROUTINE datetime_datetostr


   !=============================================================================

   SUBROUTINE datetime_timetostr(Time, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   time = decimal fraction of a day
      !  Output:  s = time in hr:min:sec format
      !  Purpose: represents real(kind=dpd) time value as a formatted string.

      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Time
      CHARACTER(*), INTENT(INOUT) :: S
      !
      ! Local variable declarations
      !
      INTEGER :: hr, min, sec
      CHARACTER(2) :: strhr, strmin, strsec
      CHARACTER(TIME_STR_SIZE) :: timestr
      !
      ! End of declarations
      !

      CALL datetime_decodetime(Time, hr, min, sec)
      IF (hr < 10) THEN
         WRITE(strhr, 99001) hr
      ELSE
         WRITE(strhr, "(i2)") hr
      END IF

      IF (min < 10) THEN
         WRITE(strmin, 99001) min
      ELSE
         WRITE(strmin, "(i2)") min
      END IF

      IF (sec < 10) THEN
         WRITE(strsec, 99001) sec
      ELSE
         WRITE(strsec, "(i2)") sec
      END IF

      !    sprintf(timeStr, "%02d:%02d:%02d", hr, min, sec)
      !    strcpy(s, timeStr)
      !
      timestr = strhr // ":" // strmin // ":" // strsec
      S = timestr
      99001 FORMAT("0", (i1))
   END SUBROUTINE datetime_timetostr


   !=============================================================================

   FUNCTION datetime_strtodate(S, D)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   s = date as string
      !  Output:  d = encoded date
      !           returns 1 if conversion successful, 0 if not
      !  Purpose: converts string date s to real(kind=dpd) value.
      !
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_strtodate
      CHARACTER(*), INTENT(IN) :: S
      REAL(KIND=REAL64), INTENT(INOUT) :: D
      !
      ! Local variable declarations
      !
      INTEGER :: day, mon, stat, yr
      CHARACTER(4) :: month
      CHARACTER(1) :: sep1, sep2
      !
      ! End of declarations
      !

      yr = 0
      mon = 0
      day = 0
      D = -DATEDELTA
      IF (scan(S, "-") > 0 .OR. scan(S, "/") > 0) THEN
         SELECT CASE (DAteformat)
         CASE (Y_M_D)
            !n = sscanf(s, "%d%c%d%c%d", &yr, &sep1, &mon, &sep2, &day)
            READ(S, FMT=99001, IOSTAT=stat) yr, sep1, mon, sep2, day
            99001 FORMAT(i4, a1, i2, a1, i2)
            !1999[-/]07[-/]02
            IF (stat/=0) THEN
               mon = 0
               !n = sscanf(s, "%d%c%3s%c%d", &yr, &sep1, month, &sep2, &day)
               READ(S, FMT=99002, IOSTAT=stat) yr, sep1, month, sep2, day
               99002 FORMAT(i4, a1, a3, a1, i2)
               !1999[-/]JUL[-/]02
               IF (stat/=0) THEN
                  datetime_strtodate = 0 !means failure or false
                  RETURN
               END IF
            END IF
            !break

         CASE (D_M_Y)
            !n = sscanf(s, "%d%c%d%c%d", &day, &sep1, &mon, &sep2, &yr)
            READ(S, FMT=99003, IOSTAT=stat) day, sep1, mon, sep2, yr
            IF (stat/=0) THEN
               mon = 0
               !n = sscanf(s, "%d%c%3s%c%d", &day, &sep1, month, &sep2, &yr)
               READ(S, FMT=99004, IOSTAT=stat) day, sep1, month, sep2, yr
               99004 FORMAT(i2, a1, a3, a1, i4)
               !02[-/]JUL[-/]1999
               IF (stat/=0) THEN
                  datetime_strtodate = 0 !means failure or false
                  RETURN
               END IF
            END IF
            !break

         CASE DEFAULT ! M_D_Y
            !n = sscanf(s, "%d%c%d%c%d", &mon, &sep1, &day, &sep2, &yr)
            READ(S, FMT=99003, IOSTAT=stat) mon, sep1, day, sep2, yr
            !07[-/]02[-/]1999

            IF (stat/=0) THEN
               mon = 0
               !n = sscanf(s, "%3s%c%d%c%d", month, &sep1, &day, &sep2, &yr)
               READ(S, FMT=99005, IOSTAT=stat) month, sep1, day, sep2, yr
               99005 FORMAT(a3, a1, i2, a1, i4)
               !JUL[-/]02[-/]1999
               IF (stat/=0) THEN
                  datetime_strtodate = 0 !means failure or false
                  RETURN
               END IF
            END IF
         END SELECT
         IF (mon == 0) mon = datetime_findmonth(month)
         D = datetime_encodedate(yr, mon, day)
      END IF
      IF (D == -DATEDELTA) THEN
         datetime_strtodate = 0
      ELSE
         datetime_strtodate = 1
      END IF
      99003 FORMAT(i2, a1, i2, a1, i4) !02[-/]07[-/]1999
   END FUNCTION datetime_strtodate


   !=============================================================================

   FUNCTION datetime_strtotime(S, T)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   s = time as string
      !  Output:  t = encoded time,
      !           returns 1 if conversion successful, 0 if not
      !  Purpose: converts a string time to a real(kind=dpd) value.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_strtotime
      CHARACTER(*), INTENT(IN) :: S
      REAL(KIND=REAL64), INTENT(INOUT) :: T
      !
      ! Local variable declarations
      !
      INTEGER :: hr, min, sec, stat
      !
      ! End of declarations
      !

      min = 0
      sec = 0

      T = 0.0
      !n = sscanf(s, "%d:%d:%d", &hr, &min, &sec)
      READ(S, FMT=99001, IOSTAT=stat) hr, min, sec
      99001 FORMAT(i2, a1, i2, a1, i2)
      !01:01:01
      !if ( n == 0 ) return 0
      IF (stat/=0) THEN
         datetime_strtotime = 0
         RETURN
      END IF
      T = datetime_encodetime(hr, min, sec)
      IF ((hr >= 0) .AND. (min >= 0) .AND. (sec >= 0)) THEN
         datetime_strtotime = 1
      ELSE
         datetime_strtotime = 0
      END IF
   END FUNCTION datetime_strtotime


   !=============================================================================

   SUBROUTINE datetime_setdateformat(Fmt)

      !  Input:   fmt = date format code
      !  Output:  none
      !  Purpose: sets date format

      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Fmt
      !
      ! End of declarations
      !
      IF (Fmt >= Y_M_D .AND. Fmt <= M_D_Y) DAteformat = Fmt
   END SUBROUTINE datetime_setdateformat


   !=============================================================================

   FUNCTION datetime_addseconds(Date1, Seconds)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date1 = an encoded date/time value
      !           seconds = number of seconds to add to date1
      !  Output:  returns updated value of date1
      !  Purpose: adds a given number of seconds to a date/time.

      !
      ! Function and Dummy argument declarations
      !
      REAL :: datetime_addseconds
      REAL(KIND=REAL64), INTENT(IN) :: Date1
      REAL(KIND=REAL64), INTENT(IN) :: Seconds
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: d
      INTEGER :: h, m, s
      !
      ! End of declarations
      !
      d = floor(Date1)
      CALL datetime_decodetime(Date1, h, m, s)
      datetime_addseconds = REAL(d + (3600.0 * h + 60.0 * m + s + Seconds) / SECSPERDAY, KIND=KIND(&
            datetime_addseconds))
   END FUNCTION datetime_addseconds


   !=============================================================================

   FUNCTION datetime_adddays(Date1, Date2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date1 = an encoded date/time value
      !           date2 = decimal days to be added to date1
      !  Output:  returns date1 + date2
      !  Purpose: adds a given number of decimal days to a date/time.

      !
      ! Function and Dummy argument declarations
      !
      REAL :: datetime_adddays
      REAL(KIND=REAL64), INTENT(IN) :: Date1
      REAL(KIND=REAL64), INTENT(IN) :: Date2
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: d1, d2
      INTEGER :: h1, h2, m1, m2, s1, s2
      !
      ! End of declarations
      !

      d1 = floor(Date1)
      d2 = floor(Date2)

      CALL datetime_decodetime(Date1, h1, m1, s1)
      CALL datetime_decodetime(Date2, h2, m2, s2)
      datetime_adddays = REAL(d1 + d2 + datetime_encodetime(h1 + h2, m1 + m2, s1 + s2), KIND=KIND(&
            datetime_adddays))
   END FUNCTION datetime_adddays


   !=============================================================================

   FUNCTION datetime_timediff(Date1, Date2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT32, &
            REAL64

      !  Input:   date1 = an encoded date/time value
      !           date2 = an encoded date/time value
      !  Output:  returns date1 - date2 in seconds
      !  Purpose: finds number of seconds between two dates.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_timediff
      REAL(KIND=REAL64), INTENT(IN) :: Date1
      REAL(KIND=REAL64), INTENT(IN) :: Date2
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: d1, d2
      INTEGER :: h, m, s
      INTEGER(KIND=INT32) :: s1, s2, secs
      !
      ! End of declarations
      !
      d1 = floor(Date1)
      d2 = floor(Date2)

      CALL datetime_decodetime(Date1, h, m, s)
      s1 = 3600 * h + 60 * m + s
      CALL datetime_decodetime(Date2, h, m, s)
      s2 = 3600 * h + 60 * m + s
      secs = int(floor((d1 - d2) * SECSPERDAY + 0.5))
      secs = secs + (s1 - s2)
      datetime_timediff = secs
   END FUNCTION datetime_timediff


   !=============================================================================

   FUNCTION datetime_monthofyear(Date)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = an encoded date/time value
      !  Output:  returns index of month of year (1..12)
      !  Purpose: finds month of year (Jan = 1 ...) for a given date.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_monthofyear
      REAL(KIND=REAL64), INTENT(IN) :: Date
      !
      ! Local variable declarations
      !
      INTEGER :: day, month, year
      !
      ! End of declarations
      !
      CALL datetime_decodedate(Date, year, month, day)
      datetime_monthofyear = month
   END FUNCTION datetime_monthofyear


   !=============================================================================

   FUNCTION datetime_dayofyear(Date)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = an encoded date/time value
      !  Output:  returns day of year (1..365)
      !  Purpose: finds day of year (Jan 1 = 1) for a given date.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_dayofyear
      REAL(KIND=REAL64), INTENT(IN) :: Date
      !
      ! Local variable declarations
      !
      INTEGER :: day, month, year
      REAL(KIND=REAL64) :: startofyear
      !
      ! End of declarations
      !
      CALL datetime_decodedate(Date, year, month, day)
      startofyear = datetime_encodedate(year, 1, 1)
      datetime_dayofyear = int(floor(Date - startofyear)) + 1
   END FUNCTION datetime_dayofyear


   !=============================================================================

   FUNCTION datetime_dayofweek(Date)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = an encoded date/time value
      !  Output:  returns index of day of week (1..7)
      !  Purpose: finds day of week (Sun = 1, ... Sat = 7) for a given date.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_dayofweek
      REAL(KIND=REAL64), INTENT(IN) :: Date
      !
      ! Local variable declarations
      !
      INTEGER :: t
      !
      ! End of declarations
      !
      t = int(floor(Date)) + DATEDELTA
      datetime_dayofweek = mod(t, 7) + 1
   END FUNCTION datetime_dayofweek


   !=============================================================================

   FUNCTION datetime_hourofday(Date)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      !  Input:   date = an encoded date/time value
      !  Output:  returns hour of day (0..23)
      !  Purpose: finds hour of day (0 = 12 AM, ..., 23 = 11 PM) for a given date.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_hourofday
      REAL(KIND=REAL64), INTENT(IN) :: Date
      !
      ! Local variable declarations
      !
      INTEGER :: hour, min, sec
      !
      ! End of declarations
      !
      CALL datetime_decodetime(Date, hour, min, sec)
      datetime_hourofday = hour
   END FUNCTION datetime_hourofday


   !=============================================================================

   FUNCTION datetime_dayspermonth(Year, Month)

      !  Input:   year = year in which month falls
      !           month = month of year (1..12)
      !  Output:  returns number of days in the month
      !  Purpose: finds number of days in a given month of a specified year.

      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: datetime_dayspermonth
      INTEGER, INTENT(IN) :: Year
      INTEGER, INTENT(IN) :: Month
      !
      ! Local variable declarations
      !
      INTEGER :: i
      !
      ! End of declarations
      !
      IF (Month < 1 .OR. Month > 12) THEN
         datetime_dayspermonth = 0
      ELSE
         i = isleapyear(Year)
         i = i + 1
         datetime_dayspermonth = DAYSPERMONTH(Month, i)
      END IF
   END FUNCTION datetime_dayspermonth


   !=============================================================================
   !this is to replace the getDateTime routine in the swmm5f.f95
   !aStartDateTime is the StartDateTime global
   !  Input:   elapsedSec = elapsed seconds
   !  Output:  returns date/time value
   !  Purpose: finds calendar date/time value for elapsed milliseconds of
   !           simulation time.

   FUNCTION getdatetime(Astartdatetime, Elapsedsec)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getdatetime
      REAL(KIND=REAL64), INTENT(IN) :: Astartdatetime
      REAL(KIND=REAL64), INTENT(IN) :: Elapsedsec
      !
      ! End of declarations
      !
      getdatetime = datetime_addseconds(Astartdatetime, Elapsedsec / 1000.0)
   END FUNCTION getdatetime

END MODULE moddatetime
