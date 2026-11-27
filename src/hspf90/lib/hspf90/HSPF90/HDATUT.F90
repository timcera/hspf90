SUBROUTINE addtim(Dmin, Nday, Pivl, Pyrend, Datim, Pivlno, Ndays, Nxtmon, Hrfg, Dayfg, Edayfg, &
      & Emonfg, Epyrfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Add a specified interval (day/hour/min) to a given date/time to
   !     obtain a new date/time.  Also, set time-related flags which
   !     application modules need.  Dates and times are in internal format.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dmin
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   INTEGER, INTENT(IN) :: Pivl
   INTEGER, INTENT(IN) :: Pyrend
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Pivlno
   INTEGER, INTENT(OUT) :: Ndays
   INTEGER, INTENT(OUT) :: Nxtmon
   INTEGER, INTENT(OUT) :: Hrfg
   INTEGER, INTENT(OUT) :: Dayfg
   INTEGER, INTENT(OUT) :: Edayfg
   INTEGER, INTENT(OUT) :: Emonfg
   INTEGER, INTENT(OUT) :: Epyrfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DMIN   - ???
   !     NDAY   - ???
   !     PIVL   - ???
   !     PYREND - ???
   !     DATIM  - date and time of day
   !     PIVLNO - ???
   !     NDAYS  - no. of days in this month
   !     NXTMON - next calendar month
   !     HRFG   - ???
   !     DAYFG  - flag for first day or day change
   !     EDAYFG - ???
   !     EMONFG - ???
   !     EPYRFG - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, hr, min, mon, tday, thrs, tmins, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Hrfg = 0
   Dayfg = 0
   Edayfg = 0
   Emonfg = 0
   Epyrfg = 0
   yr = Datim(1)
   mon = Datim(2)
   day = Datim(3)
   hr = Datim(4)
   min = Datim(5)

   IF (Pivlno == Pivl) Pivlno = 0

   Pivlno = Pivlno + 1
   tmins = min + Dmin
   thrs = (tmins - 1) / 60
   min = tmins - thrs * 60

   IF (thrs > 0) THEN
      !       hour has changed
      Hrfg = 1
      thrs = thrs + hr
      tday = (thrs - 1) / 24
      hr = thrs - tday * 24

      IF (tday > 0) THEN
         !         day has changed
         Dayfg = 1
         tday = tday + day
         Ndays = daymnh(yr, mon, Nday)

         IF (tday > Ndays) THEN
            Loop_1_1: DO
               !           month has changed
               !           dountil tday<= ndays
               tday = tday - Ndays
               IF (mon == 12) THEN
                  yr = yr + 1
                  mon = 1
               ELSE
                  mon = mon + 1
               END IF
               Ndays = daymnh(yr, mon, Nday)
               !           end dountil
               IF (tday <= Ndays) THEN

                  IF (mon == 12) THEN
                     Nxtmon = 1
                  ELSE
                     Nxtmon = mon + 1
                  END IF
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1

         END IF
         day = tday
      END IF

   END IF

   !     set printout flags
   IF (min == 60 .AND. hr == 24) THEN
      !       last interval of the day
      Edayfg = 1

      IF (day == Ndays) THEN
         !         last interval of the month
         Emonfg = 1
         !           last interval in printout year
         IF (mon == Pyrend) Epyrfg = 1

      END IF

   END IF

   Datim(1) = yr
   Datim(2) = mon
   Datim(3) = day
   Datim(4) = hr
   Datim(5) = min

END SUBROUTINE addtim


!     1.2.10

FUNCTION daymnh(Yr, Mon, Ndamon)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the no. of days in a given year and month, allowing for the
   !     case of a leap year.  NDAMON(*) contains the no. of days in each
   !     month of the calendar year.  The value for February is not used.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - ???
   !     MON    - calendar month
   !     NDAMON - no. of days in each month of calendar year

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i100, i4, i400

   !  + + + FUNCTIONS + + +
   INTEGER :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   i100 = 100
   i400 = 400

   IF (Mon/=2) THEN
      !       no problem
      daymnh = Ndamon(Mon)
      !       check whether this is a leap year
   ELSE IF (mod(Yr, i100) == 0) THEN
      !         on a century boundary
      IF (mod(Yr, i400) == 0) THEN
         !           on a 400 year boundary
         daymnh = 29
      ELSE
         daymnh = 28
      END IF
   ELSE IF (mod(Yr, i4) == 0) THEN
      !           leap year
      daymnh = 29
   ELSE
      daymnh = 28
   END IF

END FUNCTION daymnh


!     1.2.22

SUBROUTINE diftim(Sdatim, Edatim, Ndamon, Difmin)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the difference, in minutes, between an ending and a starting
   !     date/time (both given in internal format)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(INOUT) :: Difmin

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     NDAMON - no. of days in each month of calendar year
   !     DIFMIN - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: ddatim
   INTEGER :: eyr, eyroff, syr, syroff, yr, yroff

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL yrmins

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   syr = Sdatim(1)
   eyr = Edatim(1)

   IF (syr > eyr) THEN
      !     dummy value
      Difmin = -9999
   ELSE
      !       find the offset of the starting date/time from the start of
      !       it's year
      CALL yrmins(Sdatim, Ndamon, syroff)
      !       find the offset of the ending date/time from the start of its
      !       year
      CALL yrmins(Edatim, Ndamon, eyroff)
      Difmin = eyroff - syroff

      !       add in the length of any intervening years
      yr = syr
      !       whiledo yr< eyr
      DO WHILE (yr < eyr)
         !         ddatim is the end of year yr
         ddatim(1) = yr
         ddatim(2) = 12
         ddatim(3) = 31
         ddatim(4) = 24
         ddatim(5) = 60

         CALL yrmins(ddatim, Ndamon, yroff)
         Difmin = Difmin + yroff
         yr = yr + 1
      END DO
   END IF

END SUBROUTINE diftim


!     1.2.21

FUNCTION dypmon(Year, Mon)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Return days per month

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Year
   INTEGER, INTENT(IN) :: Mon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YEAR   - ???
   !     MON    - calendar month

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flag
   INTEGER, DIMENSION(12) :: nd

   !  + + + FUNCTIONS + + +
   INTEGER :: dypmon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL lpyear

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nd(1) = 31
   nd(2) = 28
   nd(3) = 31
   nd(4) = 30
   nd(5) = 31
   nd(6) = 30
   nd(7) = 31
   nd(8) = 31
   nd(9) = 30
   nd(10) = 31
   nd(11) = 30
   nd(12) = 31

   CALL lpyear(Year, flag)
   IF (flag == 1) nd(2) = 29

   dypmon = nd(Mon)

END FUNCTION dypmon


!     3.01.3

SUBROUTINE endate(Ndamon, Messu, Msgfl, Ecount, Edatim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check that a supplied ending date/time is valid and convert it to
   !     internal form

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDAMON - no. of days in each month of calendar year
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     ECOUNT - count(s) of specific errors
   !     EDATIM - ending date/time

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, errfg, hr, min, mon, ndays, sclu, sgrp, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hdatin, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 204
   yr = Edatim(1)
   mon = Edatim(2)
   day = Edatim(3)
   hr = Edatim(4)
   min = Edatim(5)

   !     if mon, day, or hr are zero, assume user left the field blank -
   !     substitute default values
   IF (mon == 0) mon = 12

   !     validate the "supplied" date/time
   errfg = 0
   IF (yr < 1) THEN
      errfg = 1
      yr = 1
   ELSE IF (yr > 32767) THEN
      errfg = 1
      yr = 32767
   END IF

   IF (mon < 1) THEN
      errfg = 1
      mon = 1
   ELSE IF (mon > 12) THEN
      errfg = 12
      mon = 12
   END IF

   !     find out how many days there are in this month
   ndays = daymnh(yr, mon, Ndamon)
   IF (day == 0) day = ndays
   IF (hr == 0 .AND. min == 0) hr = 24

   IF (day < 1) THEN
      errfg = 1
      day = 1
   ELSE IF (day > ndays) THEN
      errfg = 1
      day = ndays
   END IF

   IF (hr < 0) THEN
      errfg = 1
      hr = 0
   ELSE IF (hr > 24) THEN
      errfg = 1
      hr = 24
   END IF

   IF (min < 0) THEN
      errfg = 1
      min = 0
   ELSE IF (min > 59) THEN
      errfg = 1
      min = 59
   END IF

   IF (errfg == 1) THEN
      !       error - supplied ending date/time is invalid
      CALL omsti(Edatim(1))
      CALL omsti(Edatim(2))
      CALL omsti(Edatim(3))
      CALL omsti(Edatim(4))
      CALL omsti(Edatim(5))
      sgrp = 2
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   !     convert to internal representation
   CALL hdatin(yr, mon, day, hr, min)

   Edatim(1) = yr
   Edatim(2) = mon
   Edatim(3) = day
   Edatim(4) = hr
   Edatim(5) = min

END SUBROUTINE endate


SUBROUTINE hdatin(Yr, Mon, Day, Hr, Min)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     convert date to hspf internal format

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Yr
   INTEGER, INTENT(INOUT) :: Mon
   INTEGER, INTENT(INOUT) :: Day
   INTEGER, INTENT(INOUT) :: Hr
   INTEGER, INTENT(INOUT) :: Min

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ndays, premon

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Hr = Hr + 1

   IF (Min == 0) THEN
      !       on an hour boundary
      Min = 60
      Hr = Hr - 1

      IF (Hr == 0) THEN
         !         on a day boundary
         Hr = 24
         Day = Day - 1

         IF (Day == 0) THEN
            !           on a month boundary
            IF (Mon > 1) THEN
               premon = Mon - 1
            ELSE
               premon = 12
            END IF

            !           find no. of days in "previous" month
            ndays = daymon(Yr, premon)
            Day = ndays
            Mon = premon

            !             on a year boundary
            IF (Mon == 12) Yr = Yr - 1
         END IF
      END IF
   END IF

END SUBROUTINE hdatin


!     1.2.15

SUBROUTINE exdate(Idatim, Exdat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a date/time from internal to standard external format.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Idatim
   INTEGER, INTENT(OUT), DIMENSION(5) :: Exdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IDATIM - internal year/mon/day/hr/min
   !     EXDAT  -  external date format

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 5
      Exdat(i) = Idatim(i)
   END DO

   IF (Idatim(5) == 60) THEN
      Exdat(5) = 0
   ELSE
      Exdat(4) = Idatim(4) - 1
   END IF

END SUBROUTINE exdate


!     4.1.07

SUBROUTINE fdatim(Time, Year, Tyrend, Datim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find date/time from time

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Time
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(IN) :: Tyrend
   INTEGER, INTENT(OUT), DIMENSION(5) :: Datim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TIME   - ???
   !     YEAR   - ???
   !     TYREND - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dlim, dy, dyofyr, hr, inc, min, minpdy, mn, mnofdy, toff, yr, yrlen
   INTEGER, DIMENSION(12) :: dmon

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL lpyear

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   minpdy = 1440
   !     set values dependent on year length
   CALL lpyear(Year, inc)
   yrlen = 525600
   IF (inc == 1) yrlen = yrlen + 1440

   !     compute minute of year
   toff = Time - (Tyrend - yrlen)

   !     compute day of year and minute of day
   dyofyr = (toff + 1439) / 1440
   mnofdy = toff - minpdy * (dyofyr - 1)

   !     compute month of year and day of month
   dmon(1) = 31
   dmon(2) = 28 + inc
   dmon(3) = 31
   dmon(4) = 30
   dmon(5) = 31
   dmon(6) = 30
   dmon(7) = 31
   dmon(8) = 31
   dmon(9) = 30
   dmon(10) = 31
   dmon(11) = 30
   dmon(12) = 31

   mn = 1
   dlim = dmon(mn)
   dy = dyofyr
   DO WHILE (dyofyr > dlim)
      dy = dyofyr - dlim
      mn = mn + 1
      dlim = dlim + dmon(mn)
   END DO
   !     mn gives month of year, dy gives day of month

   !     compute hour of day and minute of hour - internal form
   yr = Year
   IF (mnofdy/=0) THEN
      hr = (mnofdy + 59) / 60
      min = mnofdy - 60 * (hr - 1)
   ELSE
      dy = dy - 1
      hr = 24
      min = 60
      IF (dy == 0) THEN
         mn = mn - 1
         IF (mn == 0) THEN
            mn = 12
            yr = yr - 1
         END IF
         IF (mn/=2) THEN
            dy = dmon(mn)
         ELSE
            dy = 28 + inc
         END IF
      END IF
   END IF

   Datim(1) = yr
   Datim(2) = mn
   Datim(3) = dy
   Datim(4) = hr
   Datim(5) = min

END SUBROUTINE fdatim


!     3.5.8.1.1

SUBROUTINE firint(Dt, Start, Strint)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute the date/time,strint, of the interval of length dt
   !     which starts at or immediately before the date/time in starts.
   !     1 <= dt <= 1440

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dt
   INTEGER, INTENT(IN), DIMENSION(5) :: Start
   INTEGER, INTENT(OUT), DIMENSION(5) :: Strint

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DT     - ???
   !     START  - ???
   !     STRINT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, dday, hr, min, mon, ndmon, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: dypmon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   yr = Start(1)
   mon = Start(2)
   day = Start(3)

   !     compute minute of the day
   min = (Start(4) - 1) * 60 + Start(5)

   !     discard fractional part of dt
   min = ((min + Dt) / Dt) * Dt

   !     convert to normal form
   dday = min / 1440
   min = min - dday * 1440
   IF (min == 0) THEN
      min = 1440
      dday = dday - 1
   END IF
   hr = min / 60
   min = min - hr * 60
   IF (min/=0) THEN
      hr = hr + 1
   ELSE
      min = 60
   END IF

   day = day + dday
   ndmon = dypmon(yr, mon)
   IF (day > ndmon) THEN
      day = day - ndmon
      mon = mon + 1
      IF (mon > 12) THEN
         mon = 1
         yr = yr + 1
      END IF
   END IF

   Strint(1) = yr
   Strint(2) = mon
   Strint(3) = day
   Strint(4) = hr
   Strint(5) = min

END SUBROUTINE firint


!     1.2.18

SUBROUTINE lpyear(Year, Lpyrfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Returns a leap year flag, lpyrfg, that is on if the year is a
   !     leap year.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(OUT) :: Lpyrfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YEAR   - ???
   !     LPYRFG - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i100, i4, i400

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   i100 = 100
   i400 = 400

   IF (mod(Year, i100) == 0) THEN
      !       on a century boundary
      IF (mod(Year, i400) == 0) THEN
         !         on a 400 year boundary
         Lpyrfg = 1
      ELSE
         Lpyrfg = 0
      END IF
   ELSE IF (mod(Year, i4) == 0) THEN
      !         leap year
      Lpyrfg = 1
   ELSE
      Lpyrfg = 0
   END IF

END SUBROUTINE lpyear


!     3.01.2

SUBROUTINE stdate(Ndamon, Messu, Msgfl, Ecount, Sdatim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check that a supplied starting date/time is valid and convert it
   !     to internal form.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDAMON - no. of days in each month of calendar year
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     ECOUNT - count(s) of specific errors
   !     SDATIM - starting date/time

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, errfg, hr, min, mon, ndays, sclu, sgrp, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hdatin, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 204
   yr = Sdatim(1)
   mon = Sdatim(2)
   day = Sdatim(3)
   hr = Sdatim(4)
   min = Sdatim(5)

   !     if mon and/or day are zero, assume user left field blank -
   !     supply the value 1
   IF (mon == 0) mon = 1
   IF (day == 0) day = 1

   !     validate the "supplied" date/time
   errfg = 0
   IF (yr < 1) THEN
      errfg = 1
      yr = 1
   ELSE IF (yr > 32767) THEN
      errfg = 1
      yr = 32767
   END IF

   IF (mon < 1) THEN
      errfg = 1
      mon = 1
   ELSE IF (mon > 12) THEN
      errfg = 1
      mon = 12
   END IF

   !     find no. of days in this month
   ndays = daymnh(yr, mon, Ndamon)
   IF (day < 1) THEN
      errfg = 1
      day = 1
   ELSE IF (day > ndays) THEN
      errfg = 1
      day = ndays
   END IF

   IF (hr < 0) THEN
      errfg = 1
      hr = 0
   ELSE IF (hr > 23) THEN
      errfg = 1
      hr = 23
   END IF

   IF (min < 0) THEN
      errfg = 1
      min = 0
   ELSE IF (min > 59) THEN
      errfg = 1
      min = 59
   END IF

   IF (errfg == 1) THEN
      !       error - supplied starting date/time is invalid
      CALL omsti(Sdatim(1))
      CALL omsti(Sdatim(2))
      CALL omsti(Sdatim(3))
      CALL omsti(Sdatim(4))
      CALL omsti(Sdatim(5))
      sgrp = 1
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   !     convert to internal representation
   CALL hdatin(yr, mon, day, hr, min)

   Sdatim(1) = yr
   Sdatim(2) = mon
   Sdatim(3) = day
   Sdatim(4) = hr
   Sdatim(5) = min

END SUBROUTINE stdate


!     1.2.19

SUBROUTINE tdif(Byri, Yri, Mni, Dyi, Diff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute difference in minutes from the start of
   !     the base year, byr, until the start of the day dy
   !     in month mn and year yr.  use julian date formula
   !     given by almanac for computers for the year 1978,
   !     nautical almanac office, united states naval ob-
   !     servatory, washington, d.c. 20390

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Byri
   INTEGER, INTENT(IN) :: Yri
   INTEGER, INTENT(IN) :: Mni
   INTEGER, INTENT(IN) :: Dyi
   INTEGER, INTENT(OUT) :: Diff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BYRI   - base year
   !     YRI    - year
   !     MNI    - month
   !     DYI    - day
   !     DIFF   - difference in minutes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: mjd, mjdb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Byri > 1900 .AND. Yri > 1900) THEN
      Diff = 1440 * (367 * (Yri - Byri) + Dyi - 1 - (7 * (Yri + &
            (Mni + 9) / 12)) / 4 + 275 * Mni / 9 + 7 * Byri / 4 - 30)
   ELSE
      !       more complex case - 1900 was not a leap year
      mjdb = 367 * Byri - 7 * Byri / 4 + 1
      IF (Byri <= 1900) mjdb = mjdb + 1

      mjd = 367 * Yri - 7 * (Yri + (Mni + 9) / 12) / 4 + 275 * Mni / 9 + Dyi
      IF (100 * Yri + Mni <= 190002) mjd = mjd + 1

      Diff = 1440 * (mjd - mjdb)
   END IF

END SUBROUTINE tdif


SUBROUTINE timhtw(Messu, Msgfl, Datim)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert hspf internal time to wdms time

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Datim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dumcnt, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 204
   Datim(6) = 0

   IF (Datim(5) == 60) THEN
      !       hour boundary
      Datim(5) = 0

   ELSE
      !       not on an hour boundary
      Datim(4) = Datim(4) - 1
      IF (Datim(4) < 0) THEN
         CALL omsti(Datim(1))
         CALL omsti(Datim(2))
         CALL omsti(Datim(3))
         CALL omsti(Datim(4))
         CALL omsti(Datim(5))
         sgrp = 3
         dumcnt = 0
         CALL omsg(Messu, Msgfl, sclu, sgrp, dumcnt)
      END IF
   END IF

END SUBROUTINE timhtw


!     3.01.1

SUBROUTINE yrmins(Datim, Ndamon, Yroff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the offset (in mins) of a given date/time from the start of
   !     that year

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(INOUT) :: Yroff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATIM  - date and time of day
   !     NDAMON - no. of days in each month of calendar year
   !     YROFF  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day, day1, hr, m, min, mon, ndays, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   yr = Datim(1)
   mon = Datim(2)
   day = Datim(3)
   hr = Datim(4)
   min = Datim(5)

   Yroff = 0
   m = 1
   !     whiledo m< mon
   DO WHILE (m < mon)
      ndays = daymnh(yr, m, Ndamon)
      Yroff = Yroff + 1440 * ndays
      m = m + 1
   END DO

   day1 = day - 1
   Yroff = Yroff + (day1) * 1440 + (hr - 1) * 60 + min

END SUBROUTINE yrmins


!     3.5.8.03

SUBROUTINE yroff(Datim, Toff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute offset in minutes from start of calendar year
   !     given by datim(1) to the date/time given by datim

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Toff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATIM  - date and time of day
   !     TOFF   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL tdif(Datim(1), Datim(1), Datim(2), Datim(3), Toff)

   !     add in the hour/minute information
   Toff = Toff + (Datim(4) - 1) * 60 + Datim(5)

END SUBROUTINE yroff


SUBROUTINE tdifx(Byri, Datei, Diff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute difference in minutes from the start of
   !     the base year until the start of the given date

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Byri
   INTEGER, INTENT(IN), DIMENSION(5) :: Datei
   INTEGER, INTENT(INOUT) :: Diff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BYRI   - base year
   !     DATEI  - date to calc difference from
   !     DIFF   - difference in minutes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calc whole day difference
   CALL tdif(Byri, Datei(1), Datei(2), Datei(3), Diff)
   !     add hours and minutes difference
   Diff = Diff + Datei(4) * 60 + Datei(5)

END SUBROUTINE tdifx


SUBROUTINE mjdate(Exdat, Jtime, Dyfrac)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert external format integer date to modified julian date and
   !     fraction of the day.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Exdat
   REAL(KIND=REAL64), INTENT(OUT) :: Jtime
   REAL(KIND=REAL64), INTENT(INOUT) :: Dyfrac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXDAT  - external date format
   !     JTIME  - modified julian date and time of day
   !     DYFRAC - fraction of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: a, b, i, m, mjd, y
   INTEGER, DIMENSION(6) :: xdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timcvt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 5
   CALL copyi(i, Exdat, xdat)
   xdat(6) = 0
   !     convert to midnight convention of 00:00
   CALL timcvt(xdat)

   IF (xdat(2) > 2) THEN
      !       use actual values for March-December
      y = xdat(1)
      m = xdat(2)
   ELSE
      !       use artificial values for Jan-Feb
      y = xdat(1) - 1
      m = xdat(2) + 12
   END IF

   !     set up other values
   a = y / 100
   b = 2 - a + a / 4

   !     compute julian date
   mjd = (36525 * y) / 100 + int(30.6001 * (m + 1)) + xdat(3) + b - 679006

   !     convert to double precision
   Dyfrac = dble(xdat(4)) / 24.0D0 + dble(xdat(5)) / 1440.0D0
   Jtime = dble(mjd) + Dyfrac

END SUBROUTINE mjdate
