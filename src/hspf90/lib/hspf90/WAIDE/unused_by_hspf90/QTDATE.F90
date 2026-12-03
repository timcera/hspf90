! SUBROUTINE datesq was moved from '../QTDATE.F90'
SUBROUTINE datesq(Dlen, Strt, Stop)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine is Jack's and just calls Kate's DATES routine
   !     after a flag is set.  It helps Jack meet his monthly
   !     routine quota.
   !     It gets begin and end dates of length DLEN from the user.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dlen
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Strt
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Stop

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DLEN   - length of dates
   !     STRT   - start date
   !     STOP   - end date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, flag, nval
   CHARACTER(1), DIMENSION(80) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dates

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delt = 0
   flag = 3
   CALL dates(delt, flag, Dlen, Strt, Stop, nval, tbuf)

END SUBROUTINE datesq


! SUBROUTINE datest was moved from '../QTDATE.F90'
SUBROUTINE datest(Dlen, Strt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine gets a date of length DLEN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dlen
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Strt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DLEN   - length of date
   !     STRT   - start date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, flag, nval
   INTEGER, DIMENSION(6) :: stop
   CHARACTER(1), DIMENSION(80) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dates

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delt = 0
   flag = 0
   CALL dates(delt, flag, Dlen, Strt, stop, nval, tbuf)

END SUBROUTINE datest


! SUBROUTINE gttstu was moved from '../QTDATE.F90'
SUBROUTINE gttstu(Wndnam, Tsstep, Tunits)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine asks the user to enter a time step and time units.
   !     The input values are checked for a valid combination.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER, INTENT(INOUT) :: Tsstep
   INTEGER, INTENT(INOUT) :: Tunits

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TSSTEP - time step of data in TUNITS units
   !              input as default
   !              outputs users answer
   !     TUNITS - time units, input default
   !              1 - seconds       4 - day
   !              2 - minutes       5 - month
   !              3 - hours         6 - year
   !     WNDNAM - window name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +
   REAL, DIMENSION(1), SAVE :: dumr
   INTEGER, SAVE :: lenc, leni, lenr, otflg, sgrp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: good, sclu, ts
   CHARACTER(1), DIMENSION(80) :: tbuff
   INTEGER, DIMENSION(1, 3) :: tu

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA sgrp, leni, lenr, lenc, dumr, otflg/18, 1, 1, 1, 0.0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL cktstu, qrespm, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 28

   !     set users defaults if available
   IF (Tunits > 0 .AND. Tunits < 7) THEN
      !       valid time unit
      tu(1, 1) = Tunits
   ELSE
      !       invalid time unit, set to default
      tu(1, 1) = -999
   END IF
   IF (Tsstep > 0 .AND. Tsstep < 3601) THEN
      !       assume good time step
      ts = Tsstep
   ELSE
      !       invalid time step, set to default
      ts = -999
   END IF
   Loop_1_1: DO
      !       get time step and time units
      CALL zwnset(Wndnam)
      CALL qrespm(MESSFL, sclu, sgrp, leni, lenr, lenc, [ts], dumr, tu, tbuff)
      !       check that combination of time step and unit is valid
      CALL cktstu(ts, tu(1, 1), otflg, Wndnam, good)
      IF (good == 0) THEN

         Tunits = tu(1, 1)
         Tsstep = ts
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE gttstu
