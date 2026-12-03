! FUNCTION wdgrvl was moved from '../UTWDMD.F90'
FUNCTION wdgrvl(wdmsfl, rec, pos)
   USE hspf_shared_buffer_state, ONLY: &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Returns the real value stored in the WDM
   !  file at the specified position.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: rec
   INTEGER, INTENT(IN) :: pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  REC    - record number
   !  POS    - position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ind
   REAL :: rval

   !  + + + FUNCTIONS + + +
   REAL :: wdgrvl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ind = wdrcgo(wdmsfl, rec)
   IF (ind > 0) THEN
      !     valid record
      rval = wrbuff(pos, ind)
   ELSE
      !     problem record
      rval = -999.0
   END IF

   wdgrvl = rval

END FUNCTION wdgrvl


! FUNCTION wdgcvl was moved from '../UTWDMD.F90'
FUNCTION wdgcvl(wdmsfl, rec, pos)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Returns the character value stored in the WDM
   !  file at the specified position.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: wdmsfl
   INTEGER :: rec
   INTEGER, INTENT(IN) :: pos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  REC    - record number
   !  POS    - position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cval
   INTEGER :: ind, ival

   !  + + + FUNCTIONS + + +
   CHARACTER(4) :: wdgcvl
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ind = wdrcgo(wdmsfl, rec)
   IF (ind > 0) THEN
      !     valid record
      ival = wibuff(pos, ind)
      WRITE(cval, 99001) ival

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a4)
   ELSE
      !     problem record
      cval = " "
   END IF

   wdgcvl = cval

END FUNCTION wdgcvl


! SUBROUTINE wdgdrt was moved from '../UTWDMD.F90'
SUBROUTINE wdgdrt(lptsnm)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  returns pointer to position where count of timeseries datasets
   !  is stored in WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: lptsnm

   !  + + + ARGUMENT DEFINITIONS + + +
   !  LPTSNM - value of pointer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lptsnm = ptsnum

END SUBROUTINE wdgdrt


! SUBROUTINE wddsnx was moved from '../UTWDMD.F90'
SUBROUTINE wddsnx(wdmsfl, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Calls WDDSNP to search for the next data set greater than
   !  or equal to DSN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(INOUT) :: dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - input:  first data set to be checked
   !     valid range is 1 to 32000, inclusive
   !     output: -1 if the input DSN is outside the valid range
   !     or, the input DSN if it exists
   !     or, the next existing data set after DSN
   !     or, -1 if no data sets >= the input DSN exist

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: incr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsnp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   incr = 1
   CALL wddsnp(wdmsfl, incr, dsn)

END SUBROUTINE wddsnx


! SUBROUTINE awvrsn was moved from '../UTWDMD.F90'
SUBROUTINE awvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Dummy routine to include unix what version information for the
   !  adwdm library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE awvrsn
