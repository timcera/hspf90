! SUBROUTINE gtosvi was moved from '../HIOOSV.F90'
SUBROUTINE gtosvi(Record, Offset, Ival)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Retrieve a single integer value directly from the OSV file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Record
   INTEGER, INTENT(IN) :: Offset
   INTEGER, INTENT(OUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECORD - index of OSV block
   !     OFFSET - address within OSV block
   !     IVAL   - value being fetched

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ival = OSvm(Offset, Record)

END SUBROUTINE gtosvi


! SUBROUTINE ptosvi was moved from '../HIOOSV.F90'
SUBROUTINE ptosvi(Record, Offset, Ival)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Reset a single integer value directly into the OSV file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Record
   INTEGER, INTENT(IN) :: Offset
   INTEGER, INTENT(IN) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECORD - index of OSV block
   !     OFFSET - address within OSV block
   !     IVAL   - value being replaced

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   OSvm(Offset, Record) = Ival

END SUBROUTINE ptosvi


! SUBROUTINE gtosvr was moved from '../HIOOSV.F90'
SUBROUTINE gtosvr(Record, Offset, Rval)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Retrieve a single real value directly from the OSV file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Record
   INTEGER, INTENT(IN) :: Offset
   REAL, INTENT(OUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECORD - index of OSV block
   !     OFFSET - address within OSV block
   !     RVAL   - value being fetched

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   REAL :: r

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(i, r)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = OSvm(Offset, Record)
   Rval = r

END SUBROUTINE gtosvr


! SUBROUTINE ptosvr was moved from '../HIOOSV.F90'
SUBROUTINE ptosvr(Record, Offset, Rval)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Reset a single integer value directly into the OSV file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Record
   INTEGER, INTENT(IN) :: Offset
   REAL, INTENT(IN) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECORD - index of OSV block
   !     OFFSET - address within OSV block
   !     RVAL   - value being replaced

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   REAL :: r

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(i, r)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   r = Rval
   OSvm(Offset, Record) = i

END SUBROUTINE ptosvr
