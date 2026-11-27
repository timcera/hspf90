SUBROUTINE getosv(Keyst, Keynd, Maxosv, Osv)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Move an osv from osvfl into memory

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(OUT), DIMENSION(Maxosv) :: Osv

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     MAXOSV - maximum size of osv

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, key, start

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     start at first position
   start = 1
   !     how much to read
   ilen = 500

   DO key = Keyst, Keynd
      !       loop thru records
      !       read a record from memory
      CALL copyi(ilen, OSvm(1, key), Osv(start))
      !       next position in memory
      start = start + ilen
   END DO

END SUBROUTINE getosv


SUBROUTINE putosv(Keyst, Keynd, Maxosv, Osv)
   USE hspf_osv_state, ONLY: &
         osvm
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'POSVM.INC'

   !  + + + PURPOSE + + +
   !     Move an osv from memory to osvfl

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(IN), DIMENSION(Maxosv) :: Osv

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     MAXOSV - maximum size of osv

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, key, start

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     start at first position
   start = 1
   !     how much to read
   ilen = 500

   DO key = Keyst, Keynd
      !       loop thru records
      !       write a record to memory
      CALL copyi(ilen, Osv(start), OSvm(1, key))
      !       next position in memory
      start = start + ilen
   END DO

END SUBROUTINE putosv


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
