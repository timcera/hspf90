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


! SUBROUTINE gtosvi is unused by hspf90 and was moved to 'unused_by_hspf90/HIOOSV.F90'


! SUBROUTINE ptosvi is unused by hspf90 and was moved to 'unused_by_hspf90/HIOOSV.F90'


! SUBROUTINE gtosvr is unused by hspf90 and was moved to 'unused_by_hspf90/HIOOSV.F90'


! SUBROUTINE ptosvr is unused by hspf90 and was moved to 'unused_by_hspf90/HIOOSV.F90'
