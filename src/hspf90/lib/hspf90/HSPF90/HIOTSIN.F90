SUBROUTINE gettsi(Ilen, Key, Instr)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Retrieve a time series instruction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ilen
   INTEGER, INTENT(IN) :: Key
   INTEGER, INTENT(OUT), DIMENSION(Ilen) :: Instr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ILEN   - length of instruction - max 200
   !     KEY    - record number
   !     INSTR  - time series instruction

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'CTSGPM.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL copyi(Ilen, TSgpm(1, Key), Instr)

END SUBROUTINE gettsi


SUBROUTINE puttsi(Ilen, Key, Instr)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Store a time series instruction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Ilen
   INTEGER, INTENT(IN) :: Key
   INTEGER, DIMENSION(Ilen) :: Instr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ILEN   - length of record - max 200
   !     KEY    - record number
   !     INSTR  - time series instruction

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'CTSGPM.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL copyi(Ilen, Instr, TSgpm(1, Key))

END SUBROUTINE puttsi
