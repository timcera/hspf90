SUBROUTINE workio(Rwfg, Len, Key, Rec, Mxky)
   USE iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Perform i/o to workfl core equivalent

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Rwfg
   INTEGER, INTENT(IN) :: Key
   INTEGER, INTENT(INOUT), DIMENSION(Len) :: Rec
   INTEGER, INTENT(INOUT) :: Mxky

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RWFG   - ???
   !     LEN    - ???
   !     KEY    - ???
   !     REC    - ???
   !     MXKY   - ???

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'CWORK.INC'
   INCLUDE 'CMPAD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: lmxky

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + OUTPUT FORMATS + + +
   ! 1000 FORMAT(' IN WORKIO',3I10,/,2X,2A4,2I5,2(2X,2A4),16I5,
   !     $       2F5.1,/,2X,2A4,2I5,2(2X,2A4),16I5)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check for key out of range? report error?

   !     keep track of max record in WORKSPA
   IF (Mxky == -1) THEN
      !       first call
      lmxky = 1
   ELSE
      !       other calls
      lmxky = max0(lmxky, Key)
   END IF
   Mxky = lmxky

   IF (Rwfg == 0) THEN
      !       read operation
      DO i = 1, Len
         Rec(i) = WRkspa(i, Key)
      END DO
   ELSE
      !       write operation
      DO i = 1, Len
         WRkspa(i, Key) = Rec(i)
      END DO
   END IF

   !     IF (LEN .GT. 30)
   !    $                WRITE(*,1000) RWFG,LEN,KEY,REC

END SUBROUTINE workio
