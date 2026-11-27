!

SUBROUTINE pread1(Clin1)
   USE hec_pnums_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT) :: Clin1
   !
   ! Local variable declarations
   !
   CHARACTER(128) :: clin2
   INTEGER :: ientry, iscrt
   EXTERNAL pmain
   !
   ! End of declarations
   !

   !ADD C.PNUMS

   ientry = 1
   iscrt = IKb
   CALL pmain(iscrt, Clin1, clin2, ientry)
END SUBROUTINE pread1
