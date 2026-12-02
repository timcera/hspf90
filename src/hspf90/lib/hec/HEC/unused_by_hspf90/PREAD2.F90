SUBROUTINE pread2(Clin1, Clin2)
   USE hec_pnums_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Clin1
   CHARACTER(*) :: Clin2
   !
   ! Local variable declarations
   !
   INTEGER :: ientry, iscrt
   EXTERNAL pmain
   !
   ! End of declarations
   !

   !ADD C.PNUMS

   ientry = 2
   iscrt = IKb
   CALL pmain(iscrt, Clin1, Clin2, ientry)
END SUBROUTINE pread2
