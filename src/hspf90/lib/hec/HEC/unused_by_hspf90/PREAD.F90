SUBROUTINE pread(Iscrt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iscrt
   !
   ! Local variable declarations
   !
   CHARACTER(128) :: clin1, clin2
   INTEGER :: ientry
   EXTERNAL pmain
   !
   ! End of declarations
   !

   ientry = 0
   CALL pmain(Iscrt, clin1, clin2, ientry)
END SUBROUTINE pread
