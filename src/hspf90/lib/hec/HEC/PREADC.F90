SUBROUTINE preadc(Iscrt, Clin1, Ientry)
   USE hec_pnums_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iscrt
   CHARACTER(LEN=*), INTENT(IN) :: Clin1
   INTEGER, INTENT(OUT) :: Ientry
   !
   ! Local variable declarations
   !
   CHARACTER(128) :: clin2
   INTEGER :: ioldkb
   EXTERNAL pmain
   !
   ! End of declarations
   !

   !ADD C.PNUMS

   Ientry = 3
   ioldkb = IKb
   IKb = Iscrt
   CALL pmain(Iscrt, Clin1, clin2, Ientry)
   IKb = ioldkb
   IF (Ientry == -1) RETURN

END SUBROUTINE preadc
