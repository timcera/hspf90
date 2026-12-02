SUBROUTINE dcat(Eax, Ah, Al)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Eax
   INTEGER, INTENT(OUT) :: Ah
   INTEGER, INTENT(OUT) :: Al
   !
   ! End of declarations
   !

   !     AL = MOD(EAX,256)
   !     AH = EAX/256

   Al = iand(Eax, 255)
   Ah = iand(ishft(Eax, -8), 255)

END SUBROUTINE dcat
