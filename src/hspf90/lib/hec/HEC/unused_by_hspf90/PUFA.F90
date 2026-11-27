SUBROUTINE pufa(Iatt, Nchs, Irow, Icol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iatt
   INTEGER, INTENT(IN) :: Nchs
   INTEGER, INTENT(IN) :: Irow
   INTEGER, INTENT(IN) :: Icol
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ah, al, ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER :: i, ntrup
   INTEGER(KIND=INT32), DIMENSION(9) :: intary
   EXTERNAL intrup
   !
   ! End of declarations
   !

   EQUIVALENCE(intary(1), eax)
   EQUIVALENCE(intary(2), ebx)
   EQUIVALENCE(intary(3), ecx)
   EQUIVALENCE(intary(4), edx)
   EQUIVALENCE(intary(5), ds)
   EQUIVALENCE(intary(6), es)
   EQUIVALENCE(intary(7), edi)
   EQUIVALENCE(intary(8), esi)
   EQUIVALENCE(intary(9), flg)

   DO i = Icol, Icol + Nchs - 1

      !     CALL PUFCUR ( IROW, I )

      ! --- POSITION CURSOR ON SCREEN

      !     EAX = ICAT ( 2, 0 )
      !     EBX = ICAT ( 0, 0 )
      !     EDX = ICAT ( IROW, I )

      eax = 512
      ebx = 0
      edx = Irow * 256 + i

      ntrup = 16
      CALL intrup(intary, ntrup)

      !     EAX = ICAT ( 8, 0 )
      !     EBX = ICAT ( 0, 0 )
      eax = 2048
      ebx = 0
      ntrup = 16
      CALL intrup(intary, ntrup)

      !     CALL DCAT ( EAX, AH, AL )
      al = iand(eax, 255)
      ah = iand(ishft(eax, -8), 255)

      !     EAX = ICAT ( 9, AL )
      !     EBX = ICAT ( 0, IATT )
      !     ECX = 1
      eax = 2304 + al
      ebx = Iatt
      ecx = 1
      CALL intrup(intary, ntrup)

   END DO

END SUBROUTINE pufa
