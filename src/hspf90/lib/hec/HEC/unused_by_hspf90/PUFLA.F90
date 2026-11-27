SUBROUTINE pufla(Cline, Iatt, Nchs, Irow, Icol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cline
   INTEGER, INTENT(IN) :: Iatt
   INTEGER, INTENT(IN) :: Nchs
   INTEGER, INTENT(IN) :: Irow
   INTEGER, INTENT(IN) :: Icol
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: al, ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER :: i, j, ntrup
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

   j = 0
   DO i = Icol, Icol + Nchs - 1
      j = j + 1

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

      al = ichar(Cline(j:j))
      !     EAX = ICAT ( 9, AL )
      !     EBX = ICAT ( 0, IATT )
      !     ECX = ICAT ( 0, 1 )
      eax = 2304 + al
      ebx = Iatt
      ecx = 1
      CALL intrup(intary, 16)

   END DO

END SUBROUTINE pufla
