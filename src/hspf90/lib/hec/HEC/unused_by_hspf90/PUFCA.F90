SUBROUTINE pufca(Cchar, Iatt, Nchs, Irow, Icol)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN) :: Cchar
   INTEGER, INTENT(IN) :: Iatt
   INTEGER, INTENT(IN) :: Nchs
   INTEGER, INTENT(IN) :: Irow
   INTEGER, INTENT(IN) :: Icol
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: al, ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER(KIND=INT32), DIMENSION(9) :: intary
   INTEGER :: ntrup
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

   !     CALL PUFCUR ( IROW, ICOL )

   ! --- POSITION CURSOR ON SCREEN

   !     EAX = ICAT ( 2, 0 )
   !     EBX = ICAT ( 0, 0 )
   !     EDX = ICAT ( IROW, ICOL )

   eax = 512
   ebx = 0
   edx = Irow * 256 + Icol

   ntrup = 16
   CALL intrup(intary, ntrup)

   al = ichar(Cchar)
   !     EAX = ICAT ( 9, AL )
   !     EBX = ICAT ( 0, IATT )
   !     ECX = ICAT ( 0, NCHS )
   eax = 2304 + al
   ebx = Iatt
   ecx = Nchs
   CALL intrup(intary, 16)

END SUBROUTINE pufca
