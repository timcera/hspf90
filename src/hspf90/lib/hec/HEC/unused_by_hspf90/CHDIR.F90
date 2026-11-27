SUBROUTINE chdir(Cpath, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cpath
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER(KIND=INT32), DIMENSION(9) :: intary
   INTEGER :: ntrup
   REAL, EXTERNAL :: offset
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

   ntrup = 33
   !     EAX = ICAT ( 59, 0 )
   eax = 15104
   edx = offset(Cpath)

   CALL intrup(intary, ntrup)

   Istat = eax

END SUBROUTINE chdir
