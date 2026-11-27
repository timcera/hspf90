SUBROUTINE rnamf(Coldn, Cnewn, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Coldn
   CHARACTER(*), INTENT(IN) :: Cnewn
   INTEGER(KIND=INT32), INTENT(OUT) :: Istat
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

   !     Renames a file using DOS interrupt 21h / function 17h

   !     COLDN  - Name of file to be renamed ( terminated with CHAR(0) )

   !     CNEWN  - New name of file ( terminated with CHAR(0) )

   !     ISTAT  - Status of DOS function call
   !              0 = call to RNAMF was successful
   !              Nonzero = error code found on page 6-42 of DOS Technical
   !                        Reference Manual

   EQUIVALENCE(intary(1), eax)
   EQUIVALENCE(intary(2), ebx)
   EQUIVALENCE(intary(3), ecx)
   EQUIVALENCE(intary(4), edx)
   EQUIVALENCE(intary(5), ds)
   EQUIVALENCE(intary(6), es)
   EQUIVALENCE(intary(7), edi)
   EQUIVALENCE(intary(8), esi)
   EQUIVALENCE(intary(9), flg)

   !     Specify interrupt 21h ( 21h ===> 33d )

   ntrup = 33

   !     Specify function 17h ( 1700h ===> 5888d ) in the AH register

   eax = 5888
   edx = offset(Cnewn)

   CALL intrup(intary, ntrup)

   !     If carry flag is set, return the extended error status in ISTAT.
   !     If carry flag is not set, return the file handle in IHANDL.

   IF (iand(eax, 65520)/=0) THEN
      Istat = eax
   ELSE
      Istat = 0
   END IF

END SUBROUTINE rnamf
