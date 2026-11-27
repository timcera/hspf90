SUBROUTINE openf(Cname, Iacess, Ihandl, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cname
   INTEGER(KIND=INT32), INTENT(IN) :: Iacess
   INTEGER(KIND=INT32), INTENT(OUT) :: Ihandl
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

   !     Opens a file using DOS interrupt 21h / function 3Dh

   !     CNAME  - Name of file to be opened ( terminated with CHAR(0) )

   !     IACESS - Method of file access
   !              0 = file opened for reading
   !              1 = file opened for writing
   !              2 = file is opened for both reading and writing

   !     IHANDL - File handle returned by the subroutine with successful op

   !     ISTAT  - Status of DOS function call
   !              0 = call to OPENF was successful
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

   !     Specify function 3Dh ( 3D00h ===> 15616d ) in the AH register

   eax = 15616 + Iacess
   edx = offset(Cname)

   CALL intrup(intary, ntrup)

   !     If carry flag is set, return the extended error status in ISTAT.
   !     If carry flag is not set, return the file handle in IHANDL.

   IF (iand(flg, 1)/=0) THEN
      Istat = eax
      Ihandl = 0
   ELSE
      Istat = 0
      Ihandl = eax
   END IF

END SUBROUTINE openf
