SUBROUTINE creaf(Cname, Ifatt, Ihandl, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cname
   INTEGER(KIND=INT32), INTENT(IN) :: Ifatt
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

   !     Opens a file using DOS interrupt 21h / function 3Ch

   !     CNAME  - Name of file to be opened ( terminated with CHAR(0) )

   !     IFATT  - Attributes of the file to be opened
   !              0 = normal file used for reading and writing
   !              1 = file opened for read only
   !              2 = file opened as a hidden file
   !              4 = file opened as a system file
   !              8 = file opened is a volume label and exists in the root
   !             16 = file opened is a subdirectory
   !             32 = file opened with archive bit set

   !     IHANDL - File handle returned by the subroutine with successful op

   !     ISTAT  - Status of DOS function call
   !              0 = call to CREAF was successful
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

   !     Specify function 3Ch ( 3C00h ===> 15360d ) in the AH register

   eax = 15360
   ecx = Ifatt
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

END SUBROUTINE creaf
