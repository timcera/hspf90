SUBROUTINE writf(Ihandl, Ibuff, Nbytes, Istat, Ntrans)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Ihandl
   INTEGER(KIND=INT32), INTENT(IN) :: Ibuff
   INTEGER(KIND=INT32), INTENT(IN) :: Nbytes
   INTEGER(KIND=INT32), INTENT(OUT) :: Istat
   INTEGER(KIND=INT32), INTENT(OUT) :: Ntrans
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

   !     Writes to a file using DOS interrupt 21h / function 40h

   !     IHANDL - File handle returned by successful call to OPENF

   !     IBUFF  - Integer buffer containing the information to write

   !     NBYTES - The number of bytes to be written to the file

   !     ISTAT  - Status of DOS function call
   !              0 = call to WRITF was successful
   !              Nonzero = error code found on page 6-42 of DOS Technical
   !                        Reference Manual

   !     NTRANS - The number of bytes that were actually written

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

   !     Specify function 40h ( 4000h ===> 16384d ) in the AH register

   eax = 16384
   ebx = Ihandl
   ecx = Nbytes
   edx = offset(Ibuff)

   CALL intrup(intary, ntrup)

   !     If carry flag is set, return the extended error status in ISTAT.
   !     If carry flag is not set, return number of bytes read in NTRANS.

   IF (iand(flg, 1)/=0) THEN
      Istat = eax
      Ntrans = 0
   ELSE
      Istat = 0
      Ntrans = eax
   END IF

END SUBROUTINE writf
