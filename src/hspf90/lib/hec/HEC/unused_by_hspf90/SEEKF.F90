SUBROUTINE seekf(Ihandl, Imode, Iofset, Ipos, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Ihandl
   INTEGER, INTENT(IN) :: Imode
   INTEGER, INTENT(IN) :: Iofset
   INTEGER, INTENT(OUT) :: Ipos
   INTEGER(KIND=INT32), INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER(KIND=INT32), DIMENSION(9) :: intary
   INTEGER :: ntrup
   EXTERNAL intrup
   !
   ! End of declarations
   !

   !     Repositions pointer in file using DOS interrupt 21h / function 42h

   !     IHANDL - File handle returned by successful call to OPENF

   !     IMODE  - Mode of the offset
   !              0 = The offset is from the beginning of the file
   !              1 = The offset is from the current location
   !              2 = The offset is from the end of the file

   !     IOFSET - The number of bytes to move

   !     IPOS   - The resulting file byte position after the move

   !     ISTAT  - Status of DOS function call
   !              0 = call to SEEKF was successful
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

   !     Specify function 42h ( 4200h ===> 16896d ) in the AH register

   eax = 16896 + Imode
   ebx = Ihandl
   edx = Iofset

   CALL intrup(intary, ntrup)

   !     If carry flag is set, return the extended error status in ISTAT.
   !     If carry flag is not set, return number of bytes read in NTRANS.

   IF (iand(flg, 1)/=0) THEN
      Istat = eax
      Ipos = 0
   ELSE
      Istat = 0
      Ipos = eax
   END IF

END SUBROUTINE seekf
