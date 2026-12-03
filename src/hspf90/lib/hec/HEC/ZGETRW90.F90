SUBROUTINE zgetrw(Iadd, Irec, Iwrd)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Iadd
   INTEGER(KIND=INT32), INTENT(OUT) :: Irec
   INTEGER, INTENT(OUT) :: Iwrd
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: itemp1, itemp2, itemp3
   !
   ! End of declarations
   !

   !     Get record IREC, word IWRD from the word address IADD

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !     INTEGER*6 IADD, ITEMP1, ITEMP2, ITEMP3

   !     Must to arithmetic in large integer words!
   itemp3 = NBSIZE
   itemp1 = ((Iadd - 1) / itemp3)
   !     IREC = INT(ITEMP1) + 1
   Irec = int(itemp1) + 1
   itemp2 = Iadd - (itemp1 * itemp3)
   Iwrd = int(itemp2)

   !     IREC = ((IADD - 1) / NBSIZE) + 1
   !     IWRD = IADD - ((IREC - 1) * NBSIZE)

END SUBROUTINE zgetrw
