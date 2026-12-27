SUBROUTINE zgetad(Iadd, Irec, Iwrd)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT) :: Iadd
   INTEGER(KIND=INT32), INTENT(IN) :: Irec
   INTEGER, INTENT(IN) :: Iwrd
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: itemp1, itemp2, itemp3
   !
   ! End of declarations
   !

   !     Get address IADD from recrod IREC, word IWRD

   !     Written by Bill Charley at HEC, 1989.

   !ADD C.ZDSSKZ

   !     INTEGER*6 IADD, ITEMP1, ITEMP2, ITEMP3

   !     IADD = ((IREC - 1) * NBSIZE) + IWRD

   !     Must do arithmetic in large integer words!
   itemp1 = NBSIZE
   itemp2 = Irec
   itemp3 = Iwrd
   Iadd = ((itemp2 - 1) * itemp1) + Iwrd

END SUBROUTINE zgetad
