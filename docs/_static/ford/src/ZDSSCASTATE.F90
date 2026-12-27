MODULE hec_zdssca_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     Catalog information

   LOGICAL :: lextnd, lsort, lsprog

   INTEGER(KIND=INT32) :: nopths, jullw
   INTEGER :: jcunit, jnunit, &
         iorder(6), jpart(2, 6), isunit(5), maxprt(7), ibpmax(6), &
         iepmax(6), mtotal, ilwflg

   !     ---------------------------------------
   PUBLIC :: &
         lextnd, lsort, lsprog, nopths, jullw, jcunit, jnunit, iorder, jpart, isunit, maxprt, &
         ibpmax, iepmax, &
         mtotal, ilwflg, int32
END MODULE hec_zdssca_state
