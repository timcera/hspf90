!     ---------------------------------------

!     Catalog information
common/zdssca/jcunit, jnunit, nopths, lextnd, lsort, &
   iorder, jpart, isunit, maxprt, ibpmax, &
   iepmax, mtotal, ilwflg, jullw, lsprog

logical :: lextnd, lsort, lsprog

integer(KIND=INT32) :: nopths, jullw
integer :: jcunit, jnunit, &
           iorder(6), jpart(2, 6), isunit(5), maxprt(7), ibpmax(6), &
           iepmax(6), mtotal, ilwflg

!     ---------------------------------------
