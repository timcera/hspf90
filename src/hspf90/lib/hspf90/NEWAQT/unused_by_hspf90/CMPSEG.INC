!
!     data structure for map animation parameters
COMMON/cmpseg/nani, curani, nseg, atmaj, atmin, clr1, clr2, clr3, dsn, &
   rmin, rmax, filunt, wid1, wid2, wid3

INTEGER :: nani, curani, nseg(mxani), atmaj(mxani, mxseg), &
           atmin(mxani, mxseg), clr1(mxani, mxseg), &
           dsn(mxani, mxseg), clr2(mxani, mxseg), filunt, clr3(mxani, mxseg)
REAL :: rmin(mxani, mxseg), rmax(mxani, mxseg), &
        wid1(mxani, mxseg), wid2(mxani, mxseg), wid3(mxani, mxseg)

COMMON/ccmpan/aninam

CHARACTER(LEN=20) :: aninam(mxani)
