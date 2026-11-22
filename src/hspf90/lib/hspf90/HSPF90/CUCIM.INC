!     parameter for size of in memory UCI file
INTEGER :: mxuci, mxskwd, mxckwd
PARAMETER(mxuci=70000, mxskwd=1000, mxckwd=2000)

!     in memory common block for OSUP file
COMMON/cucimc/ucim, ukwd, uend
CHARACTER(LEN=80) :: ucim(mxuci)
CHARACTER(LEN=12) :: ukwd(mxskwd)
CHARACTER(LEN=4) :: uend

!     UCIM   - uci record
!     UKWD   - keyword

COMMON/cucim/umsgfl, umessu, uoutlv, frerec, typrec, nxtrec, prerec, &
   nukwd, nukwlc, ukwdty, ukwdfp, ukwdct, ukwsrc, ukwerc, ukwptn, ucindt
INTEGER :: umsgfl, umessu, uoutlv
!thj  the following were changed from i*2 to i*4 (the default) to allow
!thj  uci files longer than 32767 lines
INTEGER :: frerec, typrec(mxuci), nxtrec(mxuci), prerec(mxuci), &
           nukwd, nukwlc, ukwdty(mxskwd), ukwdfp(mxskwd), ukwdct(mxskwd), &
           ukwsrc(mxckwd), ukwerc(mxckwd), ukwptn(mxckwd), ucindt(mxuci)

!     UMSGFL - message file unit number
!     UMESSU - output file unit number
!     FREREC - next free uci record
!     TYPREC - type of uci record
!     NXTREC - next uci record
!     PREREC - previous uci record
!     NUKWD  - number of keywords
!     NUKWLC - number of keyword locations
!     UKWDID - identifier of keyword
!     UKWDTY - type of keyword
!     UKWDFP - pointer to loc of info about first keyword
!     UKWDCT - counter of available copies of keyword
!     UKWSRC - uci record which contains keyword
!     UKWERC - uci record which contains assoc END keyword
!     UKWPTN - pointer to loc on info about next instance of keyword
!     UCINDT - number of spaces that line was un-indented
