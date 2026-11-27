MODULE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER, PARAMETER :: mxuci = 70000, mxskwd = 1000, mxckwd = 2000
   CHARACTER(LEN=80) :: ucim(mxuci)
   CHARACTER(LEN=12) :: ukwd(mxskwd)
   CHARACTER(LEN=4) :: uend
   INTEGER :: umsgfl, umessu, uoutlv, frerec, typrec(mxuci), nxtrec(mxuci), prerec(mxuci), &
         & nukwd, nukwlc, ukwdty(mxskwd), ukwdfp(mxskwd), ukwdct(mxskwd), &
         & ukwsrc(mxckwd), ukwerc(mxckwd), ukwptn(mxckwd), ucindt(mxuci)
END MODULE hspf_uci_state
