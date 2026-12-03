MODULE hspf_special_condition_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: mxspcn = 5000, mxspbk = 5000, mxspch = 5000, mxspcr = 15000
   INTEGER :: ncond, cndcod(mxspcn), cnduvq(2, mxspcn), cndlnk(mxspcn), &
         cndlog(mxspcn), cndpop(mxspcn), nblock, blkcnt(mxspbk), blkpos(mxspbk), &
         blkchn(mxspcr), blklvl(mxspbk), nchain, chncnd(mxspch), chnuvq(mxspch), chnkey(mxspch)
   REAL :: cndval(2, mxspcn)
   PUBLIC :: &
         mxspbk, mxspch, mxspcr, ncond, cndcod, cnduvq, cndlnk, cndlog, cndpop, nblock, blkcnt, &
         blkpos, blkchn, blklvl, nchain, chncnd, chnuvq, chnkey, cndval
END MODULE hspf_special_condition_state
