MODULE hspf_special_condition_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxspcn = 5000, mxspbk = 5000, mxspch = 5000, mxspcr = 15000
   INTEGER, PUBLIC :: ncond, cndcod(mxspcn), cnduvq(2, mxspcn), cndlnk(mxspcn), &
         & cndlog(mxspcn), cndpop(mxspcn), nblock, blkcnt(mxspbk), blkpos(mxspbk), &
         & blkchn(mxspcr), blklvl(mxspbk), nchain, chncnd(mxspch), chnuvq(mxspch), chnkey(mxspch)
   REAL, PUBLIC :: cndval(2, mxspcn)
END MODULE hspf_special_condition_state
