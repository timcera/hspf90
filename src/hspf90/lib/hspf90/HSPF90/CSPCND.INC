!     include file CSPCND.INC - common block to store special action
!     conditions
COMMON/cspcnd/ncond, cndcod, cndval, cnduvq, cndlnk, cndlog, cndpop, &
   nblock, blkcnt, blkpos, blkchn, blklvl, nchain, chncnd, chnuvq, chnkey

INTEGER :: ncond, cndcod(mxspcn), cnduvq(2, mxspcn), &
           cndlnk(mxspcn), cndlog(mxspcn), cndpop(mxspcn), &
           nblock, blkcnt(mxspbk), blkpos(mxspbk), blkchn(mxspcr), blklvl(mxspbk), nchain, &
           chncnd(mxspch), chnuvq(mxspch), chnkey(mxspch)
REAL :: cndval(2, mxspcn)

!     NCOND  - number of logical conditions
!     CNDCOD - comparison operator:  1   2   3   4   5   6
!                                    =  /=   >  >=   <  <=
!     CNDVAL - constant comparand
!     CNDUVQ - index of UVQUAN for variable comparand
!     CNDLNK - pointer to next condition in chain, or zero if last
!     CNDLOG - logic operator to next condition in chain: 1-and; 2-or
!     CNDPOP - number of logic operators to pop off stack after evaluating
!              this condition
!     NBLOCK - number of logical blocks
!     BLKCNT - number of chains in BLKCHN defining logical block
!     BLKPOS - position in BLKCHN of first chain reference for logical block
!     BLKCHN - absolute value is index of chain in CHNCND - sign is desired
!              truth-value
!     BLKLVL - nesting level of logical block (max is MXBKLV in PSPUCI)
!     CHNCND - index of first logical condition in chain
!     CHNUVQ - index of internally-generated UVQUAN containing logical
!              value of chain each interval
