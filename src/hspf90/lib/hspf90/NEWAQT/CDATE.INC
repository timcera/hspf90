!
!     include file CDATE.INC
!     common block for storage of date set data structure

INCLUDE 'PMXDAT.INC'

COMMON/cdate/ndate, dact, sdate, edate, snsdat, snedat, datetu, datets, datagg
INTEGER :: ndate, dact(mxdate), sdate(6, mxdate), edate(6, mxdate), &
           snsdat(2, mxdate), snedat(2, mxdate), datetu(mxdate), &
           datets(mxdate), datagg(mxdate)

COMMON/cdatec/cdatid
CHARACTER(LEN=8) :: cdatid(mxdate)
