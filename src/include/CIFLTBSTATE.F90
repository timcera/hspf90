MODULE hspf_dss_file_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: iflsiz = 300, maxdss = 5
   INTEGER, PUBLIC :: dssopn(maxdss), ifltab(iflsiz, maxdss)
END MODULE hspf_dss_file_state
