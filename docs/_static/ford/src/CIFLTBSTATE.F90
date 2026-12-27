MODULE hspf_dss_file_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER :: iflsiz = 300, maxdss = 5
   INTEGER :: dssopn(maxdss), ifltab(iflsiz, maxdss)
   PUBLIC :: &
         maxdss, dssopn, ifltab
END MODULE hspf_dss_file_state
