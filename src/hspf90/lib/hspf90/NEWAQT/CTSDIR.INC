!
!     common block CTSDIN/C from include file CTSDIR

INCLUDE 'PMXTS.INC'

COMMON/ctsdrn/ctswdm, ctsbds, ctssav, ctsava, ctsgps, &
   ctstu, ctsts, ctssdt, ctsedt, cspava, ctssel, ctsilc, cparfg, &
   ctsdsn, cntloc, cntsen, cntcon
INTEGER :: ctswdm, ctsbds, ctssav(mxts), ctsava(mxts), &
           ctsgps(mxts), ctstu(mxts), ctsts(mxts), ctssdt(6, mxts), ctsedt(6, mxts), &
           cspava, ctssel(mxts), ctsilc(mxts), cparfg, ctsdsn, cntloc, cntsen, cntcon

COMMON/ctsdrc/ctssen, ctsloc, ctscon, cspsen, csploc, cspcon, &
   unisen, uniloc, unicon
CHARACTER(LEN=8) :: ctssen(mxts), ctsloc(mxts), ctscon(mxts), &
                    cspsen, csploc, cspcon, unisen(mxts), uniloc(mxts), unicon(mxts)

!     CTSAVA - available flag - -1: no dataset,
!                                1: label only,
!                                2: label and data
!     CSPAVA - specification for data available
!     CPARFG - flag for allowing partial matches of current specs
!              0 - no partial matches
!              1 - partial matches allowed
