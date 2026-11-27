!
!     data structure for uci creation

INTEGER :: mxrch, mxconn, mxland, mxmet, mxexts
INTEGER :: maxrat, maxrow

PARAMETER(mxrch=2000)
PARAMETER(mxconn=2000)
PARAMETER(mxland=10)
PARAMETER(mxmet=20)
PARAMETER(mxexts=100)
PARAMETER(maxrat=100)
PARAMETER(maxrow=25)

!     MXRCH  - maximum number of reaches
!     MXCONN - maximum number of reach to reach connections
!     MXLAND - maximum number of land uses
!     MXMET  - maximum number of met segment records
!     MXEXTS - maximum number of external source flows
!     MAXRAT - maximum number of rating curves that can be used
!     MAXROW - maximum number of rows in a rating curve

COMMON/cgisin/nreach, nrconn, nmetsg, nevap, nlandu, &
   r2rcon, rchmet, landpi, arealr, prcevp, metdsn, rchdsn, &
   ftabno, forest, lzsn, infilt, lsur, slsur, outsit, &
   kvary, agwrc, cepsc, uzsn, nsur, intfw, irc, lzetp, &
   retsc, LEN, delth, stcor, ks, db50, uparea, uparel, &
   numext, extsrc, raext, r2hydr, r2pyr, r3nexi, r3lkfg, &
   r4hyfg, larea, ndsnin, dsnin, areain, upelev, dnelev, uplat, uplon, dnlat, dnlon, &
   outlev, resmfg, runfg, spout, UNIT, sdatim, edatim, numrat, numrow, rat, area, wdmsfl

INTEGER :: nreach, nrconn, nmetsg, nevap, nlandu, numext, &
           r2rcon(mxconn, 2), rchmet(mxrch), outsit(mxrch), &
           landpi(mxland), prcevp(mxmet), metdsn(mxmet), &
           rchdsn(mxrch, 10), ftabno(mxrch), extsrc(mxexts, 2), &
           r2hydr(mxrch), r2pyr(mxrch), r3nexi(mxrch), r3lkfg(mxrch), &
           r4hyfg(19, mxrch), ndsnin, dsnin(mxrch), &
           outlev, resmfg, runfg, spout, UNIT, sdatim(5), edatim(5), &
           numrat, numrow(maxrat), wdmsfl
REAL :: arealr(mxland, mxrch), forest(mxland, mxmet), &
        lzsn(mxland, mxmet), infilt(mxland, mxmet), &
        lsur(mxland, mxmet), slsur(mxland, mxmet), &
        kvary(mxland, mxmet), agwrc(mxland, mxmet), &
        cepsc(mxland, mxmet), uzsn(mxland, mxmet), &
        nsur(mxland, mxmet), intfw(mxland, mxmet), &
        irc(mxland, mxmet), lzetp(mxland, mxmet), &
        retsc(mxland, mxmet), len(mxrch), delth(mxrch), &
        stcor(mxrch), ks(mxrch), db50(mxrch), uparea(mxrch), &
        uparel(mxland, mxrch, mxmet), raext(mxexts), larea(mxrch), areain(mxrch), &
        upelev(mxrch), dnelev(mxrch), uplat(mxrch), &
        uplon(mxrch), dnlat(mxrch), dnlon(mxrch), rat(maxrat, maxrow, 4), area(maxrat)

COMMON/cgisc/cland, crch, cmets, ctstyp, cextsr, rninfo, cscen, wdmnam
CHARACTER(LEN=4) :: ctstyp(mxmet)
CHARACTER(LEN=8) :: cmets(mxmet), cextsr(mxexts), cscen
CHARACTER(LEN=12) :: cland(mxland), crch(mxrch)
CHARACTER(LEN=64) :: wdmnam
CHARACTER(LEN=80) :: rninfo

!     key: U - user enters directly
!          I - interpreted but requires user confirmation
!          C - calculated from values entered directly
!          D - default values used

!     NREACH - U number of reaches in network
!     NRCONN - U number of reach to reach connections
!     NMETSG - U number of met segments (precip stations)
!     NEVAP  - U number of evap stations
!     NLANDU - U number of land uses
!     R2RCON - U array of reach to reach connections
!     RCHMET - U array of met segments assoc with each reach
!     LANDPI - U array of perv/imperv for each land use
!     AREALR - U array of areas of each land use contrib to each reach
!     PRCEVP - U array of precip/evap flags for each met station
!     METDSN - I array of met station data set numbers for each station
!     RCHDSN - I array of output dsns for each reach
!     FOREST - D (hspf parm) fraction of segment covered by forest
!     LZSN   - D (hspf parm) lower zone nominal storage
!     INFILT - D (hspf parm) index to infiltration capacity of soil
!     LSUR   - D (hspf parm) length of assumed overland flow plane
!     SLSUR  - D (hspf parm) slope of assumed overland flow plane
!     KVARY  - D (hspf parm) groundwater recession parameter
!     AGWRC  - D (hspf parm) groundwater recession rate
!     CEPSC  - D (hspf parm) interception storage capacity
!     UZSN   - D (hspf parm) upper zone nominal storage
!     NSUR   - D (hspf parm) mannings n for assumed overland flow plane
!     INTFW  - D (hspf parm) interflow infow parameter
!     IRC    - D (hspf parm) interflow recession parameter
!     LZETP  - D (hspf parm) lower zone et parameter
!     RETSC  - D (hspf parm) retention storage capacity of surface
!     FTABNO - D (hspf parm) ftable number for this reach
!     LEN    - D (hspf parm) length of each reach
!     DELTH  - D (hspf parm) diff in elevation for each reach
!     STCOR  - D (hspf parm) correction to the rchres depth to calculate stage
!     KS     - D (hspf parm) weighting factor for hydrologic routing
!     DB50   - D (hspf parm) median diameter of bed sediment
!     R2HYDR - D (hspf parm) hydr printout level flag
!     R2PYR  - D (hspf parm) pyr printout level flag
!     R3NEXI - D (hspf parm) number of exits
!     R3LKFG - D (hspf parm) lake flag
!     R4HYFG - D (hspf parm) rchres hydr flags
!     UPAREA - C total land area upstream of each reach
!     UPAREL - C area of each land use and met segment upstream of each reach
!     NUMEXT - I number of external source flows
!     EXTSRC - I connection of external source flow to reach
!     RAEXT  - I area of each external source flow
!     LAREA  - C area contributing to each reach from all land uses
!     NDSNIN - I number of candidate datasets to use as local inflows
!     DSNIN  - I array of candidate datasets to use as local inflows
!     AREAIN - I array of upstream areas for each candidate inflow dataset
!     UPELEV - U elevation at upstream end of each reach
!     DNELEV - U elevation at downstream end of each reach
!     UPLAT  - U latitude of upstream end of each reach
!     UPLON  - U longitude of upstream end of each reach
!     DNLAT  - U latitude of downstream end of each reach
!     DNLON  - U longitude of downstream end of each reach
!     OUTLEV - U hspf output level
!     RESMFG - U resume flag
!     RUNFG  - U run flag
!     SPOUT  - U special actions output level
!     UNIT   - U unit system
!     SDATIM - U start date
!     EDATIM - U end date
!     OUTSIT - I does user want output at this reach
!     RAT    - U array of values in each rating curve
!     NUMRAT - U number of rating curves available
!     AREA   - U drainage areas for each rating curve
!     NUMROW - U number of rows in each rating curve
!     WDMSFL -   file unit number of active wdm file
!     CSCEN  -   new scenario name
!     WDMNAM -   wdm file name

!     CLAND  - U array of land use names
!     CRCH   - U array of reach names
!     CMETS  - U array of met station names
!     CTSTYP - I array of tstype attributes for met data sets
!     CEXTSR - I array of names of external source flow locations
!     RNINFO - U run info
