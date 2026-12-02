
! Since SWMM dynamic wave routing was never finished, moved this subroutine to
! 'unused_by_hspf90/HRCHHYD.F90' from the original 'HRCHHYD.F90' file.

SUBROUTINE dwrout(Delts, Uunits, Nnode, Ncond, Dts, Dwunit, Os, Ros, Volt, Ivoldw, Idwwq, Mon, &
      & Nxtmon, Day, Ndays, Rchno, Messu, Msgfl, Sclu, Datim, Nodex, Cnode1, Cnode2, &
      & Cshape, Nelev, Ndmax, Ndsurc, Nponda, Nlocin, Ndwqin, Clenth, Cmann, Coff1, &
      & Coff2, Cgeom1, Cgeom2, Cgeom3, Cgeom4, Nweir, Wnode1, Wnode2, Wtype, Woff, Wcd, &
      & Wflap, Wec, Wcd2, Wshape, Wgeom1, Wgeom2, Wgeom3, Wgeom4, Norif, Onode1, Onode2, &
      & Otype, Ooff, Ocd, Oflap, Orat, Oshape, Ogeom1, Ogeom2, Ogeom3, Ogeom4, Dwwqfg, &
      & Dwwqnm, Dwwqun, Dwdeca, Hyecnt, Hywcnt, Ndinit, Cq0, Dwhead, Previn, Previn2, &
      & Prevwq, Prevwq2, Qin, Qic, Vol, O, Ro, Ovol, Rovol, Rodwwq)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   USE consts
   USE enums
   USE swmm5f
   USE swmm5futil
   USE modxsect
   USE modlink
   USE output
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Use dynamic wave routing algorithm to
   !     find the state of the reach or reservoir at the end of
   !     the time interval and the outflows from it

   !

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Delts
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Nnode
   INTEGER, INTENT(IN) :: Ncond
   INTEGER, INTENT(IN) :: Dts
   INTEGER, INTENT(IN) :: Dwunit
   REAL, INTENT(IN) :: Os
   REAL, INTENT(IN) :: Ros
   REAL(KIND=REAL64), INTENT(IN) :: Volt
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ivoldw
   REAL, INTENT(IN), DIMENSION(Nnode) :: Idwwq
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nodex
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cnode1
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cnode2
   INTEGER, INTENT(IN), DIMENSION(Ncond) :: Cshape
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nelev
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndmax
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndsurc
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nponda
   REAL, INTENT(IN), DIMENSION(Nnode) :: Nlocin
   REAL, INTENT(IN), DIMENSION(Nnode) :: Ndwqin
   REAL, INTENT(IN), DIMENSION(Ncond) :: Clenth
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cmann
   REAL, INTENT(IN), DIMENSION(Ncond) :: Coff1
   REAL, INTENT(IN), DIMENSION(Ncond) :: Coff2
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom1
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom2
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom3
   REAL, INTENT(IN), DIMENSION(Ncond) :: Cgeom4
   INTEGER, INTENT(IN) :: Nweir
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wnode1
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wnode2
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wtype
   REAL, INTENT(IN), DIMENSION(Nweir) :: Woff
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wcd
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wflap
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wec
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wcd2
   INTEGER, INTENT(IN), DIMENSION(Nweir) :: Wshape
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom1
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom2
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom3
   REAL, INTENT(IN), DIMENSION(Nweir) :: Wgeom4
   INTEGER, INTENT(IN) :: Norif
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Onode1
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Onode2
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Otype
   REAL, INTENT(IN), DIMENSION(Norif) :: Ooff
   REAL, INTENT(IN), DIMENSION(Norif) :: Ocd
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Oflap
   REAL, INTENT(IN), DIMENSION(Norif) :: Orat
   INTEGER, INTENT(IN), DIMENSION(Norif) :: Oshape
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom1
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom2
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom3
   REAL, INTENT(IN), DIMENSION(Norif) :: Ogeom4
   INTEGER, INTENT(IN) :: Dwwqfg
   REAL, INTENT(IN), DIMENSION(2) :: Dwwqnm
   REAL, INTENT(IN) :: Dwwqun
   REAL, INTENT(IN) :: Dwdeca
   INTEGER, INTENT(IN), DIMENSION(5) :: Hyecnt
   INTEGER, INTENT(IN), DIMENSION(2) :: Hywcnt
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Ndinit
   REAL, INTENT(INOUT), DIMENSION(Ncond) :: Cq0
   INTEGER, INTENT(INOUT) :: Dwhead
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Previn
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Previn2
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Prevwq
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Prevwq2
   REAL, INTENT(INOUT), DIMENSION(Nnode) :: Qin
   REAL, INTENT(INOUT), DIMENSION(Ncond) :: Qic
   REAL(KIND=REAL64), INTENT(OUT) :: Vol
   REAL, INTENT(INOUT) :: O
   REAL, INTENT(OUT) :: Ro
   REAL, INTENT(INOUT) :: Ovol
   REAL, INTENT(OUT) :: Rovol
   REAL, INTENT(OUT) :: Rodwwq

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELTS  - simulation interval in seconds
   !     UUNITS - units of simulation, 1-english, 2-si
   !     NNODE  - number of nodes in dw simulated network
   !     NCOND  - number of conduits in dw simulated network
   !     DTS    - dynamic wave time step in seconds
   !     DWUNIT - fortran unit number of file for dw output
   !     DWHEAD - flag indicating if header has been written for this oper
   !     OS     - rate of outflow from each exit of reach at start of interval
   !     ROS    - total rate of outflow from reach at start of interval
   !     VOLT   - volume in the reach after inflow, precip and evap
   !     IVOLDW - inflow volume to this node at this time step
   !     PREVIN - inflow volume at previous time step
   !     PREVIN2- inflow volume at 2 previous time step
   !     IDWWQ  - inflow wq conc to this node at this time step
   !     PREVWQ - inflow wq conc at previous time step
   !     PREVWQ2- inflow wq conc at 2 previous time step
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     RCHNO  - reach number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing error and warning message details
   !     DATIM  - date and time
   !     CNODE1 - upstream conduit node index
   !     CNODE2 - downstream conduit node index
   !     CSHAPE - conduit shape type
   !     NODEX  - node name for each node
   !     NELEV  - invert elevation for each node
   !     NDMAX  - max depth for each node
   !     NDINIT - initial node depth for each node
   !     NDSURC - surcharge depth for each node
   !     NPONDA - ponded area for each node
   !     NLOCIN - inflow flag for each node, indicating which ivoldw timser
   !     NDWQIN - local wq inflow timeseries subscript
   !     CLENTH - length for each conduit
   !     CMANN  - mannings n for each conduit
   !     COFF1  - inlet offset for each conduit
   !     COFF2  - outlet offset for each conduit
   !     CQ0    - initial flow for each conduit
   !     CGEOM1 - first item of shape geometry for each conduit
   !     CGEOM2 - second item of shape geometry for each conduit
   !     CGEOM3 - third item of shape geometry for each conduit
   !     CGEOM4 - fourth item of shape geometry for each conduit
   !     NWEIR  - number of weirs
   !     WNODE1 - upstream node index
   !     WNODE2 - downstream node index
   !     WTYPE  - weir shape type
   !     WOFF   - weir offset
   !     WCD    - weir dicharge coefficient
   !     WFLAP  - flap gate present: yes1 or no0
   !     WEC    - number of end contractions for tranv or trapez weir
   !     WCD2   - discharge coeff for triangular ends of trapez weir
   !     WSHAPE - weir shape type
   !     WGEOM1 - first item of shape geometry
   !     WGEOM2 - second item of shape geometry
   !     WGEOM3 - third item of shape geometry
   !     WGEOM4 - fourth item of shape geometry
   !     NORIF  - number of orifices
   !     ONODE1 - upstream node index
   !     ONODE2 - downstream node index
   !     OTYPE  - orifice type code
   !     OOFF   - amt o bottom is offset above the invert of inlet node
   !     OCD    - orifice discharge coefficient
   !     OFLAP  - flap gate present: yes1 or no0
   !     ORAT   - time in decimal hours to open orifice
   !     OSHAPE - orifice shape type
   !     OGEOM1 - first item of shape geometry
   !     OGEOM2 - second item of shape geometry
   !     OGEOM3 - third item of shape geometry
   !     OGEOM4 - fourth item of shape geometry
   !     DWWQFG - dw water quality flag
   !     DWWQNM - name of wq constituent
   !     DWWQUN - name of wq units
   !     DWDECA - wq decay rate
   !     HYECNT - count of error messages for section HYDR
   !     HYWCNT - count of warning messages for section HYDR
   !     VOL    - volume of water in reach above bed
   !     O      - rate of outflow from each reach exit at end of interval
   !     RO     - total rate of outflow from reach at end of interval
   !     OVOL   - volume of water leaving reach in an interval by exit
   !     ROVOL  - total volume of water leaving reach in an interval
   !     RODWWQ - conc of wq constituent in water leaving the reach
   !     QIN    - initial conc of wq constituent in each node
   !     QIC    - initial conc of wq constituent in each conduit

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cdepth, cdunit, cfunit, coutfl, cvol, cvunit, cwq, cwqunit
   CHARACTER(10), DIMENSION(Nnode) :: ctag10
   CHARACTER(4) :: ctag4
   CHARACTER(8) :: ctag8
   INTEGER :: deltsi, ecount, j, k, lerrorcode, ltype, retcod, sgrp
   TYPE(textinflow), TARGET, DIMENSION(Nnode - 1) :: inflows, inflowswq
   LOGICAL :: isok
   INTEGER, DIMENSION(5) :: newd5
   INTEGER, DIMENSION(6) :: newdat, sdatim
   REAL(KIND=REAL64), DIMENSION(6) :: xc, xn
   REAL(KIND=REAL64), DIMENSION(4) :: xx

   !  + + + FUNCTIONS + + +
   !      LOGICAL          xsect_setParams

   INTEGER, EXTERNAL :: ckuser

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !      EXTERNAL         dynwave_execute, node_setParams, link_setParams,
   !     1                 xsect_setParams

   EXTERNAL createobjects, initpointers, node_setparams, omsg, omsti, setdefaults, timadd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     variables to pass in (added to the osv):
   !     DTS           -- integer, dynamic wave time step

   !     note: assume last one in list is the outfall, type is free
   !     NNODE         -- integer, number of nodes
   !     NODEX(NNODE)  -- real, node name
   !     NELEV(NNODE)  -- real, invert elevation
   !     NDMAX(NNODE)  -- real, max depth for this node
   !     NDINIT(NNODE) -- real, initial node depth
   !     NDSURC(NNODE) -- real, surcharge depth for this node
   !     NPONDA(NNODE) -- real, ponded area for this node
   !     NLOCIN(NNODE) -- real, inflow flag for each node, indicating which ivoldw timser
   !     NDWQIN(NNODE) -- real, local wq inflow timeseries subscript

   !     NCOND         -- integer, number of conduits
   !     CNODE1(NCOND) -- integer, upstream conduit node index
   !     CNODE2(NCOND) -- integer, downstream conduit node index
   !     CLENTH(NCOND) -- real, conduit length
   !     CMANN(NCOND)  -- real, conduit mannings n
   !     COFF1(NCOND)  -- real, inlet offset
   !     COFF2(NCOND)  -- real, outlet offset
   !     CQ0(NCOND)    -- real, initial flow
   !     CSHAPE(NCOND) -- integer, conduit shape type
   !     CGEOM1(NCOND) -- real, first item of shape geometry
   !     CGEOM2(NCOND) -- real, second item of shape geometry
   !     CGEOM3(NCOND) -- real, third item of shape geometry
   !     CGEOM4(NCOND) -- real, fourth item of shape geometry

   !     NWEIR         -- integer, number of weirs
   !     WNODE1(NWEIR) -- integer, upstream node index
   !     WNODE2(NWEIR) -- integer, downstream node index
   !     WTYPE(NWEIR)  -- integer, weir shape type
   !     WOFF(NWEIR)   -- real, weir offset
   !     WCD(NWEIR)    -- real, weir dicharge coefficient
   !     WFLAP(NWEIR)  -- integer, flap gate present: yes1 or no0
   !     WEC(NWEIR)    -- integer, number of end contractions for tranv or trapez weir
   !     WCD2(NWEIR)   -- real, discharge coeff for triangular ends of trapez weir
   !     WSHAPE(NWEIR) -- integer, weir shape type
   !     WGEOM1(NWEIR) -- real, first item of shape geometry
   !     WGEOM2(NWEIR) -- real, second item of shape geometry
   !     WGEOM3(NWEIR) -- real, third item of shape geometry
   !     WGEOM4(NWEIR) -- real, fourth item of shape geometry

   !     NORIF         -- integer, number of orifices
   !     ONODE1(NORIF) -- integer, upstream node index
   !     ONODE2(NORIF) -- integer, downstream node index
   !     OTYPE(NORIF)  -- integer, orifice type code
   !     OOFF(NORIF)   -- real, amt o bottom is offset above the invert of inlet node
   !     OCD(NORIF)    -- real, orifice discharge coefficient
   !     OFLAP(NORIF)  -- integer, flap gate present: yes1 or no0
   !     ORAT(NORIF)   -- real, time in decimal hours to open orifice
   !     OSHAPE(NORIF) -- integer, orifice shape type
   !     OGEOM1(NORIF) -- real, first item of shape geometry
   !     OGEOM2(NORIF) -- real, second item of shape geometry
   !     OGEOM3(NORIF) -- real, third item of shape geometry
   !     OGEOM4(NORIF) -- real, fourth item of shape geometry

   !     DWWQFG        -- integer, dw water quality flag
   !     DWWQNM(2)     -- real, name of wq constituent
   !     DWWQUN        -- real, name of wq units
   !     DWDECA        -- real, wq decay rate

   !     conduit types
   !     DUMMY: 0
   !     CIRCULAR: 1
   !     FORCE_MAIN: 2
   !     FILLED_CIRCULAR: 3
   !     EGGSHAPED: 4
   !     HORSESHOE: 5
   !     GOTHIC: 6
   !     CATENARY: 7
   !     SEMIELLIPTICAL: 8
   !     BASKETHANDLE: 9
   !     SEMICIRCULAR: 10
   !     RECT_CLOSED: 11
   !     RECT_OPEN: 12
   !     RECT_TRIANG: 13
   !     RECT_ROUND: 14
   !     MOD_BASKET: 15
   !     TRAPEZOIDAL: 16
   !     TRIANGULAR: 17
   !     PARABOLIC: 18
   !     POWERFUNC: 19
   !     HORIZ_ELLIPSE: 20
   !     VERT_ELLIPSE: 21
   !     ARCH: 22

   !      write(messu,*) 'DWROUT: invol, VOLT, os ',INVOL,VOLT,OS

   NObjects(E_NODE) = Nnode
   NNodes(E_OUTFALL) = 1
   NObjects(LINK) = Ncond + Norif + Nweir
   NLinks(E_CONDUIT) = Ncond
   NLinks(E_ORIFICE) = Norif
   NLinks(E_WEIR) = Nweir

   NObjects(E_GAGE) = 0
   NObjects(E_POLLUT) = 0
   !       dynamic wave water quality is on
   IF (Dwwqfg > 0) NObjects(E_POLLUT) = 1
   NObjects(E_TSERIES) = 0

   CALL initpointers !project
   CALL createobjects !project
   CALL setdefaults !project

   IF (Uunits == 1) THEN
      !       english
      UNitsystem = US
   ELSE
      !       metric
      UNitsystem = SI
   END IF

   k = 0
   DO j = 1, Nnode
      ltype = JUNCTION ! junction
      !         this is the outfall
      IF (j == Nnode) ltype = E_OUTFALL
      ! outfall
      !hard-code node counters
      IF (ltype == JUNCTION) THEN
         k = k + 1
         xn(1) = Nelev(j)
         xn(2) = Ndmax(j)
         xn(3) = Ndinit(j)
         xn(4) = Ndsurc(j)
         xn(5) = Nponda(j)
      ELSE IF (ltype == E_OUTFALL) THEN
         k = 1 ! only one outfall
         xn(1) = Nelev(j)
         xn(2) = FREE_OUTFALL !outfall type
         xn(3) = Ndinit(j) + Nelev(j) !fixedStage
         xn(4) = 0 !tideCurve, index of tidal stage curve
         xn(5) = 0 !stageSeries, index of outfall stage time series
         xn(6) = 0 !hasFlapGate, true(ie 1) if contains flap gate, false(ie 0) no
      END IF
      !        write(messu,*) 'DWROUT: setting node ',j,ltype,k,xn
      IF (Dwhead == 0) Qin(j) = 0.0
      CALL node_setparams(j, ltype, k, xn, Qin(j))
      NOde(j)%rptflag = .TRUE. !this is was done in report_readoption
      NULLIFY(NOde(j)%treatment) !this version no treatment
   END DO

   ltype = E_CONDUIT
   DO j = 1, Ncond
      xc(1) = Clenth(j)
      xc(2) = Cmann(j)
      xc(3) = Coff1(j)
      xc(4) = Coff2(j)
      xc(5) = Cq0(j)
      xc(6) = 0.0
      IF (Dwhead == 0) Qic(j) = 0.0
      !        write(messu,*) 'DWROUT: setting link ',j,ltype,
      !     1                 CNODE1(J),CNODE2(J),xc
      CALL link_setparams(j, ltype, Cnode1(j), Cnode2(j), j, xc, Qic(j))
      xx(1) = Cgeom1(j)
      xx(2) = Cgeom2(j)
      xx(3) = Cgeom3(j)
      xx(4) = Cgeom4(j)
      isok = xsect_setparams(ARrlink(j)%xsect, Cshape(j), xx, REAL(ucf(LENGTH), KIND=KIND(xx)))
      !for normal conduit
      ARrlink(j)%rptflag = .TRUE. !this is was done in report_readoption
   END DO

   IF (Nweir > 0) THEN
      !       weirs
      ltype = E_WEIR
      DO j = 1, Nweir
         xc(1) = Wtype(j)
         xc(2) = Woff(j)
         xc(3) = Wcd(j)
         xc(4) = Wflap(j)
         xc(5) = Wec(j)
         xc(6) = Wcd2(j)
         CALL link_setparams(j + Ncond, ltype, Wnode1(j), Wnode2(j), j, xc, 0.0)
         xx(1) = Wgeom1(j)
         xx(2) = Wgeom2(j)
         xx(3) = Wgeom3(j)
         xx(4) = Wgeom4(j)
         isok = xsect_setparams(ARrlink(j + Ncond)%xsect, Wshape(j), xx, REAL(ucf(LENGTH), KIND= &
               KIND(xx)))
         ARrlink(j + Ncond)%rptflag = .TRUE. !this is was done in report_readoption
      END DO
   END IF

   IF (Norif > 0) THEN
      !       orifices
      ltype = E_ORIFICE
      DO j = 1, Norif
         xc(1) = Otype(j)
         xc(2) = Ooff(j)
         xc(3) = Ocd(j)
         xc(4) = Oflap(j)
         xc(5) = Orat(j)
         xc(6) = 0.0
         CALL link_setparams(j + Ncond + Nweir, ltype, Onode1(j), Onode2(j), j, xc, 0.0)
         xx(1) = Ogeom1(j)
         xx(2) = Ogeom2(j)
         xx(3) = Ogeom3(j)
         xx(4) = Ogeom4(j)
         isok = xsect_setparams(ARrlink(j + Ncond + Nweir)%xsect, Oshape(j), xx, REAL(ucf(LENGTH), &
               KIND=KIND(xx)))
         ARrlink(j + Ncond + Nweir)%rptflag = .TRUE. !this is was done in report_readoption
      END DO
   END IF

   ROutemodel = DW
   STartdate = datetime_encodedate(1900, 1, 1) !datetime_strToDate
   STarttime = datetime_encodetime(0, 0, 0) !datetime_strToTime

   IF (Dwhead == 0) THEN
      deltsi = INT(Delts, KIND=KIND(deltsi))
   ELSE
      deltsi = INT(Delts * 2, KIND=KIND(deltsi))!run for twice as long as needed to allow for spin up time
   END IF
   ENddate = datetime_encodedate(1900, 1, 1) !datetime_strToDate
   ENdtime = datetime_encodetime(0, 0, deltsi) !datetime_strToTime

   STartdrydays = 0 !number of antecedent dry days

   ALlowponding = .FALSE.
   SLopeweighting = .TRUE.
   SKipsteadystate = .FALSE.
   IGnorerainfall = .FALSE.
   IGnoresnowmelt = .TRUE.
   IGnoregwater = .TRUE.
   IGnorerouting = .FALSE.
   IGnorequality = .TRUE.
   !       dynamic wave water quality is on
   IF (Dwwqfg > 0) IGnorequality = .FALSE.
   INertdamping = NO_DAMPING !InertDampingWords, w_PARTIAL, w_FULL
   NOrmalflowltd = SLOPE !NormalFlowType !0, means NO

   !set routing step size in seconds
   WEtstep = 900 ! Runoff wet time step (secs)
   DRystep = 3600 ! Runoff dry time step (secs)
   ROutestep = Dts !20
   REportstep = INT(Delts, KIND=KIND(REportstep))! Reporting time step (secs)
   STartdrydays = 0.0 ! Antecedent dry days, DRY_DAYS

   FOrcemaineqn = D_W !ForceMainType

   LInkoffsets = DEPTH_OFFSET !OffsetType

   COmpatibility = SWMM5
   !RouteStep is set to 5 minutes in setDefault()
   !LengtheningStep = MAX(0.0, RouteStep) !if 0, then no lengthening of conduit for DW routing

   COurantfactor = 0.0 !variable time step option not used, needs to be >= 0.0 and <= 2.0

   ! --- minimum surface area (ft2 or sq. meters) associated with nodes
   !     under dynamic wave flow routing
   MInsurfarea = 0.0

   !minimum conduit slope, needs to be >= 0.0 and < 1; SWMM input file enters %
   MInslope = 0 !0.05

   TMpdir = "C:\Temp"

   DO j = 1, Ncond
      !assume each conduit has only one barrels
      COnduit(ARrlink(j)%subindex)%barrels = 1
      !--- assume link is not a culvert
      ARrlink(j)%xsect%culvertcode = 0
   END DO

   !     construct external inflow to each node in the network
   IF (.NOT.allocated(OTsers)) ALLOCATE(OTsers(Nnode))
   DO j = 1, Nnode
      OTsers(j)%datatype = E_TSERIES
      IF (Dwhead == 0) THEN
         Previn(j) = 0.0
         Previn2(j) = 0.0
         ALLOCATE(OTsers(j)%odates(3))
         ALLOCATE(OTsers(j)%ovalues(3))
         IF (associated(OTsers(j)%odates) .AND. associated(OTsers(j)%ovalues)) THEN
            OTsers(j)%odates(1) = STartdate + STarttime
            OTsers(j)%odates(2) = OTsers(j)%odates(1) + (Delts / 86400.0)
            OTsers(j)%odates(3) = OTsers(j)%odates(2) + (Delts / 86400.0)
            OTsers(j)%ovalues(1) = Previn(j) / Delts
            OTsers(j)%ovalues(2) = Ivoldw(j) / Delts
            OTsers(j)%ovalues(3) = Ivoldw(j) / Delts
            !             write(messu,*) 'DWROUT: oTsers ',oTsers(J)%ovalues(1),
            !     1                                        oTsers(J)%ovalues(2),
            !     1                                        oTsers(J)%ovalues(3)
         END IF
      ELSE
         !         when running 2 steps to deal with instability issue
         ALLOCATE(OTsers(j)%odates(4))
         ALLOCATE(OTsers(j)%ovalues(4))
         IF (associated(OTsers(j)%odates) .AND. associated(OTsers(j)%ovalues)) THEN
            OTsers(j)%odates(1) = STartdate + STarttime
            OTsers(j)%odates(2) = OTsers(j)%odates(1) + (Delts / 86400.0)
            OTsers(j)%odates(3) = OTsers(j)%odates(2) + (Delts / 86400.0)
            OTsers(j)%odates(4) = OTsers(j)%odates(3) + (Delts / 86400.0)
            OTsers(j)%ovalues(1) = Previn2(j) / Delts
            OTsers(j)%ovalues(2) = Previn(j) / Delts
            OTsers(j)%ovalues(3) = Ivoldw(j) / Delts
            OTsers(j)%ovalues(4) = Ivoldw(j) / Delts
            !             write(messu,*) 'DWROUT: oTsers ',oTsers(J)%ovalues(1),
            !     1                                        oTsers(J)%ovalues(2),
            !     1                                        oTsers(J)%ovalues(3)
         END IF
      END IF
   END DO
   DO j = 1, Nnode - 1
      inflows(j)%param = -1 !flow
      inflows(j)%datatype = FLOW_INFLOW !or EXTERNAL_INFLOW, user-supplied external inflow
      inflows(j)%TSeries = INT(j, KIND=KIND(inflows(j)%TSeries))
      inflows(j)%basepat = 1
      inflows(j)%cfactor = 1.0
      inflows(j)%sfactor = 1.0
      inflows(j)%baseline = 0.0
      NULLIFY(inflows(j)%next)
      NOde(j)%extinflow => inflows(j)
   END DO

   IF (Dwwqfg > 0) THEN
      !       dynamic wave water quality is on
      !        write(messu,*) 'in dwrout, setting wq timsers'

      !       DWWQFG        -- integer, dw water quality flag
      !       DWWQNM(2)     -- real, name of wq constituent
      !       DWWQUN        -- real, name of wq units
      !       DWDECA        -- real, wq decay rate

      ! --- save values for pollutant object
      WRITE(ctag8, "(2A4)") Dwwqnm(1), Dwwqnm(2)
      POllut(1)%id = ctag8

      !MG/L, UG/L, or #/L
      WRITE(ctag4, "(1A4)") Dwwqun
      POllut(1)%units = 1
      POllut(1)%mcf = ucf(MASS)
      IF (ctag4 == "UG/L") THEN
         POllut(1)%units = 2
         POllut(1)%mcf = ucf(MASS) / 1000.0
      ELSE IF (ctag4 == " #/L") THEN
         POllut(1)%units = 3
         POllut(1)%mcf = 1.0
      END IF

      POllut(1)%pptconcen = 0.0 !x(0) Rain Concen.
      POllut(1)%gwconcen = 0.0 !x(1) GW Concen.
      POllut(1)%rdiiconcen = 10.0 !x(2) I&I Concen.
      POllut(1)%kdecay = Dwdeca / 86400.0 ! Decay Coeff.
      POllut(1)%snowonly = .FALSE.
      POllut(1)%copollut = -1
      POllut(1)%cofraction = 0.0
      POllut(1)%dwfconcen = 0.0 !(5.0.017 - LR)

      !Assign timeseries
      IF (.NOT.allocated(OTserswq)) ALLOCATE(OTserswq(Nnode))
      DO j = 1, Nnode
         OTserswq(j)%datatype = E_TSERIES
         IF (Dwhead == 0) THEN
            Prevwq(j) = 0.0
            Prevwq2(j) = 0.0
            ALLOCATE(OTserswq(j)%odates(3))
            ALLOCATE(OTserswq(j)%ovalues(3))
            IF (associated(OTserswq(j)%odates) .AND. associated(OTserswq(j)%ovalues)) THEN
               OTserswq(j)%odates(1) = STartdate + STarttime
               OTserswq(j)%odates(2) = OTserswq(j)%odates(1) + (Delts / 86400.0)
               OTserswq(j)%odates(3) = OTserswq(j)%odates(2) + (Delts / 86400.0)
               OTserswq(j)%ovalues(1) = Prevwq(j)
               OTserswq(j)%ovalues(2) = Idwwq(j)
               OTserswq(j)%ovalues(3) = Idwwq(j)
            END IF
         ELSE
            !           when running 2 steps to deal with instability issue
            ALLOCATE(OTserswq(j)%odates(4))
            ALLOCATE(OTserswq(j)%ovalues(4))
            IF (associated(OTserswq(j)%odates) .AND. associated(OTserswq(j)%ovalues)) THEN
               OTserswq(j)%odates(1) = STartdate + STarttime
               OTserswq(j)%odates(2) = OTserswq(j)%odates(1) + (Delts / 86400.0)
               OTserswq(j)%odates(3) = OTserswq(j)%odates(2) + (Delts / 86400.0)
               OTserswq(j)%odates(4) = OTserswq(j)%odates(3) + (Delts / 86400.0)
               OTserswq(j)%ovalues(1) = Prevwq2(j)
               OTserswq(j)%ovalues(2) = Prevwq(j)
               OTserswq(j)%ovalues(3) = Idwwq(j)
               OTserswq(j)%ovalues(4) = Idwwq(j)
            END IF
         END IF
      END DO
      DO j = 1, Nnode - 1
         inflowswq(j)%param = 1
         inflowswq(j)%datatype = CONCEN_INFLOW
         inflowswq(j)%TSeries = INT(j, KIND=KIND(inflowswq(j)%TSeries))
         inflowswq(j)%basepat = -1
         inflowswq(j)%cfactor = 1.0
         inflowswq(j)%sfactor = 1.0
         inflowswq(j)%baseline = 0.0
         NULLIFY(inflowswq(j)%next)
         NOde(j)%extinflow => inflows(j)
         IF (associated(NOde(j)%extinflow)) THEN
            inflowswq(j)%next => NOde(j)%extinflow
            NOde(j)%extinflow => inflowswq(j)
         ELSE
            NOde(j)%extinflow => inflowswq(j)
         END IF
      END DO
      !        write(messu,*) 'in dwrout, end setting wq timsers'
   END IF
   !     end of water quality inputs

   IF (Dwunit > 0 .AND. Dwhead == 0) THEN
      !       write header to file
      DO j = 1, Nnode
         WRITE(ctag10(j), "(6X,A4)") Nodex(j)
         !write(dwunit,*) ctag10(j)
      END DO
      coutfl = "   OUTFLOW"
      cdepth = "     DEPTH"
      cvol = "    VOLUME"
      cwq = "    WQCONC"
      IF (Dwwqfg == 0) THEN
         WRITE(Dwunit, "(A30,300(A10))") "                              ", &
               & (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode)
         WRITE(Dwunit, "(A30,300(A10))") "                              ", (coutfl, j = 1, Nnode), &
               & (cdepth, j = 1, Nnode), (cvol, j = 1, Nnode)
         IF (Uunits == 1) THEN
            !           english
            cfunit = "     (cfs)"
            cdunit = "      (ft)"
            cvunit = "     (ft3)"
            WRITE(Dwunit, "(A30,300(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode)
         ELSE
            !           metric
            cfunit = "     (cms)"
            cdunit = "       (m)"
            cvunit = "     ( m3)"
            WRITE(Dwunit, "(A30,300(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode)
         END IF
      ELSE
         !         wq is on
         WRITE(Dwunit, "(A30,400(A10))") "                              ", &
               & (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), (ctag10(j), j = 1, Nnode), &
               & (ctag10(j), j = 1, Nnode)
         WRITE(Dwunit, "(A30,400(A10))") "                              ", (coutfl, j = 1, Nnode), &
               & (cdepth, j = 1, Nnode), (cvol, j = 1, Nnode), (cwq, j = 1, Nnode)
         IF (Uunits == 1) THEN
            !           english
            cfunit = "     (cfs)"
            cdunit = "      (ft)"
            cvunit = "     (ft3)"
            cwqunit = "      " // ctag4
            WRITE(Dwunit, "(A30,400(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode), &
                  & (cwqunit, j = 1, Nnode)
         ELSE
            !           metric
            cfunit = "     (cms)"
            cdunit = "       (m)"
            cvunit = "     ( m3)"
            cwqunit = "      " // ctag4
            WRITE(Dwunit, "(A30,400(A10))") " year  mon  day hour  min  sec", &
                  & (cfunit, j = 1, Nnode), (cdunit, j = 1, Nnode), (cvunit, j = 1, Nnode), &
                  & (cwqunit, j = 1, Nnode)
         END IF
      END IF
   END IF

   !     DATIM is the date/time at the end of the current HSPF interval,
   !     we need to know when this interval began
   sdatim(1) = Datim(1)
   sdatim(2) = Datim(2)
   sdatim(3) = Datim(3)
   sdatim(4) = Datim(4)
   sdatim(5) = Datim(5)
   sdatim(6) = 0
   CALL timadd(sdatim, 1, 1, -1 * deltsi, newdat)
   newd5(1) = newdat(1)
   newd5(2) = newdat(2)
   newd5(3) = newdat(3)
   newd5(4) = newdat(4)
   newd5(5) = newdat(5)

   !      write(messu,*) 'in dwrout, about to call swmm_run'
   IF (Dwhead == 0) THEN
      !use -1 to indicate first time, need to write all
      lerrorcode = swmm_run("", "", "", -1 * Dwunit, newd5)
   ELSE
      lerrorcode = swmm_run("", "", "", Dwunit, newd5)
   END IF

   !     check for external cancel command
   retcod = ckuser()
   IF (retcod/=0) THEN
      lerrorcode = 1
      CALL omsti(lerrorcode)
      sgrp = 54
      ecount = 0
      CALL omsg(Messu, Msgfl, Sclu, sgrp, ecount)
   END IF

   IF (lerrorcode/=0) THEN
      !write(messu,*) 'swmm error code ',lerrorcode
      Vol = 0.0
      O = 0.0
      Ro = 0.0
      Ovol = 0.0
      Rovol = 0.0
      Rodwwq = 0.0
      CALL omsti(lerrorcode)
      sgrp = 55
      ecount = 0
      CALL omsg(Messu, Msgfl, Sclu, sgrp, ecount)
   END IF

   !The resulting nodes' and links' flow, depth, and volume outputs are
   !saved in the onodes array and olinks array.
   !Each element of the onodes or olinks array has 3 arrays, oflow, odepth, and ovolume
   !that contain output values for each reporting steps in TSDateTime
   !For example, if you want to see the depth of 2nd node at reporting step number 4, access it as
   !below
   !  onodes(2)%odepth(4)
   !             if you want to see the flow of 1st conduit at reporting step number 3, access it as
   ! below
   !  olinks(1)%oflow(3)
   !             if you want to see the pollutant of 4th node at reporting step number 5, access it
   ! as below
   !  onodes(4)%oQual1(5)

   IF (lerrorcode == 0) THEN
      !       set initial conditions for next time in
      IF (Dwhead == 1) THEN
         !         NDINIT(NNODE) -- real, initial node depth, ft or m
         DO j = 1, Nnode
            !           set initial depth in each node
            !           write(messu,*) 'DWROUT: reset node depth ',
            !     1                      j,NDINIT(j),onodes(j)%odepth(1)
            Ndinit(j) = REAL(ONodes(j)%odepth(1), KIND=KIND(Ndinit(j)))
            !            write(messu,*) 'node depth ',ndinit(j)
            !             wq flag is on, save initial condition for next time
            IF (Dwwqfg > 0) Qin(j) = REAL(ONodes(j)%oqual1(1), KIND=KIND(Qin(j)))
         END DO

         !         CQ0(NCOND)    -- real, initial flow in conduit, cfs or cms
         DO j = 1, Ncond
            !           set initial flow in each conduit
            !            write(messu,*) 'DWROUT: reset conduit flow ',
            !     1                      j,CQ0(J),olinks(j)%oflow(1)
            Cq0(j) = REAL(OLinks(j)%oflow(1), KIND=KIND(Cq0(j)))
            !            write(messu,*) 'conduit flow ',cq0(j)
            !             wq flag is on, save initial condition for next time
            IF (Dwwqfg > 0) Qic(j) = REAL(OLinks(j)%oqual1(1), KIND=KIND(Qic(j)))
         END DO
      END IF

      DO j = 1, Nnode
         Previn2(j) = Previn(j)
         Previn(j) = Ivoldw(j)
         IF (Dwwqfg > 0) THEN
            Prevwq2(j) = Prevwq(j)
            Prevwq(j) = Idwwq(j)
         END IF
      END DO

      !       VOL    - volume of water in reach above bed
      !       O      - rate of outflow from each reach exit at end of interval
      !       RO     - total rate of outflow from reach at end of interval
      !       OVOL   - volume of water leaving reach in an interval by exit
      !       ROVOL  - total volume of water leaving reach in an interval

      !       return volume of water coming out bottom node
      !        write(messu,*) 'in dwrout nnode ',nnode
      IF (Dwhead == 0) THEN
         Ovol = REAL(((0.5 * Ros) + (0.5 * ONodes(Nnode)%oflow(1))) * Delts, KIND=KIND(Ovol))
      ELSE
         Ovol = REAL(((0.5 * Ros) + (0.5 * ONodes(Nnode)%oflow(2))) * Delts, KIND=KIND(Ovol))
      END IF
      !        write(messu,*) 'DWROUT: ovol ',ovol,IVOLDW(NNODE)
      Ovol = Ovol + Ivoldw(Nnode)

      !       find volume in system at end of interval
      Vol = Volt - Ovol

      !       return flow rate out of bottom node
      O = Ivoldw(Nnode) / Delts
      IF (Dwhead == 0) THEN
         O = REAL(O + ONodes(Nnode)%oflow(1), KIND=KIND(O))
      ELSE
         O = REAL(O + ONodes(Nnode)%oflow(2), KIND=KIND(O))
      END IF

      !       only 1 exit here
      Ro = O
      Rovol = Ovol

      Rodwwq = 0.0
      IF (Dwwqfg > 0) THEN
         !         dw wq is on
         !         return conc of wq coming out bottom node
         IF (Dwhead == 0) THEN
            Rodwwq = REAL(ONodes(Nnode)%oqual1(1), KIND=KIND(Rodwwq))
         ELSE
            Rodwwq = REAL(ONodes(Nnode)%oqual1(2), KIND=KIND(Rodwwq))
         END IF
      END IF

      Dwhead = 1
      CALL output_close
      !        write(messu,*) 'DWROUT: rovol, rodwwq ',rovol,rodwwq
   END IF

   DO j = 1, Nnode
      DEALLOCATE(OTsers(j)%odates)
      NULLIFY(OTsers(j)%odates)
      DEALLOCATE(OTsers(j)%ovalues)
      NULLIFY(OTsers(j)%ovalues)
      IF (allocated(OTserswq)) THEN
         DEALLOCATE(OTserswq(j)%odates)
         NULLIFY(OTserswq(j)%odates)
         DEALLOCATE(OTserswq(j)%ovalues)
         NULLIFY(OTserswq(j)%ovalues)
      END IF
   END DO
   DEALLOCATE(OTsers)
   IF (allocated(OTserswq)) DEALLOCATE(OTserswq)

END SUBROUTINE dwrout
