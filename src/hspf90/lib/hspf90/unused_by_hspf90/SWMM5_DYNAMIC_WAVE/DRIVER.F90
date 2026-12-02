SUBROUTINE tongmain
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !     + + + END SPECIFICATIONS + + +
   !
   !     variables to pass in (need to be added to the osv):
   !     DTS           -- integer, dynamic wave time step
   !
   !     note: assume last one in list is the outfall, type is free
   !     NNODE         -- integer, number of nodes
   !     NODEX(NNODE)  -- integer, node index
   !     NELEV(NNODE)  -- real, invert elevation
   !     NDMAX(NNODE)  -- real, max depth for this node
   !     NDINIT(NNODE) -- real, initial node depth
   !     NDSURC(NNODE) -- real, surcharge depth for this node
   !     NPONDA(NNODE) -- real, ponded area for this node
   !     NLOCIN(NNODE) -- real, local inflow percentage to this node
   !
   !     NCOND         -- integer, number of conduits
   !     CNODE1(NCOND) -- integer, upstream conduit node index
   !     CNODE2(NCOND) -- integer, downstream conduit node index
   !     CLEN(NCOND)   -- real, conduit length
   !     CMANN(NCOND)  -- real, conduit mannings n
   !     COFF1(NCOND)  -- real, inlet offset
   !     COFF2(NCOND)  -- real, outlet offset
   !     CQ0(NCOND)    -- real, initial flow
   !     CSHAPE(NCOND) -- integer, conduit shape type
   !     CGEOM1(NCOND) -- real, first item of shape geometry
   !     CGEOM2(NCOND) -- real, second item of shape geometry
   !     CGEOM3(NCOND) -- real, third item of shape geometry
   !     CGEOM4(NCOND) -- real, fourth item of shape geometry
   !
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
   !
   USE headers
   USE consts
   USE enums
   USE swmm5f
   USE swmm5futil
   USE modxsect
   USE modlink
   USE output
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NNODE = 10, NCOND = 9
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), DIMENSION(NCOND) :: cgeom1 = [4.0, 4.0, 4.5, 4.5, 9.0, 5.5, 6.0, 9.0, 5.0], &
         & cgeom2 = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], &
         & cgeom3 = [0.0, 0.0, 0.0, 0.0, 3.0, 0.0, 0.0, 3.0, 0.0], &
         & cgeom4 = [0.0, 0.0, 0.0, 0.0, 3.0, 0.0, 0.0, 3.0, 0.0], &
         & clen = [1800, 2075, 5100, 3500, 4500, 5000, 500, 300, 5000], &
         & cmann = [0.015, 0.015, 0.015, 0.015, 0.016, 0.0154, 0.015, &
         & 0.015, 0.034], coff1 = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0], coff2 = [0.0, 2.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0], cq0 = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
   INTEGER :: cnode1, cnode2, j, k, lcopollut, lerrorcode, ln, ltype, messu
   INTEGER, DIMENSION(NCOND) :: cshape = [CIRCULAR, CIRCULAR, CIRCULAR, CIRCULAR, TRAPEZOIDAL, &
         & CIRCULAR, CIRCULAR, TRAPEZOIDAL, CIRCULAR]
   INTEGER, DIMENSION(5) :: datim
   TYPE(textinflow), TARGET, DIMENSION(NNODE - 1) :: inflows, inflowswq
   LOGICAL :: isok, lsnowflag
   REAL(KIND=REAL64) :: lcdwf, lcofrac
   REAL(KIND=REAL64), DIMENSION(NNODE) :: ndinit = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         0.0], &
         & ndmax = [13.4, 16.7, 8.8, 12.5, 42.7, 9.4, 13.5, 18.0, 22.2, &
         & 0.0], ndsurc = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
         & 0.0], nelev = [124.6, 118.3, 128.2, 117.5, 112.3, 101.6, &
         & 111.5, 102.0, 102.8, 89.9], nponda = [0.0, 0.0, 0.0, 0.0, &
         & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
   REAL(KIND=REAL64), DIMENSION(6) :: xc, xn
   REAL(KIND=REAL64), DIMENSION(4) :: xx
   EXTERNAL createobjects, initpointers, node_setparams, setdefaults
   !
   ! End of declarations
   !

   !real, dimension(NNODE) :: NDMAX = (/138.0,135.0,137.0,130.0,155.0,111.0,125.0,120.0,125.0,99.0
   !/)

   !***** WQ ******
   !subindex for each node type
   !character*20 :: lId !pollutant name
   !***** WQ ******

   UNitsystem = US !(5.0.017 - LR)

   NObjects(E_NODE) = 10
   NNodes(E_OUTFALL) = 1
   NObjects(LINK) = 9
   NLinks(E_CONDUIT) = 9

   NObjects(E_GAGE) = 0 !I think it will need some rain???
   NObjects(E_POLLUT) = 1 !assume 6 pollutants maximum in objects.f95
   NObjects(E_TSERIES) = 0

   CALL initpointers !project
   CALL createobjects !project
   CALL setdefaults !project

   k = 0
   DO j = 1, NNODE
      ltype = JUNCTION ! junction
      !         this is the outfall
      IF (j == NNODE) ltype = E_OUTFALL
      ! outfall
      !hard-code node counters
      IF (ltype == JUNCTION) THEN
         k = k + 1
         xn(1) = nelev(j)
         xn(2) = ndmax(j)
         xn(3) = ndinit(j)
         xn(4) = ndsurc(j)
         xn(5) = nponda(j)
      ELSE IF (ltype == E_OUTFALL) THEN
         k = 1 ! only one outfall
         xn(1) = nelev(j)
         xn(2) = FREE_OUTFALL !outfall type (could be problem)
         xn(3) = ndinit(j) + nelev(j) !fixedStage
         xn(4) = 0 !tideCurve, index of tidal stage curve
         xn(5) = 0 !stageSeries, index of outfall stage time series
         xn(6) = 0 !hasFlapGate, true(ie 1) if contains flap gate, false(ie 0) no
      END IF
      CALL node_setparams(j, ltype, k, xn, 100.0)
      NOde(j)%rptflag = .TRUE. !this is done in report_readoption
      NULLIFY(NOde(j)%treatment) !this version no treatment
   END DO

   !TODO: both conduits or first conduit and second: weir or outlet???
   ltype = E_CONDUIT
   DO j = 1, NCOND
      xc(1) = clen(j)
      xc(2) = cmann(j)
      xc(3) = coff1(j)
      xc(4) = coff2(j)
      xc(5) = cq0(j)
      xc(6) = 0.0

      !hard code nodal-link schema
      SELECT CASE (j)
      CASE (1)
         cnode1 = 1
         cnode2 = 2
      CASE (2)
         cnode1 = 2
         cnode2 = 5
      CASE (3)
         cnode1 = 3
         cnode2 = 4
      CASE (4)
         cnode1 = 4
         cnode2 = 7
      CASE (5)
         cnode1 = 6
         cnode2 = 10
      CASE (6)
         cnode1 = 7
         cnode2 = 8
      CASE (7)
         cnode1 = 9
         cnode2 = 8
      CASE (8)
         cnode1 = 8
         cnode2 = 6
      CASE (9)
         cnode1 = 5
         cnode2 = 9
      END SELECT
      !        call link_setParams(J, LTYPE, CNODE1, CNODE2, J, XC, 100.)
      xx(1) = cgeom1(j)
      xx(2) = cgeom2(j)
      xx(3) = cgeom3(j)
      xx(4) = cgeom4(j)

      !call xsect_setParams(J, CSHAPE(J), 1, XX, 0.0)   !haven't quite understood this yet, this is
      !for outlet link
      isok = xsect_setparams(ARrlink(j)%xsect, cshape(j), xx, ucf(LENGTH)) !for normal conduit
      ARrlink(j)%rptflag = .TRUE. !this is done in report_readoption
   END DO

   !set options, ref: project.c->project_readOption()
   !the following could be incorporated into setDefaults() routine above

   ROutemodel = DW
   STartdate = datetime_encodedate(2002, 1, 1) !datetime_strToDate
   STarttime = datetime_encodetime(0, 0, 0) !datetime_strToTime

   ENddate = datetime_encodedate(2002, 1, 1) !datetime_strToDate
   ENdtime = datetime_encodetime(8, 0, 0) !datetime_strToTime

   !      ReportStartDate = datetime_encodeDate(ryr, rmon, rday)
   !      ReportStartTime = datetime_encodeTime(rhr, rmin, rsec)

   STartdrydays = 0 !number of antecedent dry days

   ALlowponding = .FALSE.
   SLopeweighting = .TRUE.
   SKipsteadystate = .FALSE. !could be problem
   IGnorerainfall = .FALSE.
   IGnoresnowmelt = .TRUE.
   IGnoregwater = .TRUE.
   IGnorerouting = .FALSE.
   IGnorequality = .FALSE.
   INertdamping = NO_DAMPING !InertDampingWords, w_PARTIAL, w_FULL
   NOrmalflowltd = SLOPE !NormalFlowType !0, means NO

   !set routing step size in seconds
   WEtstep = 900 ! Runoff wet time step (secs)
   DRystep = 3600 ! Runoff dry time step (secs)
   !RouteStep       = 300.0            ! Routing time step (secs)
   ROutestep = 20.0 !<-- change here
   REportstep = 900 ! Reporting time step (secs)
   STartdrydays = 0.0 ! Antecedent dry days, DRY_DAYS

   FOrcemaineqn = D_W !ForceMainType

   LInkoffsets = DEPTH_OFFSET !OffsetType

   COmpatibility = SWMM5
   !RouteStep is set to 5 minutes in setDefault()
   !LengtheningStep = MAX(0.0, RouteStep) !if 0, then no lengthening of conduit for DW routing

   ! --- safety factor applied to variable time step estimates under
   !     dynamic wave flow routing (value of 0 indicates that variable
   !     time step option not used)
   COurantfactor = 0.0 !variable time step option not used, needs to be >= 0.0 and <= 2.0

   ! --- minimum surface area (ft2 or sq. meters) associated with nodes
   !     under dynamic wave flow routing
   MInsurfarea = 0.0

   !minimum conduit slope, needs to be >= 0.0 and < 1; SWMM input file enters %
   MInslope = 0 !0.05

   TMpdir = "C:\Temp"

   !the following settings are from link->link_readXsectParams(toks, ntoks)
   !supposed to be read from input files, but we will specify here as pertinent

   DO j = 1, NCOND
      !assume each conduit has only one barrels
      COnduit(ARrlink(j)%subindex)%barrels = 1
      !--- assume link is not a culvert    !(5.0.014 - LR)
      ARrlink(j)%xsect%culvertcode = 0
   END DO

   !Turn on WQ flag
   !Input concentration (1 number per node)
   !no buildup and no washoff from land

   !
   ! construct external inflow to each node in the network
   !
   !distribute flow to all nodes except the outlet
   !assume last node is always the outlet
   !    allocate(inflows(NNODE))
   !    if (allocated(inflows)) then
   !    end if
   !    INVOL = 100.0 !cfs in flow in the first upstream node
   !    disFrac = (/0.5, 0.5/)
   !
   ALLOCATE(OTsers(3))
   DO j = 1, 3
      OTsers(j)%datatype = E_TSERIES
      ALLOCATE(OTsers(j)%odates(5))
      ALLOCATE(OTsers(j)%ovalues(5))
      IF (associated(OTsers(j)%odates) .AND. associated(OTsers(j)%ovalues)) THEN
         OTsers(j)%odates(1) = STartdate + STarttime
         OTsers(j)%odates(2) = OTsers(j)%odates(1) + 0.25 / 24.0
         OTsers(j)%odates(3) = OTsers(j)%odates(1) + 3.00 / 24.0
         OTsers(j)%odates(4) = OTsers(j)%odates(1) + 3.25 / 24.0
         OTsers(j)%odates(5) = OTsers(j)%odates(1) + 12.0 / 24.0
         OTsers(j)%ovalues(1) = 0.0
         OTsers(j)%ovalues(4) = 0.0
         OTsers(j)%ovalues(5) = 0.0

         SELECT CASE (j)
         CASE (1)
            OTsers(j)%ovalues(2) = 40.0
            OTsers(j)%ovalues(3) = 40.0
         CASE (2)
            OTsers(j)%ovalues(2) = 45.0
            OTsers(j)%ovalues(3) = 45.0
         CASE (3)
            OTsers(j)%ovalues(2) = 50.0
            OTsers(j)%ovalues(3) = 50.0
         END SELECT
      END IF
   END DO

   DO j = 1, NNODE - 1
      inflows(j)%param = -1 !flow
      inflows(j)%datatype = FLOW_INFLOW !or EXTERNAL_INFLOW, user-supplied external inflow
      !inflows(J)%tseries = J
      SELECT CASE (j)
      CASE (1)
         inflows(j)%TSeries = 2
      CASE (3)
         inflows(j)%TSeries = 3
      CASE (5)
         inflows(j)%TSeries = 1
      CASE DEFAULT
         inflows(j)%TSeries = -1
      END SELECT
      inflows(j)%basepat = 1
      inflows(j)%cfactor = 1.0
      inflows(j)%sfactor = 1.0
      inflows(j)%baseline = 0.0
      NULLIFY(inflows(j)%next)
      IF (j == 1 .OR. j == 3 .OR. j == 5) THEN
         NOde(j)%extinflow => inflows(j)
      ELSE
         NULLIFY(NOde(j)%extinflow)
      END IF
   END DO

   !********* WQ **********
   !--- extract pollutant name & units (landuse ->landuse_readPollutParams)
   !--- set defaults for snow only flag & co-pollut. parameters
   !
   !  Data format is:
   !   ID cUnits cRain cGW cRDII kDecay (snowOnly coPollut coFrac cDWF)         //(5.0.017 - LR)

   lsnowflag = .FALSE. !0, NO; 1, YES (Snow Only)
   lcopollut = -1
   lcofrac = 0.0
   lcdwf = 0.0 !(5.0.017 - LR)

   ! --- save values for pollutant object
   POllut(1)%id = "TSS" !id
   POllut(1)%units = 1 !k 1 MG, 2 UG, 3 COUNT
   IF (POllut(1)%units == MG) THEN
      POllut(1)%mcf = ucf(MASS)
   ELSE IF (POllut(1)%units == UG) THEN
      POllut(1)%mcf = ucf(MASS) / 1000.0
   ELSE
      POllut(1)%mcf = 1.0
   END IF
   POllut(1)%pptconcen = 0.0 !x(0) Rain Concen.
   POllut(1)%gwconcen = 0.0 !x(1) GW Concen.
   POllut(1)%rdiiconcen = 10.0 !x(2) I&I Concen.
   POllut(1)%kdecay = 0.0 / SECPERDAY !x(3)/SECperDAY Decay Coeff.
   POllut(1)%snowonly = lsnowflag
   POllut(1)%copollut = INT(lcopollut, KIND=KIND(POllut(1)%copollut))
   POllut(1)%cofraction = lcofrac
   POllut(1)%dwfconcen = lcdwf !(5.0.017 - LR)

   !Assign timeseries
   ALLOCATE(OTserswq(3))
   DO j = 1, 3
      OTserswq(j)%datatype = E_TSERIES
      ALLOCATE(OTserswq(j)%odates(5))
      ALLOCATE(OTserswq(j)%ovalues(5))
      IF (associated(OTserswq(j)%odates) .AND. associated(OTserswq(j)%ovalues)) THEN

         OTserswq(j)%odates(1) = STartdate + STarttime
         OTserswq(j)%odates(2) = OTserswq(j)%odates(1) + 0.25 / 24.0
         OTserswq(j)%odates(3) = OTserswq(j)%odates(1) + 3.00 / 24.0
         OTserswq(j)%odates(4) = OTserswq(j)%odates(1) + 3.25 / 24.0
         OTserswq(j)%odates(5) = OTserswq(j)%odates(1) + 12.0 / 24.0

         OTserswq(j)%ovalues(4) = 0.0
         OTserswq(j)%ovalues(5) = 0.0

         SELECT CASE (j)
         CASE (1) !TSS80408
            OTserswq(j)%ovalues(1) = 10.0
            OTserswq(j)%ovalues(2) = 50.0
            OTserswq(j)%ovalues(3) = 50.0
         CASE (2) !TSS82309
            OTserswq(j)%ovalues(1) = 5.0
            OTserswq(j)%ovalues(2) = 0.0
            OTserswq(j)%ovalues(3) = 0.0
         CASE (3) !TSS81009
            OTserswq(j)%ovalues(1) = 15.0
            OTserswq(j)%ovalues(2) = 0.0
            OTserswq(j)%ovalues(3) = 0.0
         END SELECT
      END IF
   END DO

   DO j = 1, NNODE - 1
      inflowswq(j)%param = 1 !0 !-1 flow; >=0 for WQ constituent
      inflowswq(j)%datatype = CONCEN_INFLOW !FLOW_INFLOW user-supplied external inflow
      !inflowsWQ(J)%tseries = J
      SELECT CASE (j)
      CASE (1)
         inflowswq(j)%TSeries = 1
      CASE (3)
         inflowswq(j)%TSeries = 3
      CASE (5)
         inflowswq(j)%TSeries = 2
      CASE DEFAULT
         inflowswq(j)%TSeries = -1
      END SELECT
      inflowswq(j)%basepat = -1 !<0 no pattern
      inflowswq(j)%cfactor = 1.0
      inflowswq(j)%sfactor = 1.0
      inflowswq(j)%baseline = 0.0
      NULLIFY(inflowswq(j)%next)
      IF (j/=1 .AND. j/=3 .AND. j/=5) THEN
         NULLIFY(NOde(j)%extinflow)
      ELSE IF (associated(NOde(j)%extinflow)) THEN
         inflowswq(j)%next => NOde(j)%extinflow
         NOde(j)%extinflow => inflowswq(j)
      ELSE
         NOde(j)%extinflow => inflowswq(j)
      END IF
   END DO

   !********* WQ **********

   !      NTS = DELTS/DTS
   !      DO 100 ITS = 1,NTS
   !         call dynwave_execute(links,DTS)
   ! 100  CONTINUE

   !      call project_validate !in project.f95, ensure all is well before try running
   !      if (ErrorCode == 0) IsOpenFlag = .true.
   !
   !      lErrorCode = swmm_start(.true.)
   !      if (ErrorCode /= 0) stop

   lerrorcode = swmm_run("", "", "", messu, datim)

   !The resulting nodes' and links' flow, depth, and volume outputs are
   !saved in the onodes array and olinks array.
   !Each element of the onodes or olinks array has 4 arrays, oflow, odepth, ovolume, and oQual1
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
   !             if you want to see the pollutant of 3rd conduit at reporting step number 3, access
   ! it as below
   !  olinks(3)%oQual1(3)

   !      do J=1, OutputSize
   !         write(*,*) TSDateTime(J), ",", TSOutletVals(J)
   !         write(*,*) TSDateTime(J), ",", onodes(1)%oflow(J), ",", onodes(2)%odepth(J), ",",
   ! onodes(3)%ovolume(J)
   !         write(*,*) TSDateTime(J), ",", olinks(1)%oflow(J), ",", olinks(2)%odepth(J), ",",
   ! olinks(1)%ovolume(J)
   !      end do
   OPEN(8, FILE="swmm5fout.txt", STATUS="replace")
   WRITE(8, *) "****************************"
   WRITE(8, *) "*      Node Outputs        *"
   WRITE(8, *) "****************************"
   IF (NObjects(E_POLLUT) == 0) THEN
      WRITE(8, "(1A5,1A15,3A20)") "Node", "Date", "Flow(cfs)", "Depth(ft)", "Volume(ft3)"
   ELSE
      WRITE(8, "(1A5,1A15,4A20)") "Node", "Date", "Flow(cfs)", "Depth(ft)", "Volume(ft3)", &
            &"Qual(mg/l)"
   END IF

   DO ln = 1, NNODE
      DO j = 1, OUtputsize
         IF (TSdatetime(j) > 0.0 .OR. ONodes(ln)%oflow(j) > 0.0 .OR. ONodes(ln)%odepth(j) > 0.0 &
               .OR. &
               & ONodes(ln)%ovolume(j) > 0.0) THEN
            IF (NObjects(E_POLLUT) == 0) THEN
               WRITE(8, "(1I5,1F15.5,3F20.5)") ln, TSdatetime(j), ONodes(ln)%oflow(j), ONodes(ln) &
                     & %odepth(j), ONodes(ln)%ovolume(j)
            ELSE
               WRITE(8, "(1I5,1F15.5,4F20.5)") ln, TSdatetime(j), ONodes(ln)%oflow(j), ONodes(ln) &
                     & %odepth(j), ONodes(ln)%ovolume(j), ONodes(ln)%oqual1(j)
            END IF
         END IF
      END DO
   END DO
   WRITE(8, *) ""
   WRITE(8, *) "***** More Node Output lastDepth(ft), lastLatFlow(cfs), lastVolume(ft3) *****"
   WRITE(8, "(1A5,3A15)") "Link", "lastDepth", "lastLatFlow", "lastVolume"
   DO ln = 1, NNODE
      WRITE(8, "(1I5,3F15.5)") ln, ONodes(ln)%lastdepth, ONodes(ln)%lastlatflow, ONodes(ln) &
            & %lastvolume
   END DO
   WRITE(8, *) ""
   WRITE(8, *) "****************************"
   WRITE(8, *) "*      Link Outputs        *"
   WRITE(8, *) "****************************"
   IF (NObjects(E_POLLUT) == 0) THEN
      WRITE(8, "(1A5,1A15,3A20)") "Link", "Date", "Flow(cfs)", "Depth(ft)", "Volume(ft3)"
   ELSE
      WRITE(8, "(1A5,1A15,4A20)") "Link", "Date", "Flow(cfs)", "Depth(ft)", "Volume(ft3)", &
            &"Qual(mg/l)"
   END IF
   DO ln = 1, NCOND
      DO j = 1, OUtputsize
         IF (TSdatetime(j) > 0 .OR. OLinks(ln)%oflow(j) > 0 .OR. OLinks(ln)%odepth(j) > 0 .OR. &
               & OLinks(ln)%ovolume(j) > 0) THEN
            IF (NObjects(E_POLLUT) == 0) THEN
               WRITE(8, "(1I5,1F15.5,3F20.5)") ln, TSdatetime(j), OLinks(ln)%oflow(j), OLinks(ln) &
                     & %odepth(j), OLinks(ln)%ovolume(j)
            ELSE
               WRITE(8, "(1I5,1F15.5,4F20.5)") ln, TSdatetime(j), OLinks(ln)%oflow(j), OLinks(ln) &
                     & %odepth(j), OLinks(ln)%ovolume(j), OLinks(ln)%oqual1(j)
            END IF
         END IF
      END DO
   END DO
   WRITE(8, *) ""
   WRITE(8, *) "***** More Link Output lastDepth(ft), lastFlow(cfs), lastVolume(ft3)," // &
         &" lastSetting *****"
   WRITE(8, "(1A5,3A15,1A15)") "Link", "lastDepth", "lastFlow", "lastVolume", "lastSetting"
   DO ln = 1, NCOND
      WRITE(8, "(1I5,3F15.5,1F15.0)") ln, OLinks(ln)%lastdepth, OLinks(ln)%lastflow, OLinks(ln) &
            & %lastvolume, OLinks(ln)%lastsetting
   END DO
   WRITE(8, *) ""
   WRITE(8, *) &
         &"***** Conduits Output upstream (q1) & downstream (q2) flows per barrel (cfs) ******"
   WRITE(8, "(1A5,2A15)") "Link", "q1", "q2"
   DO ln = 1, NCOND
      IF (ARrlink(j)%datatype == E_CONDUIT) THEN
         k = ARrlink(j)%subindex
         WRITE(8, "(1I5,2F15.5)") ln, COnduit(k)%q1, COnduit(k)%q2
      END IF
   END DO

   CLOSE(8)
   CALL output_close
   STOP
   !
   !     have to figure out how to get the output back here
   !      O = OS
   !      RO = ROS
   !      VOL = VOLT
   !      OVOL = 0.0
   !      ROVOL = OVOL
END SUBROUTINE tongmain
