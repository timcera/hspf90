!=============================================================================
SUBROUTINE project_open(F1, F2, F3)
   !
   !  Input:   f1 = pointer to name of input file
   !           f2 = pointer to name of report file
   !           f3 = pointer to name of binary output file
   !  Output:  none
   !  Purpose: opens a new SWMM project.
   !
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: F1
   CHARACTER(*), INTENT(IN) :: F2
   CHARACTER(*), INTENT(IN) :: F3
   EXTERNAL initpointers, openfiles, setdefaults
   !
   ! End of declarations
   !

   CALL initpointers
   CALL setdefaults
   CALL openfiles(F1, F2, F3)
END SUBROUTINE project_open


!=============================================================================
SUBROUTINE initpointers
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: assigns NULL to all dynamic arrays for a new project.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: stat
   !
   ! End of declarations
   !
   DEALLOCATE(GAge, stat=stat)

   DEALLOCATE(SUbcatch, stat=stat)
   DEALLOCATE(NOde, stat=stat)
   DEALLOCATE(OUtfall, stat=stat)
   DEALLOCATE(DIvider, stat=stat)
   DEALLOCATE(STorage, stat=stat)
   DEALLOCATE(ARrlink, stat=stat)
   DEALLOCATE(COnduit, stat=stat)
   DEALLOCATE(PUmp, stat=stat)
   DEALLOCATE(ORifice, stat=stat)
   DEALLOCATE(WEir, stat=stat)
   DEALLOCATE(OUtlet, stat=stat)
   DEALLOCATE(POllut, stat=stat)
   DEALLOCATE(LAnduse, stat=stat)
   DEALLOCATE(PAttern, stat=stat)
   DEALLOCATE(CUrve, stat=stat)
   DEALLOCATE(TSeries, stat=stat)
   DEALLOCATE(TRansect, stat=stat)
   DEALLOCATE(SHape, stat=stat) !(5.0.010 - LR)
   !   deallocate( HortInfil , stat=stat)               !(5.0.019 - LR)
   !   deallocate( GAInfil   , stat=stat)               !(5.0.019 - LR)
   !   deallocate( CNInfil   , stat=stat)               !(5.0.019 - LR)
   DEALLOCATE(AQuifer, stat=stat)
   DEALLOCATE(UNithyd, stat=stat)
   DEALLOCATE(SNowmelt, stat=stat)
   !    MemPoolAllocated = FALSE
END SUBROUTINE initpointers


!=============================================================================
SUBROUTINE setdefaults
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: assigns default values to project variables.
   !
   USE consts
   USE enums
   USE headers
   USE moddatetime
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   !
   ! End of declarations
   !

   ! Project title & temp. file path
   DO i = 1, MAXTITLE
      TItle(i) = ""
   END DO
   TMpdir = ""

   ! Interface files
   FRain%mode = SCRATCH_FILE ! Use scratch rainfall file
   FClimate%mode = NO_FILE
   FRunoff%mode = NO_FILE
   FRdii%mode = NO_FILE
   FHotstart1%mode = NO_FILE
   FHotstart2%mode = NO_FILE
   FInflows%mode = NO_FILE
   FOutflows%mode = NO_FILE
   FRain%filehandle = -1
   FClimate%filehandle = -1
   FRunoff%filehandle = -1
   FRdii%filehandle = -1
   FHotstart1%filehandle = -1
   FHotstart2%filehandle = -1
   FInflows%filehandle = -1
   FOutflows%filehandle = -1
   FOut%filehandle = -1
   FOut%mode = NO_FILE

   ! Analysis options
   UNitsystem = US ! US unit system
   FLowunits = CFS ! CFS flow units
   !InfilModel      = HORTON           ! Horton infiltration method
   ROutemodel = DW ! Dyn wave flow routing method
   ALlowponding = .FALSE. ! No ponding at nodes
   INertdamping = SOME ! Partial inertial damping
   NOrmalflowltd = BOTH ! Default normal flow limitation       !(5.0.010 - LR)
   FOrcemaineqn = H_W ! Hazen-Williams eqn. for force mains  !(5.0.010 - LR)
   LInkoffsets = DEPTH_OFFSET ! Use depth for link offsets           !(5.0.012 - LR)
   LEngtheningstep = 0 ! No lengthening of conduits
   COurantfactor = 0.0 ! No variable time step
   MInsurfarea = 0.0 ! Use default min. nodal surface area
   SKipsteadystate = .FALSE. ! Do flow routing in steady state periods
   IGnorerainfall = .FALSE. ! Analyze rainfall/runoff
   IGnoresnowmelt = .FALSE. ! Analyze snowmelt                     !(5.0.014 - LR)
   IGnoregwater = .FALSE. ! Analyze groundwater                  !(5.0.014 - LR)
   IGnorerouting = .FALSE. ! Analyze flow routing                 !(5.0.014 - LR)
   IGnorequality = .FALSE. ! Analyze water quality                !(5.0.014 - LR)
   WEtstep = 300 ! Runoff wet time step (secs)
   DRystep = 3600 ! Runoff dry time step (secs)
   ROutestep = 300.0 ! Routing time step (secs)
   REportstep = 900 ! Reporting time step (secs)
   STartdrydays = 0.0 ! Antecedent dry days

   ! Deprecated options                                                       !(5.0.010 - LR)
   SLopeweighting = .TRUE. ! Use slope weighting                  !(5.0.010 - LR)
   COmpatibility = SWMM4 ! Use SWMM 4 up/dn weighting method    !(5.0.010 - LR)

   ! Starting & ending date/time
   STartdate = datetime_encodedate(2004, 1, 1)
   STarttime = datetime_encodetime(0, 0, 0)
   STartdatetime = STartdate + STarttime
   ENddate = STartdate
   ENdtime = 0.0 !(5.0.012 - LR)
   REportstartdate = NO_DATE
   REportstarttime = NO_DATE
   SWeepstart = 1
   SWeepend = 365

   ! Reporting options
   RPtflags%input = .FALSE.
   RPtflags%continuity = .TRUE.
   RPtflags%flowstats = .TRUE.
   RPtflags%controls = .FALSE.
   RPtflags%subcatchments = 0 !.FALSE.
   RPtflags%nodes = 0 !.FALSE.
   RPtflags%links = 0 !.FALSE.
   RPtflags%nodestats = .FALSE.

   ! Temperature data
   TEmp%datasource = NO_TEMP
   TEmp%TSeries = -1
   TEmp%ta = 70.0
   TEmp%elev = 0.0
   TEmp%anglat = 40.0
   TEmp%dtlong = 0.0
   TEmp%tmax = MISSING

   ! Wind speed data
   WInd%datatype = MONTHLY_WIND
   DO i = 1, 12
      WInd%aws(i) = 0.0
   END DO
   ! Snowmelt parameters
   SNow%snotmp = 34.0
   SNow%tipm = 0.5
   SNow%rnm = 0.6

   ! Snow areal depletion curves for pervious and impervious surfaces
   DO i = 1, 2
      DO j = 1, 10
         SNow%adc(i, j) = 1.0
      END DO
   END DO

   ! Evaporation rates
   EVap%datatype = CONSTANT_EVAP
   DO i = 1, 12
      EVap%monthlyevap(i) = 0.0
      EVap%pancoeff(i) = 1.0
   END DO
   EVap%recoverypattern = -1 !(5.0.014 - LR)
   EVap%recoveryfactor = 1.0 !(5.0.014 - LR)
   EVap%TSeries = -1 !(5.0.019 - LR)
   EVap%DRYONLY = .FALSE. !(5.0.019 - LR)
END SUBROUTINE setdefaults


!=============================================================================
SUBROUTINE openfiles(F1, F2, F3)
   !
   !  Input:   f1 = name of input file
   !           f2 = name of report file
   !           f3 = name of binary output file
   !  Output:  none
   !  Purpose: opens a project's input and report files.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(MAXFNAME), INTENT(IN) :: F1
   CHARACTER(MAXFNAME), INTENT(IN) :: F2
   CHARACTER(MAXFNAME), INTENT(IN) :: F3
   !
   ! Local variable declarations
   !
   INTEGER :: errcode
   !
   ! End of declarations
   !

   ! --- initialize file pointers to NULL
   FInp%filehandle = -1
   FRpt%filehandle = -1
   FOut%filehandle = -1

   ! --- save file names
   FInp%name = F1
   FRpt%name = F2
   FOut%name = F3

   ! --- check that file names are not identical
   IF (F1 == F2 .OR. F1 == F3 .OR. F2 == F3) THEN
      !call writecon(FMT11)
      ERrorcode = ERR_FILE_NAME
      RETURN
   END IF

   ! --- open input and report files
   OPEN(8, FILE=F1, IOSTAT=errcode)
   IF (errcode > 0) THEN !opening error
      !call writecon(FMT12)
      !call writecon(f1)
      ERrorcode = ERR_INP_FILE
      RETURN
   END IF
   OPEN(9, FILE=F2, STATUS="replace", IOSTAT=errcode)
   IF (errcode > 0) THEN
      !call writecon(FMT13)
      ERrorcode = ERR_RPT_FILE
      RETURN
   END IF
END SUBROUTINE openfiles


!=============================================================================

SUBROUTINE project_readinput()
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: retrieves project data from input file.
   !

   USE consts
   USE enums
   USE headers
   USE report
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! End of declarations
   !
   ! --- create hash tables for fast retrieval of objects by ID names
   !    createHashTables()

   ! --- count number of objects in input file and create them
   !    input_countObjects()
   !    createObjects()

   ! --- read project data from input file
   !    input_readData()
   !    if ( ErrorCode ) return

   ! --- establish starting & ending date/time
   STartdatetime = STartdate + STarttime
   ENddatetime = ENddate + ENdtime
   REportstart = REportstartdate + REportstarttime
   REportstart = max(REportstart, STartdatetime)

   ! --- check for valid starting & ending date/times
   IF (ENddatetime <= STartdatetime) THEN
      CALL report_writeerrormsg(ERR_START_DATE, "")
   ELSE IF (ENddatetime <= REportstart) THEN
      CALL report_writeerrormsg(ERR_REPORT_DATE, "")
   ELSE
      ! --- compute total duration of simulation in milliseconds
      !     (add on 1 msec to account for any roundoff)
      TOtalduration = (ENddatetime - STartdatetime) * MSECPERDAY
      TOtalduration = TOtalduration + 1.0

      ! --- reporting step must be <= total duration
      IF (REportstep * 1.0 > TOtalduration / 1000.0) REportstep = int(TOtalduration / 1000.0)
      IF (REportstep * 1.0 < ROutestep) CALL report_writeerrormsg(ERR_REPORT_STEP, "")
   END IF
END SUBROUTINE project_readinput


!=============================================================================

!!  This function was significantly modified for release 5.0.018.  !!      !(5.0.018 - LR)

SUBROUTINE project_validate()
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: checks validity of project data.
   !

   USE headers
   USE modlink
   USE report
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: err, i, j
   EXTERNAL node_validate
   !
   ! End of declarations
   !
   !real(kind=dp) :: table_validate
   ! --- validate Curves and TimeSeries
   DO i = 1, NObjects(E_CURVE)
      !err = table_validate(Curve(i))
      IF (err/=0) CALL report_writeerrormsg(ERR_CURVE_SEQUENCE, CUrve(i)%id)
   END DO
   DO i = 1, NObjects(E_TSERIES)
      !err = table_validate(Tseries(i))
      !if ( err /= 0 ) call report_writeTseriesErrorMsg(Tseries(i))
   END DO

   ! --- validate hydrology objects
   !     (NOTE: order is important !!!!)                                     !(5.0.019 - LR)
   !climate_validate()
   !lid_validate()                                                            !(5.0.019 - LR)
   IF (NObjects(E_SNOWMELT) == 0) IGnoresnowmelt = .TRUE. !(5.0.019 - LR)
   IF (NObjects(E_AQUIFER) == 0) IGnoregwater = .TRUE. !(5.0.019 - LR)
   DO i = 1, NObjects(E_GAGE)
      !call gage_validate(i)
   END DO
   DO i = 1, NObjects(E_AQUIFER)
      !call gwater_validateAquifer(i)
   END DO
   DO i = 1, NObjects(E_SUBCATCH)
      !call subcatch_validate(i)
   END DO
   DO i = 1, NObjects(E_SNOWMELT)
      !call snow_validateSnowmelt(i)
   END DO

   ! --- compute geometry tables for each shape curve
   j = 0
   DO i = 1, NObjects(E_CURVE)
      IF (CUrve(i)%curvetype == SHAPE_CURVE) THEN
         CUrve(i)%refersto = INT(j, KIND=KIND(CUrve(i)%refersto))
         SHape(j)%CUrve = INT(i, KIND=KIND(SHape(j)%CUrve))
         !            if ( .not. shape_validate(Shape(j), Curve(i))) &
         !               &call report_writeErrorMsg(ERR_CURVE_SEQUENCE, Curve(i)%ID)
         j = j + 1
      END IF
   END DO

   ! --- validate links before nodes, since the latter can
   !     result in adjustment of node depths
   DO i = 1, NObjects(E_NODE)
      NOde(i)%olddepth = NOde(i)%fulldepth
   END DO
   DO i = 1, NObjects(LINK)
      CALL link_validate(i)
   END DO
   DO i = 1, NObjects(E_NODE)
      CALL node_validate(i)
   END DO

   ! --- adjust time steps if necessary
   IF (DRystep < WEtstep) THEN
      CALL report_writewarningmsg(WARN06, "")
      DRystep = WEtstep
   END IF
   IF (ROutestep > WEtstep) THEN
      CALL report_writewarningmsg(WARN07, "")
      ROutestep = WEtstep
   END IF

   ! --- adjust individual reporting flags to match global reporting flag
   IF (RPtflags%subcatchments == E_ALL) THEN
      DO i = 1, NObjects(E_SUBCATCH)
         SUbcatch(i)%rptflag = .TRUE.
      END DO
   END IF
   IF (RPtflags%nodes == E_ALL) THEN
      DO i = 1, NObjects(E_NODE)
         NOde(i)%rptflag = .TRUE.
      END DO
   END IF
   IF (RPtflags%links == E_ALL) THEN
      DO i = 1, NObjects(LINK)
         ARrlink(i)%rptflag = .TRUE.
      END DO
   END IF
END SUBROUTINE project_validate


!=============================================================================

FUNCTION project_addobject(Objtype, Id, N)
   !
   !  Input:   objtype = object type
   !           id   = object ID string
   !           n    = object index
   !  Output:  returns 0 if object already added, 1 if not, -1 if hashing fails
   !  Purpose: adds an object ID to a hash table
   !

   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: project_addobject
   INTEGER, INTENT(IN) :: Objtype
   CHARACTER(*), INTENT(IN) :: Id
   INTEGER, INTENT(IN) :: N
   !
   ! End of declarations
   !
   !    integer :: HTinsert
   !    type(HTtable) :: Htable
   !    ! --- do nothing if object already placed in hash table
   !    if ( project_findObject(objtype, id) >= 0 ) then
   !        project_addObject = 0
   !        return
   !    end if
   !
   !    ! --- use memory from the hash tables' common memory pool to store
   !    !     a copy of the object's ID string
   !    strlen = len(id) + 1
   !    newID = id
   !
   !    ! --- insert object's ID into the hash table for that type of object
   !    mresult = HTinsert(Htable(objtype), newID, n)
   !    if ( mresult == 0 ) mresult = -1
   !    project_addObject = mresult
END FUNCTION project_addobject


!=============================================================================

SUBROUTINE createobjects()
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: allocates memory for project's objects.
   !
   !  NOTE: number of each type of object has already been determined in
   !        project_readInput().
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: j
   !
   ! End of declarations
   !

   ! --- allocate memory for each category of object
   IF (ERrorcode/=0) RETURN
   ALLOCATE(GAge(NObjects(E_GAGE)))
   !   allocate(Subcatch(Nobjects(SUBCATCH)))
   ALLOCATE(NOde(NObjects(E_NODE)))
   ALLOCATE(OUtfall(NNodes(E_OUTFALL)))
   !   allocate(Divider(Nnodes(DIVIDER)))
   !   allocate(Storage(Nnodes(STORAGE)))
   ALLOCATE(ARrlink(NObjects(LINK)))
   ALLOCATE(COnduit(NLinks(E_CONDUIT)))
   !   allocate(Pump(Nlinks(PUMP)))
   !    allocate(Orifice(Nlinks(ORIFICE)))
   ALLOCATE(ORifice(20))
   ALLOCATE(WEir(20))
   !   allocate(Weir(Nlinks(WEIR)))
   !   allocate(Outlet(Nlinks(OUTLET)))
   ALLOCATE(POllut(NObjects(E_POLLUT)))
   !   allocate(Landuse(Nobjects(LANDUSE)))
   !   allocate(Pattern(Nobjects(TIMEPATTERN)))
   !   allocate(Curve(Nobjects(CURVE)))
   !   allocate(Tseries(Nobjects(TSERIES)))
   !   allocate(Aquifer(Nobjects(AQUIFER)))
   !   allocate(UnitHyd(Nobjects(UNITHYD)))
   !   allocate(Snowmelt(Nobjects(SNOWMELT)))
   !   allocate(Shape(Nobjects(SHAPE)))

   ! --- create LID objects                                                  !(5.0.019 - LR)
   !lid_create(Nobjects(LID), Nobjects(SUBCATCH))                             !(5.0.019 - LR)

   ! --- create control rules
   !ErrorCode = controls_create(Nobjects(CONTROL))
   !if ( ErrorCode ) return

   ! --- create cross section transects
   !   ErrorCode = transect_create(Nobjects(TRANSECT))
   !   if ( ErrorCode ) return

   ! --- allocate memory for infiltration data
   !infil_create(Nobjects(SUBCATCH), InfilModel)                              !(5.0.019 - LR)

   ! --- allocate memory for water quality state variables
   !in fortran, it is not standard conforming to have allocatable in a derived type
   !so, just assume there are 6 pollutants, which is probably enough
   !so, the following is not needed
   !    if (Nobjects(E_POLLUT) > 0) then
   !       do j = 1, Nobjects(E_SUBCATCH)
   !           allocate(Subcatch(j)%initBuildup(Nobjects(E_POLLUT)))
   !           allocate(Subcatch(j)%oldQual(Nobjects(E_POLLUT)))
   !           allocate(Subcatch(j)%newQual(Nobjects(E_POLLUT)))
   !           allocate(Subcatch(j)%pondedQual(Nobjects(E_POLLUT)))
   !           allocate(Subcatch(j)%totalLoad(Nobjects(E_POLLUT)))
   !       end do
   !   end if
   DO j = 1, NObjects(E_NODE)
      !       if (Nobjects(E_POLLUT) > 0) then
      !           allocate(Node(j)%oldQual(Nobjects(E_POLLUT)))
      !           allocate(Node(j)%newQual(Nobjects(E_POLLUT)))
      !       end if

      !Node(j).wStored = (double *) calloc(Nobjects(E_POLLUT), sizeof(double)) !(5.0.018 - LR)

      NULLIFY(NOde(j)%extinflow)
      NULLIFY(NOde(j)%dwfinflow)
      NULLIFY(NOde(j)%rdiiinflow)
      NULLIFY(NOde(j)%treatment)
   END DO
   !   if (Nobjects(E_POLLUT) > 0) then
   !       do j =1, Nobjects(LINK)
   !           allocate(arrLink(j)%oldQual(Nobjects(E_POLLUT)))
   !           allocate(arrLink(j)%newQual(Nobjects(E_POLLUT)))
   !       end do
   !   end if

   !   ! --- allocate memory for land use buildup/washoff functions
   !   for (j = 0 j < Nobjects(LANDUSE) j++)
   !   {
   !       Landuse(j).buildupFunc =
   !           (TBuildup *) calloc(Nobjects(E_POLLUT), sizeof(TBuildup))
   !       Landuse(j).washoffFunc =
   !           (TWashoff *) calloc(Nobjects(E_POLLUT), sizeof(TWashoff))
   !   }

   ! --- allocate memory for subcatchment landuse factors
   !   for (j = 0 j < Nobjects(SUBCATCH) j++)
   !   {
   !       Subcatch(j).landFactor =
   !           (TLandFactor *) calloc(Nobjects(LANDUSE), sizeof(TLandFactor))
   !       for (k = 0 k < Nobjects(LANDUSE) k++)
   !       {
   !           Subcatch(j).landFactor(k).buildup =
   !               (double *) calloc(Nobjects(E_POLLUT), sizeof(double))
   !       }
   !   }

   ! --- initialize buildup & washoff functions
   !   for (j = 0 j < Nobjects(LANDUSE) j++)
   !   {
   !       for (k = 0 k < Nobjects(E_POLLUT) k++)
   !       {
   !           Landuse(j).buildupFunc(k).funcType = NO_BUILDUP
   !           Landuse(j).buildupFunc(k).normalizer = PER_AREA
   !           Landuse(j).washoffFunc(k).funcType = NO_WASHOFF
   !       }
   !   }

   ! --- initialize rain gage properties
   DO j = 1, NObjects(E_GAGE)
      GAge(j)%TSeries = -1
      GAge(j)%fname = ""
   END DO

   ! --- initialize subcatchment properties
   !   for (j = 0 j < Nobjects(SUBCATCH) j++)
   !   {
   !       Subcatch(j).outSubcatch = -1
   !       Subcatch(j).outNode     = -1
   !       Subcatch(j).infil       = -1
   !       Subcatch(j).groundwater = NULL
   !       Subcatch(j).snowpack    = NULL
   !       Subcatch(j).lidArea     = 0.0                                         !(5.0.019 - LR)
   !       for (k = 0 k < Nobjects(E_POLLUT) k++)
   !       {
   !           Subcatch(j).initBuildup(k) = 0.0
   !       }
   !   }

   ! --- initialize RDII unit hydrograph properties
   !   for ( j = 0 j < Nobjects(UNITHYD) j++ ) rdii_initUnitHyd(j)

   ! --- initialize snowmelt properties
   !   for ( j = 0 j < Nobjects(SNOWMELT) j++ ) snow_initSnowmelt(j)

   ! --- initialize storage node properties                                  !(5.0.015 - LR)
   !   for (j = 0 j < Nnodes(STORAGE) j++) Storage(j).infil = NULL             !(5.0.015 - LR)

   ! --- initialize link properties
   DO j = 1, NObjects(LINK)
      ARrlink(j)%xsect%datatype = -1
      ARrlink(j)%clossinlet = 0.0
      ARrlink(j)%clossoutlet = 0.0
      ARrlink(j)%clossavg = 0.0
      ARrlink(j)%hasflapgate = .FALSE.
   END DO
   !   for (j = 0 j < Nlinks(PUMP) j++) Pump(j).pumpCurve  = -1

   ! --- initialize reporting flags
   !   for (j = 0 j < Nobjects(SUBCATCH) j++) Subcatch(j).rptFlag = .FALSE.
   DO j = 1, NObjects(E_NODE)
      NOde(j)%rptflag = .FALSE.
   END DO
   DO j = 1, NObjects(LINK)
      ARrlink(j)%rptflag = .FALSE.
   END DO

   !  --- initialize curves, time series, and time patterns
   !   for (j = 0 j < Nobjects(CURVE) j++)   table_init(&Curve(j))
   !   for (j = 0 j < Nobjects(TSERIES) j++) table_init(&Tseries(j))
   !   for (j = 0 j < Nobjects(TIMEPATTERN) j++) inflow_initDwfPattern(j)
END SUBROUTINE createobjects


!=============================================================================

SUBROUTINE deleteobjects()
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: frees memory allocated for a project's objects.
   !
   !  NOTE: care is taken to first free objects that are properties of another
   !        object before the latter is freed (e.g., we must free a
   !        subcatchment's land use factors before freeing the subcatchment).
   !

   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)

   ! --- free memory for landuse factors & groundwater
   !   if ( Subcatch ) for (j = 0 j < Nobjects(SUBCATCH) j++)
   !   {
   !       for (k = 0 k < Nobjects(LANDUSE) k++)
   !       {
   !           FREE(Subcatch(j).landFactor(k).buildup)
   !       }
   !       FREE(Subcatch(j).landFactor)
   !       FREE(Subcatch(j).groundwater)
   !       FREE(Subcatch(j).snowpack)                                            !(5.0.015 - LR)
   !   }

   ! --- free memory for buildup/washoff functions
   !   if ( Landuse ) for (j = 0 j < Nobjects(LANDUSE) j++)
   !   {
   !       FREE(Landuse(j).buildupFunc)
   !       FREE(Landuse(j).washoffFunc)
   !   }

   ! --- free memory for water quality state variables
   !   if ( Subcatch ) for (j = 0 j < Nobjects(SUBCATCH) j++)
   !   {
   !       FREE(Subcatch(j).initBuildup)
   !       FREE(Subcatch(j).oldQual)
   !       FREE(Subcatch(j).newQual)
   !       FREE(Subcatch(j).pondedQual)
   !       FREE(Subcatch(j).totalLoad)
   !   }
   !   if ( Nobjects(E_NODE) > 0 ) then
   !   do j =1, Nobjects(NODE)
   !       FREE(Node(j).oldQual)
   !       FREE(Node(j).newQual)
   !   end do
   !   end if
   !   if ( Link ) for (j = 0 j < Nobjects(LINK) j++)
   !   {
   !       FREE(Link(j).oldQual)
   !       FREE(Link(j).newQual)
   !   }
   !
   ! --- free memory used for infiltration                                   !(5.0.019 - LR)
   !   infil_delete()                                                            !(5.0.019 - LR)
   !   if ( Node ) for (j = 0 j < Nnodes(STORAGE) j++) FREE(Storage(j).infil)  !(5.0.015 - LR)

   ! --- free memory used for nodal inflows & treatment functions
   !   if ( Node ) for (j = 0 j < Nobjects(NODE) j++)
   !   {
   !       inflow_deleteExtInflows(j)
   !       inflow_deleteDwfInflows(j)
   !       rdii_deleteRdiiInflow(j)
   !       treatmnt_delete(j)
   !   }
   !
   ! --- delete table entries for curves and time series
   !   if ( Tseries ) for (j = 0 j < Nobjects(TSERIES) j++)
   !       table_deleteEntries(&Tseries(j))
   !   if ( Curve ) for (j = 0 j < Nobjects(CURVE) j++)
   !       table_deleteEntries(&Curve(j))

   ! --- delete cross section transects
   !   transect_delete()

   ! --- delete control rules
   !   controls_delete()

   ! --- delete LIDs                                                         !(5.0.019 - LR)
   !   lid_delete()                                                              !(5.0.019 - LR)

   ! --- now free each major category of object
   DEALLOCATE(GAge)
   DEALLOCATE(SUbcatch)
   DEALLOCATE(NOde)
   DEALLOCATE(OUtfall)
   DEALLOCATE(DIvider)
   DEALLOCATE(STorage)
   DEALLOCATE(ARrlink)
   DEALLOCATE(COnduit)
   DEALLOCATE(PUmp)
   DEALLOCATE(ORifice)
   DEALLOCATE(WEir)
   DEALLOCATE(OUtlet)
   DEALLOCATE(POllut)
   DEALLOCATE(LAnduse)
   DEALLOCATE(PAttern)
   DEALLOCATE(CUrve)
   DEALLOCATE(TSeries)

   !    deallocate(HortInfil)                                                         !(5.0.019 -
   ! LR)
   !    deallocate(GAInfil)                                                           !(5.0.019 -
   ! LR)
   !    deallocate(CNInfil)                                                           !(5.0.019 -
   ! LR)

   DEALLOCATE(AQuifer)
   DEALLOCATE(UNithyd)
   DEALLOCATE(SNowmelt)
   DEALLOCATE(SHape) !(5.0.010 - LR)
END SUBROUTINE deleteobjects


!!=============================================================================
!void createHashTables()
!!
!!  Input:   none
!!  Output:  returns error code
!!  Purpose: allocates memory for object ID hash tables
!!
!{   int j
!    MemPoolAllocated = .FALSE.
!    for (j = 0 j < MAX_OBJ_TYPES  j++)
!    {
!         Htable(j) = HTcreate()
!         if ( Htable(j) == NULL ) report_writeErrorMsg(ERR_MEMORY, "")
!    }
!
!    ! --- initialize memory pool used to store object ID's
!    if ( AllocInit() == NULL ) report_writeErrorMsg(ERR_MEMORY, "")
!    else MemPoolAllocated = .TRUE.
!}
!
!!=============================================================================
!void deleteHashTables()
!!
!!  Input:   none
!!  Output:  none
!!  Purpose: frees memory allocated for object ID hash tables
!!
!{
!    int j
!    for (j = 0 j < MAX_OBJ_TYPES j++)
!    {
!        if ( Htable(j) != NULL ) HTfree(Htable(j))
!    }
!
!    ! --- free object ID memory pool
!    if ( MemPoolAllocated ) AllocFreePool()
!}
!
!!=============================================================================

!=============================================================================

FUNCTION project_init()
   !
   !  Input:   none
   !  Output:  returns an error code
   !  Purpose: initializes the internal state of all objects.
   !
   USE headers
   USE modlink
   USE modclimate
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER :: project_init
   !
   ! Local variable declarations
   !
   INTEGER :: j
   EXTERNAL node_initstate
   !
   ! End of declarations
   !

   CALL climate_initstate()
   !call lid_initState()                                  !(5.0.019 - LR)
   DO j = 1, NObjects(E_TSERIES)
      !call table_tseriesInit(Tseries(j))
   END DO
   DO j = 1, NObjects(E_GAGE)
      !call gage_initState(j)
   END DO
   DO j = 1, NObjects(E_SUBCATCH)
      !call subcatch_initState(j)
   END DO
   DO j = 1, NObjects(E_NODE)
      CALL node_initstate(j)
   END DO
   DO j = 1, NObjects(LINK)
      CALL link_initstate(j)
   END DO
   project_init = ERrorcode
END FUNCTION project_init
