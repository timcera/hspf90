MODULE swmm5f
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAX_EXCEPTIONS = 100
   !
   ! Local variable declarations
   !
   LOGICAL :: dorouting, dorunoff, isopenflag, isstartedflag, saveresultsflag
   INTEGER :: exceptioncount
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------
   ! max. number of exceptions handled
   ! TRUE if a project has been opened
   ! TRUE if a simulation has been started
   ! TRUE if output to be saved to binary file
   ! number of exceptions handled
   ! TRUE if runoff is computed                !(5.0.018 - LR)

   !-----------------------------------------------------------------------------

   !program  main
   !!
   !!  Input:   argc = number of command line arguments
   !!           argv = array of command line arguments
   !!  Output:  returns error status
   !!  Purpose: processes command line arguments.
   !!
   !!  Command line for stand-alone operation is: swmm5 f1  f2  f3
   !!  where f1 = name of input file, f2 = name of report file, and
   !!  f3 = name of binary output file if saved (or blank if not saved).
   !!
   !    character(80) :: inputFile;
   !    character(80) :: reportFile;
   !    character(80) :: binaryFile;
   !    char blank[] = "";
   !    time_t start;
   !    double runTime;
   !
   !    ! --- initialize flags
   !    IsOpenFlag = FALSE;
   !    IsStartedFlag = FALSE;
   !    SaveResultsFlag = TRUE;
   !
   !    ! --- check for proper number of command line arguments
   !    start = time(0);
   !    if (argc < 3) writecon(FMT01);
   !    else
   !    {
   !        ! --- extract file names from command line arguments
   !        inputFile = argv[1];
   !        reportFile = argv[2];
   !        if (argc > 3) binaryFile = argv[3];
   !        else          binaryFile = blank;
   !        writecon(FMT02);
   !
   !        ! --- run SWMM
   !        swmm_run(inputFile, reportFile, binaryFile);
   !
   !        ! Display closing status on console
   !        runTime = difftime(time(0), start);
   !        sprintf(Msg, "\n\n... EPA-SWMM completed in %.2f seconds.", runTime);
   !        writecon(Msg);
   !        if      ( ErrorCode   ) writecon(FMT03);
   !        else if ( WarningCode ) writecon(FMT04);
   !        else                    writecon(FMT05);
   !    }
   !
   !! --- Use the code below if you need to keep the console window visible
   !/*
   !    writecon("    Press Enter to continue...");
   !    getchar();
   !*/
   !end program main

CONTAINS ! TRUE if flow routing is computed          !(5.0.018 - LR)

   !=============================================================================

   FUNCTION swmm_end()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: ends a SWMM simulation.
      !
      USE headers
      USE report
      INTEGER :: swmm_end
      !
      ! End of declarations
      !
      ! --- check that project opened and run started
      IF (.NOT.ISopenflag) THEN
         CALL report_writeerrormsg(ERR_NOT_OPEN, "")
         swmm_end = ERrorcode
         RETURN
      END IF

      !    if ( IsStartedFlag ) then
      !        ! --- write ending records to binary output file
      !        !if ( Fout%fileHandle ) output_end()
      !
      !        ! --- report mass balance results and system statistics
      !        if ( ErrorCode == 0 ) then
      !            call massbal_report()
      !            call stats_report()
      !        end if
      !
      !        ! --- close all computing systems
      !        call stats_close()
      !        call massbal_close()
      !        if ( .not. IgnoreRainfall ) rain_close()
      !        if ( DoRunoff ) runoff_close()                                        !(5.0.018 - LR)
      !        if ( DoRouting ) routing_close(RouteModel)                            !(5.0.018 - LR)
      !        IsStartedFlag = .FALSE.
      !    end if
      swmm_end = ERrorcode
   END FUNCTION swmm_end


   !=============================================================================

   FUNCTION swmm_open(F1, F2, F3)
      !
      !  Input:   f1 = name of input file
      !           f2 = name of report file
      !           f3 = name of binary output file
      !  Output:  returns error code
      !  Purpose: opens a SWMM project.
      !

      !#ifdef DLL
      !   _fpreset()
      !#endif
      !
      !#ifdef WINDOWS
      !    ! --- begin exception handling here
      !    __try
      !#endif
      !    {
      USE headers
      USE moddatetime
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: swmm_open
      CHARACTER(*), INTENT(IN) :: F1
      CHARACTER(*), INTENT(IN) :: F2
      CHARACTER(*), INTENT(IN) :: F3
      EXTERNAL project_readinput, project_validate
      !
      ! End of declarations
      !
      ! --- initialize error & warning codes
      CALL datetime_setdateformat(M_D_Y)
      ERrorcode = 0
      WArningcode = 0
      ISopenflag = .FALSE.
      ISstartedflag = .FALSE.
      EXceptioncount = 0

      ! --- open a SWMM project
      !        project_open(f1, f2, f3) !this is done in the main driver
      !        if ( ErrorCode /= 0 ) then
      !           swmm_open = ErrorCode
      !           return
      !        end if
      ISopenflag = .TRUE.
      !        report_writeLogo()
      !        writecon(FMT06)

      ! --- retrieve project data from input file
      CALL project_readinput() !simulation durations are set
      IF (ERrorcode/=0) THEN
         swmm_open = ERrorcode
         RETURN
      END IF

      ! --- write project title to report file & validate data
      !        report_writeTitle()
      CALL project_validate()

      ! --- write input summary to report file if requested
      !        if ( RptFlags.input ) inputrpt_writeInput()                           !(5.0.012 - LR)

      !    }
      !
      !#ifdef WINDOWS
      !    ! --- end of try loop handle exception here
      !    __except(xfilter(GetExceptionCode(), 0.0, 0))
      !    {
      !        ErrorCode = ERR_SYSTEM
      !    }
      !#endif
      swmm_open = ERrorcode
   END FUNCTION swmm_open


   FUNCTION swmm_run(F1, F2, F3, Outfl, Sdatim)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   f1 = name of input file
      !           f2 = name of report file
      !           f3 = name of binary output file
      !           outfl = hspf output file unit number
      !           sdatim = starting date and time of this hspf timestep
      !  Output:  returns error code
      !  Purpose: runs a SWMM simulation.
      !
      USE headers
      USE output
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: swmm_run
      CHARACTER(*), INTENT(IN) :: F1
      CHARACTER(*), INTENT(IN) :: F2
      CHARACTER(*), INTENT(IN) :: F3
      INTEGER, INTENT(IN) :: Outfl
      INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: elapsedtime
      LOGICAL :: flag
      INTEGER(KIND=INT16) :: newhour, oldhour, theday, thehour
      !
      ! End of declarations
      !

      newhour = 0
      oldhour = 0
      elapsedtime = 0.0
      ! --- open the files & read input data
      ERrorcode = 0
      ERrorcode = swmm_open(F1, F2, F3) !durations, settings etc
      IF (ERrorcode == 0) ISopenflag = .TRUE.

      ! --- run the simulation if input data OK
      IF (ERrorcode == 0) THEN
         !write(24,*) 'swmm open successful'
         ! --- initialize values
         flag = .TRUE.
         ERrorcode = swmm_start(flag)
         !write(24,*) 'after swmm start ', errorcode

         ! --- execute each time step until elapsed time is re-set to 0
         IF (ERrorcode == 0) THEN
            !            writecon("\n o  Simulating day: 0     hour:  0")
            Loop_1_1: DO WHILE (.TRUE.)
               !write(24,*) 'about to swmm step'
               ERrorcode = swmm_step(elapsedtime, Outfl, Sdatim)
               !write(24,*) 'after swmm step ', errorcode
               newhour = INT(elapsedtime * 24.0, KIND=KIND(newhour))
               IF (newhour > oldhour) THEN
                  theday = INT(elapsedtime, KIND=KIND(theday))
                  thehour = INT((elapsedtime - floor(elapsedtime)) * 24.0, KIND=KIND(thehour))
                  !                    writecon("\b\b\b\b\b\b\b\b\b\b\b\b\b\b")
                  !                    sprintf(Msg, "%-5d hour: %-2d", theDay, theHour)
                  !!                    call writecon(Msg)
                  oldhour = newhour
               END IF
               IF ((elapsedtime < 0.0 .OR. abs(elapsedtime - 0.0) < P_TINY) .OR. ERrorcode/=0) THEN
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1
            !            writecon("\b\b\b\b\b\b\b\b\b\b\b\b\b\b"
            !                     "\b\b\b\b\b\b\b\b\b\b\b\b\b\b\b\b");
            !            writecon("Simulation complete           ");
         END IF

         ! --- clean up
         ERrorcode = swmm_end()
      END IF

      ! --- report results
      !if ( Fout.mode == SCRATCH_FILE ) swmm_report();                            !(5.0.016 - LR)

      ! --- close the system
      !swmm_close()
      swmm_run = ERrorcode
   END FUNCTION swmm_run


   FUNCTION swmm_start(Saveresults)
      !
      !  Input:   saveResults = TRUE if simulation results saved to binary file
      !  Output:  returns an error code
      !  Purpose: starts a SWMM simulation.
      !

      USE globals
      USE enums
      USE rain
      USE modrouting
      USE modmassbal
      USE modstats
      USE output
      USE report
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: swmm_start
      LOGICAL, INTENT(IN) :: Saveresults
      !
      ! Local variable declarations
      !
      INTEGER :: lstat
      INTEGER, EXTERNAL :: project_init
      !
      ! End of declarations
      !

      !write(24,*) 'in swmm start'
      ! --- check that a project is open & no run started
      IF (ERrorcode/=0) THEN
         !TODO: this is for .NET compile
         swmm_start = ERrorcode
         RETURN
      END IF
      IF (.NOT.ISopenflag .OR. ISstartedflag) THEN
         CALL report_writeerrormsg(ERR_NOT_OPEN, "")
         swmm_start = ERrorcode
         RETURN
      END IF
      EXceptioncount = 0

      ! --- initialize runoff, routing & reporting time (in milliseconds)
      NEwrunofftime = 0.0
      NEwroutingtime = 0.0
      REporttime = (1000 * REportstep) * 1.0
      STepcount = 0
      ISstartedflag = .TRUE.

      ! --- initialize global continuity errors
      RUnofferror = 0.0
      GWatererror = 0.0
      FLowerror = 0.0
      QUalerror = 0.0
      !write(24,*) ' got to 1 ',errorcode

      ! --- open rainfall processor (creates/opens a rainfall
      !     interface file and generates any RDII flows)
      IF (.NOT.IGnorerainfall) CALL rain_open()
      IF (ERrorcode/=0) THEN
         swmm_start = ERrorcode
         RETURN
      END IF
      !write(24,*) ' got to 2 ',errorcode
      ! --- initialize state of each major system component
      lstat = project_init()
      !write(24,*) ' got to 3 ',errorcode

      !!  Following code segment was moved to here for release 5.0.018.  !!      !(5.0.018 - LR)
      ! --- see if runoff & routing needs to be computed
      IF (NObjects(E_SUBCATCH) > 0) THEN
         DOrunoff = .TRUE.
      ELSE
         DOrunoff = .FALSE.
      END IF

      IF (NObjects(E_NODE) > 0 .AND. .NOT.IGnorerouting) THEN !(5.0.014 - LR)
         DOrouting = .TRUE.
      ELSE
         DOrouting = .FALSE.
      END IF

      !write(24,*) ' got to 4 ',errorcode
      ! --- open all computing systems (order is important!)
      ERrorcode = output_open()
      !write(24,*) ' got to 5 ',errorcode
      !if ( DoRunoff ) call runoff_open()                     !(5.0.018 - LR)
      IF (DOrouting) ERrorcode = routing_open(ROutemodel)
      !(5.0.018 - LR)
      !write(24,*) ' got to 6 ',errorcode
      lstat = massbal_open()
      !write(24,*) ' got to 7 ',errorcode
      lstat = stats_open()
      !write(24,*) ' got to 8 ',errorcode

      ! --- write Control Actions heading to report file
      !if ( RptFlags%controls ) call report_writeControlActionsHeading()

      ! --- save saveResults flag to global variable
      SAveresultsflag = Saveresults

      swmm_start = ERrorcode
      !write(24,*) 'end of swmm start ',errorcode
   END FUNCTION swmm_start


   FUNCTION swmm_step(Elapsedtime, Outfl, Sdatim)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   elapsedTime = current elapsed time in decimal days
      !           outfl = hspf output file unit number
      !           sdatim = staring date/time of hspf step
      !  Output:  updated value of elapsedTime,
      !           returns error code
      !  Purpose: advances the simulation by one routing time step.
      !
      USE headers
      USE output
      USE report
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: swmm_step
      REAL(KIND=REAL64), INTENT(INOUT) :: Elapsedtime
      INTEGER, INTENT(IN) :: Outfl
      INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
      !
      ! End of declarations
      !
      ! --- check that simulation can proceed
      IF (ERrorcode/=0) THEN
         swmm_step = ERrorcode
         RETURN
      END IF
      IF (.NOT.ISopenflag .OR. .NOT.ISstartedflag) THEN
         CALL report_writeerrormsg(ERR_NOT_OPEN, "")
         swmm_step = ERrorcode
         RETURN
      END IF

      !below was inside a Try-Catch block
      ! --- if routing time has not exceeded total duration
      ! --- route flow & WQ through drainage system
      !     (runoff will be calculated as needed)
      !     (NewRoutingTime is updated)
      IF (NEwroutingtime < TOtalduration) CALL execrouting(Elapsedtime, Outfl, Sdatim)

      ! --- save results at next reporting time
      IF (NEwroutingtime >= REporttime) THEN
         IF (SAveresultsflag) CALL output_saveresults(REporttime)
         REporttime = REporttime + (1000 * REportstep) * 1.0
      END IF

      ! --- update elapsed time (days)
      IF (NEwroutingtime < TOtalduration) THEN
         Elapsedtime = NEwroutingtime / MSECPERDAY
         ! --- otherwise end the simulation
      ELSE
         Elapsedtime = 0.0
      END IF
      swmm_step = ERrorcode
   END FUNCTION swmm_step


   SUBROUTINE execrouting(Elapsedtime, Outfl, Sdatim)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   elapsedTime = current elapsed time in decimal days
      !           outfl = hspf output file unit number
      !           sdatim = staring date/time of hspf step
      !  Output:  none
      !  Purpose: routes flow & WQ through drainage system over a single time step.
      !
      USE headers
      USE modrouting
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Elapsedtime
      INTEGER, INTENT(IN) :: Outfl
      INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: nextroutingtime, routingstep
      !
      ! End of declarations
      !
      ! updated elapsed routing time (msec)

      !#ifdef WINDOWS
      !    ! --- begin exception handling loop here
      !    __try
      !#endif
      !    {
      ! --- determine when next routing time occurs
      STepcount = STepcount + 1 ! routing time step (sec)
      IF (.NOT.DOrouting) THEN
         routingstep = min(WEtstep, REportstep) !(5.0.019 - LR)
      ELSE
         routingstep = routing_getroutingstep(ROutemodel, ROutestep)
      END IF
      IF (routingstep <= 0.0) THEN
         ERrorcode = ERR_TIMESTEP
         RETURN
      END IF
      nextroutingtime = NEwroutingtime + 1000.0 * routingstep

      ! --- compute runoff until next routing time reached or exceeded
      IF (DOrunoff) THEN
         DO WHILE (NEwrunofftime < nextroutingtime) !(5.0.018 - LR)
            !call runoff_execute()
            IF (ERrorcode/=0) RETURN
         END DO
      END IF

      ! --- route flows through drainage system over current time step
      IF (DOrouting) THEN
         CALL routing_execute(ROutemodel, routingstep, Outfl, Sdatim) !(5.0.010 - LR)
      ELSE
         NEwroutingtime = nextroutingtime !(5.0.010 - LR)
      END IF
      !    }

      !#ifdef WINDOWS
      !    ! --- end of try loop; handle exception here
      !    __except(xfilter(GetExceptionCode(), elapsedTime, StepCount))
      !    {
      !        ErrorCode = ERR_SYSTEM;
      !        return;
      !    }
      !#endif
   END SUBROUTINE execrouting

   !=============================================================================
   !   General purpose functions
   !=============================================================================

END MODULE swmm5f
