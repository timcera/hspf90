MODULE output
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   USE swmm5futil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: INPUT_TYPE_CODE = 1, INPUT_AREA = 2, INPUT_INVERT = 3, &
         INPUT_MAX_DEPTH = 4, INPUT_OFFSET = 5, INPUT_LENGTH = 6
   !
   ! Local variable declarations
   !
   INTEGER :: bytesperperiod, idstartpos, nlinkresults, nnoderesults, nsubcatchresults, numlinks, &
         & numnodes, numsubcatch, outputcount, outputsize, outputstartpos
   REAL, DIMENSION(MAX_SYS_RESULTS) :: sysresults
   REAL(KIND=REAL64), POINTER, DIMENSION(:) :: tsdatetime
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   output.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !             2/4/08    (Build 5.0.012)
   !             1/21/09   (Build 5.0.014)
   !             4/10/09   (Build 5.0.015)
   !             6/22/09   (Build 5.0.016)
   !   Author:   L. Rossman
   !
   !   Binary output file access functions.
   !-----------------------------------------------------------------------------
   !#define _CRT_SECURE_NO_DEPRECATE
   !
   !#include <stdlib.h>
   !#include <string.h>
   !#include "headers.h"
   !
   !
   ! Definition of 4-byte integer, 4-byte real and 8-byte real types             !(5.0.014 - LR)
   !#define INT4  int
   !#define REAL4 float
   !#define REAL8 double
   !
   !enum InputDataType {
   !}

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------
   !kind= 2
   !static INT4 starting file position of ID names
   !static INT4 starting file position of output data
   !static INT4 bytes saved per simulation time period
   !static INT4 number of subcatchment output variables
   !static INT4 number of node output variables
   !static INT4 number of link output variables
   !static INT4 number of subcatchments reported on  !(5.0.014 - LR)
   !static INT4 number of nodes reported on          !(5.0.014 - LR)
   !static INT4 number of links reported on          !(5.0.014 - LR)

   !time-value array holding outlet flow result
   !real, dimension(:), pointer :: TSOutletVals

   !-----------------------------------------------------------------------------
   !  Exportable variables (shared with report.c), put in swmm5futil
   !-----------------------------------------------------------------------------
   !REAL4*           SubcatchResults
   !REAL4*           NodeResults
   !REAL4*           LinkResults

   !-----------------------------------------------------------------------------
   !  Local functions
   !-----------------------------------------------------------------------------
   !static void output_openOutFile(void)
   !static void output_saveID(char* id, FILE* file)
   !static void output_saveSubcatchResults(double reportTime, FILE* file)
   !static void output_saveNodeResults(double reportTime, FILE* file)
   !static void output_saveLinkResults(double reportTime, FILE* file)

   !-----------------------------------------------------------------------------
   !  External functions (declared in funcs.h)
   !-----------------------------------------------------------------------------
   !  output_open                   (called by swmm_start in swmm5.c)
   !  output_end                    (called by swmm_end in swmm5.c)
   !  output_close                  (called by swmm_close in swmm5.c)
   !  output_saveResults            (called by swmm_step in swmm5.c)
   !  output_checkFileSize          (called by swmm_report)                      !(5.0.015 - LR)
   !  output_readDateTime           (called by routines in report.c)
   !  output_readSubcatchResults    (called by report_Subcatchments)
   !  output_readNodeResults        (called by report_Nodes)
   !  output_readLinkResults        (called by report_Links)
   !=============================================================================
CONTAINS !static REAL4 values of system output vars.
   FUNCTION output_open()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  returns an error code
      !  Purpose: writes basic project data to binary output file.
      !
      USE headers
      USE swmm5futil
      USE report
      INTEGER :: output_open
      !
      ! Local variable declarations
      !
      INTEGER :: j, k, m, npolluts
      REAL :: x
      REAL(KIND=REAL64) :: z
      !
      ! End of declarations
      !
      npolluts = NObjects(E_POLLUT)
      ! --- open binary output file
      !    output_openOutFile()
      IF (ERrorcode/=0) THEN
         output_open = ERrorcode
         RETURN
      END IF

      ! --- subcatchment results consist of Rainfall, Snowdepth, Losses, Runoff,
      !     GW Flow, GW Elev, and Washoff
      NSubcatchresults = MAX_SUBCATCH_RESULTS - 1 + npolluts

      ! --- node results consist of Depth, Head, Volume, Lateral Inflow,
      !     Total Inflow, Overflow and Quality
      NNoderesults = MAX_NODE_RESULTS - 1 + npolluts

      ! --- link results consist of Depth, Flow, Velocity, Froude No.,
      !     Capacity and Quality
      NLinkresults = MAX_LINK_RESULTS - 1 + npolluts

      ! --- get number of objects reported on                                   !(5.0.014 - LR)
      NUmsubcatch = 0
      NUmnodes = 0
      NUmlinks = 0
      DO j = 1, NObjects(E_SUBCATCH)
         IF (SUbcatch(j)%rptflag) NUmsubcatch = NUmsubcatch + 1
      END DO
      DO j = 1, NObjects(E_NODE)
         IF (NOde(j)%rptflag) NUmnodes = NUmnodes + 1
      END DO
      DO j = 1, NObjects(LINK)
         IF (ARrlink(j)%rptflag) NUmlinks = NUmlinks + 1
      END DO

      !    BytesPerPeriod = sizeof(REAL8)                                             !(5.0.014 -
      ! LR)
      !        + NumSubcatch * NsubcatchResults * sizeof(REAL4)                       !(5.0.014 -
      ! LR)
      !        + NumNodes * NnodeResults * sizeof(REAL4)                              !(5.0.014 -
      ! LR)
      !        + NumLinks * NlinkResults * sizeof(REAL4)                              !(5.0.014 -
      ! LR)
      !        + MAX_SYS_RESULTS * sizeof(REAL4)

      NPeriods = 0
      OUtputsize = 100 !initial size, will expand as needed
      OUtputcount = 0
      IF (allocated(SUbcatchresults)) DEALLOCATE(SUbcatchresults)
      IF (allocated(NOderesults)) DEALLOCATE(NOderesults)
      IF (allocated(LInkresults)) DEALLOCATE(LInkresults)
      !    deallocate(TSOutletVals)
      !if (allocated(TSDateTime)) then
      !deallocate(TSDateTime)
      !end if
      ALLOCATE(SUbcatchresults(NSubcatchresults))
      ALLOCATE(NOderesults(NNoderesults))
      ALLOCATE(LInkresults(NLinkresults))
      !    allocate(TSOutletVals(OutputSize))
      ALLOCATE(TSdatetime(OUtputsize))
      IF (.NOT.allocated(SUbcatchresults) .OR. .NOT.allocated(NOderesults) .OR. &
            & .NOT.allocated(LInkresults)) THEN
         CALL report_writeerrormsg(ERR_MEMORY, "")
         output_open = ERrorcode
         RETURN
      END IF

      ALLOCATE(ONodes(NObjects(E_NODE)))
      ALLOCATE(OLinks(NObjects(LINK)))
      DO j = 1, NObjects(E_NODE)
         ONodes%datatype = E_NODE
         ONodes%index = j
         ALLOCATE(ONodes(j)%oflow(OUtputsize))
         ALLOCATE(ONodes(j)%odepth(OUtputsize))
         ALLOCATE(ONodes(j)%ovolume(OUtputsize))
         !allocate(onodes(j)%lastQual(Nobjects(E_POLLUT)))
         ALLOCATE(ONodes(j)%oqual1(OUtputsize))
         ALLOCATE(ONodes(j)%oqual2(OUtputsize))
         ALLOCATE(ONodes(j)%oqual3(OUtputsize))
         ALLOCATE(ONodes(j)%oqual4(OUtputsize))
         ALLOCATE(ONodes(j)%oqual5(OUtputsize))
         ALLOCATE(ONodes(j)%oqual6(OUtputsize))
      END DO
      DO j = 1, NObjects(LINK)
         OLinks%datatype = LINK
         OLinks%index = j
         ALLOCATE(OLinks(j)%oflow(OUtputsize))
         ALLOCATE(OLinks(j)%odepth(OUtputsize))
         ALLOCATE(OLinks(j)%ovolume(OUtputsize))
         !allocate(olinks(j)%lastQual(Nobjects(E_POLLUT)))
         ALLOCATE(OLinks(j)%oqual1(OUtputsize))
         ALLOCATE(OLinks(j)%oqual2(OUtputsize))
         ALLOCATE(OLinks(j)%oqual3(OUtputsize))
         ALLOCATE(OLinks(j)%oqual4(OUtputsize))
         ALLOCATE(OLinks(j)%oqual5(OUtputsize))
         ALLOCATE(OLinks(j)%oqual6(OUtputsize))
      END DO

      !    fseek(Fout.file, 0, SEEK_SET)
      !    k = MAGICNUMBER
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! Magic number
      !    k = VERSION
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! Version number
      !    k = FlowUnits
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! Flow units
      !    k = NumSubcatch                                                           !(5.0.014 - LR)
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! # subcatchments
      !    k = NumNodes                                                              !(5.0.014 - LR)
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! # nodes
      !    k = NumLinks                                                              !(5.0.014 - LR)
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! # links
      !    k = Nobjects(POLLUT)
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)   ! # pollutants
      !
      !    ! --- save ID names of subcatchments, nodes, links, & pollutants          !(5.0.014 - LR)
      !    IDStartPos = ftell(Fout.file)
      !    for (j=0 j<Nobjects(SUBCATCH) j++)
      !    {
      !        if ( Subcatch(j).rptFlag ) output_saveID(Subcatch(j).ID, Fout.file)
      !    }
      !    for (j=0 j<Nobjects(NODE)     j++)
      !    {
      !        if ( Node(j).rptFlag ) output_saveID(Node(j).ID, Fout.file)
      !    }
      !    for (j=0 j<Nobjects(LINK)     j++)
      !    {
      !        if ( arrLink(j).rptFlag ) output_saveID(arrLink(j).ID, Fout.file)
      !    }
      !    for (j=0 j<Nobjects(POLLUT)   j++) output_saveID(Pollut(j).ID, Fout.file)
      !
      !    ! --- save codes of pollutant concentration units
      !    for (j=0 j<Nobjects(POLLUT) j++)
      !    {
      !        k = Pollut(j).units
      !        fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    }
      !
      !    InputStartPos = ftell(Fout.file)
      !
      !    ! --- save subcatchment area
      !    k = 1
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_AREA
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    for (j=0 j<Nobjects(SUBCATCH) j++)
      !    {
      !         if ( !Subcatch(j).rptFlag ) continue                                 !(5.0.014 - LR)
      !         SubcatchResults(0) = (REAL4)(Subcatch(j).area * UCF(LANDAREA))
      !         fwrite(&SubcatchResults(0), sizeof(REAL4), 1, Fout.file)
      !    }
      !
      !    ! --- save node type, invert, & max. depth
      !    k = 3
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_TYPE_CODE
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_INVERT
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_MAX_DEPTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      DO j = 1, NObjects(E_NODE)
         IF (.NOT.NOde(j)%rptflag) CYCLE !(5.0.014 - LR)
         k = NOde(j)%datatype
         NOderesults(1) = (NOde(j)%invertelev * ucf(LENGTH))
         NOderesults(2) = (NOde(j)%fulldepth * ucf(LENGTH))
         !        fwrite(&k, sizeof(INT4), 1, Fout.file)
         !        fwrite(NodeResults, sizeof(REAL4), 2, Fout.file)
      END DO

      ! --- save link type, offsets, max. depth, & length
      !    k = 5
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_TYPE_CODE
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_OFFSET
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_OFFSET
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_MAX_DEPTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = INPUT_LENGTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)

      DO j = 1, NObjects(LINK)
         IF (.NOT.ARrlink(j)%rptflag) CYCLE !(5.0.014 - LR)
         k = ARrlink(j)%datatype
         IF (k == E_PUMP) THEN
            DO m = 1, 3
               LInkresults(m) = 0.0 !f
            END DO
         ELSE
            LInkresults(1) = (ARrlink(j)%offset1 * ucf(LENGTH)) !(5.0.012 - LR)
            LInkresults(2) = (ARrlink(j)%offset2 * ucf(LENGTH)) !(5.0.012 - LR)
            IF (ARrlink(j)%direction < 0) THEN
               x = REAL(LInkresults(1), KIND=KIND(x))
               LInkresults(1) = LInkresults(2)
               LInkresults(2) = x
            END IF
            IF (k == E_OUTLET) THEN
               LInkresults(3) = 0.0 !f
            ELSE
               LInkresults(3) = (ARrlink(j)%xsect%yfull * ucf(LENGTH))
            END IF
            IF (k == E_CONDUIT) THEN
               m = ARrlink(j)%subindex
               LInkresults(4) = (COnduit(m)%clength * ucf(LENGTH))
            ELSE
               LInkresults(4) = 0.0 !f
            END IF
         END IF
         !        fwrite(&k, sizeof(INT4), 1, Fout.file)
         !        fwrite(LinkResults, sizeof(REAL4), 4, Fout.file)
      END DO

      ! --- save number & codes of subcatchment result variables
      !    k = NsubcatchResults
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_RAINFALL
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_SNOWDEPTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_LOSSES
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_RUNOFF
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_GW_FLOW
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = SUBCATCH_GW_ELEV
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    for (j=0 j<nPolluts j++)
      !    {
      !        k = SUBCATCH_WASHOFF + j
      !        fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    }

      !    ! --- save number & codes of node result variables
      !    k = NnodeResults
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_DEPTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_HEAD
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_VOLUME
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_LATFLOW
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_INFLOW
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = NODE_OVERFLOW
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    for (j=0 j<nPolluts j++)
      !    {
      !        k = NODE_QUAL + j
      !        fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    }
      !
      !    ! --- save number & codes of link result variables
      !    k = NlinkResults
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = LINK_FLOW
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = LINK_DEPTH
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = LINK_VELOCITY
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = LINK_FROUDE
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = LINK_CAPACITY
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    for (j=0 j<nPolluts j++)
      !    {
      !        k = LINK_QUAL + j
      !        fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    }
      !
      !    ! --- save number & codes of system result variables
      !    k = MAX_SYS_RESULTS
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    for (k=0 k<MAX_SYS_RESULTS k++) fwrite(&k, sizeof(INT4), 1, Fout.file)

      ! --- save starting report date & report step
      !     (if reporting start date > simulation start date then               !(5.0.014 - LR)
      !      make saved starting report date one reporting period               !(5.0.014 - LR)
      !      prior to the date of the first reported result)                    !(5.0.014 - LR)
      z = REportstep / 86400.0 * 1.0D00 !(5.0.014 - LR)
      IF (STartdatetime + z > REportstart) THEN
         z = STartdatetime !(5.0.014 - LR)
      ELSE !(5.0.014 - LR)
         z = floor((REportstart - STartdatetime) / z) - 1.0 !(5.0.014 - LR)
         z = STartdatetime + z * REportstep / 86400.0 * 1.0D00 !(5.0.014 - LR)
      END IF !(5.0.014 - LR)
      !    fwrite(&z, sizeof(REAL8), 1, Fout.file)
      !    k = ReportStep
      !    if ( fwrite(&k, sizeof(INT4), 1, Fout.file) < 1)
      !    {
      !        report_writeErrorMsg(ERR_OUT_WRITE, "")
      !        return ErrorCode
      !    }
      !    OutputStartPos = ftell(Fout.file)
      !    if ( Fout.mode == SCRATCH_FILE ) output_checkFileSize()                   !(5.0.015 - LR)
      output_open = ERrorcode
   END FUNCTION output_open


   !!=============================================================================
   !
   !!!  New function added for release 5.0.015.  !!                            !(5.0.015 - LR)
   !
   SUBROUTINE output_checkfilesize()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: checks if the size of the binary output file will be too big
      !           to access using an integer file pointer variable.
      !

      !    if ( RptFlags.subcatchments != NONE ||
      !         RptFlags.nodes != NONE ||
      !         RptFlags.links != NONE )
      !    {
      !        if ( (double)OutputStartPos + (double)BytesPerPeriod * TotalDuration
      !             / 1000.0 / (double)ReportStep >= (double)MAXFILESIZE )
      !        {
      !            report_writeErrorMsg(ERR_FILE_SIZE, "")
      !        }
      !    }
   END SUBROUTINE output_checkfilesize


   !
   !
   !!=============================================================================
   !
   SUBROUTINE output_openoutfile()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: opens a project's binary output file.
      !

      !    ! --- close output file if already opened
      !    if (Fout.file != NULL) fclose(Fout.file)
      !
      !    ! --- else if file name supplied then set file mode to SAVE
      !    else if (strlen(Fout.name) != 0) Fout.mode = SAVE_FILE
      !
      !    ! --- otherwise set file mode to SCRATCH & generate a name
      !    else
      !    {
      !        Fout.mode = SCRATCH_FILE
      !        getTmpName(Fout.name)
      !    }
      !
      !    ! --- try to open the file
      !    if ( (Fout.file = fopen(Fout.name, "w+b")) == NULL)
      !    {
      !        writecon(FMT14)
      !        ErrorCode = ERR_OUT_FILE
      !    }
   END SUBROUTINE output_openoutfile


   !
   !!=============================================================================
   !
   SUBROUTINE output_saveresults(Areporttime)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   aReportTime = elapsed simulation time (millisec)
      !  Output:  none
      !  Purpose: writes computed results for current report time to binary file.
      !

      USE headers
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Areporttime
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: date, reportdate
      INTEGER :: i
      !
      ! End of declarations
      !

      reportdate = getdatetime(STartdatetime, Areporttime)
      !REAL8 date
      IF (reportdate < REportstart) RETURN
      DO i = 1, MAX_SYS_RESULTS
         SYsresults(i) = 0.0 !f
      END DO
      date = reportdate
      !    fwrite(&date, sizeof(REAL8), 1, Fout.file)
      !    if (Nobjects(E_SUBCATCH) > 0)
      !        call output_saveSubcatchResults(aReportTime, Fout.file)
      IF (NObjects(E_NODE) > 0) THEN
         OUtputcount = OUtputcount + 1
         CALL output_savenoderesults(Areporttime, FOut%filehandle)
      END IF
      IF (NObjects(LINK) > 0) CALL output_savelinkresults(Areporttime, FOut%filehandle)
      !    fwrite(SysResults, sizeof(REAL4), MAX_SYS_RESULTS, Fout.file)
      !    if ( Foutflows.mode == SAVE_FILE .and. RouteModel /= NO_ROUTING ) &           !(5.0.014 -
      ! LR)
      !       &iface_saveOutletResults(reportDate, Foutflows.file)
      NPeriods = NPeriods + 1
   END SUBROUTINE output_saveresults


   !
   !!=============================================================================
   !
   SUBROUTINE output_end()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: writes closing records to binary file.
      !

      !    INT4 k
      !    fwrite(&IDStartPos, sizeof(INT4), 1, Fout.file)
      !    fwrite(&InputStartPos, sizeof(INT4), 1, Fout.file)
      !    fwrite(&OutputStartPos, sizeof(INT4), 1, Fout.file)
      !    k = Nperiods
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = (INT4)error_getCode(ErrorCode)
      !    fwrite(&k, sizeof(INT4), 1, Fout.file)
      !    k = MAGICNUMBER
      !    if (fwrite(&k, sizeof(INT4), 1, Fout.file) < 1)
      !    {
      !        report_writeErrorMsg(ERR_OUT_WRITE, "")
      !    }
   END SUBROUTINE output_end


   !
   !!=============================================================================
   !
   SUBROUTINE output_close()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: frees memory used for accessing the binary file.
      !
      USE swmm5futil
      !
      ! Local variable declarations
      !
      INTEGER :: i
      !
      ! End of declarations
      !
      DEALLOCATE(SUbcatchresults)
      DEALLOCATE(NOderesults)
      DEALLOCATE(LInkresults)

      DEALLOCATE(TSdatetime)
      DO i = 1, NObjects(E_NODE)
         IF (associated(ONodes(i)%oflow)) THEN
            DEALLOCATE(ONodes(i)%oflow)
            NULLIFY(ONodes(i)%oflow)
         END IF
         IF (associated(ONodes(i)%odepth)) THEN
            DEALLOCATE(ONodes(i)%odepth)
            NULLIFY(ONodes(i)%odepth)
         END IF
         IF (associated(ONodes(i)%ovolume)) THEN
            DEALLOCATE(ONodes(i)%ovolume)
            NULLIFY(ONodes(i)%ovolume)
         END IF
         IF (associated(ONodes(i)%oqual1)) THEN
            DEALLOCATE(ONodes(i)%oqual1)
            NULLIFY(ONodes(i)%oqual1)
         END IF
         IF (associated(ONodes(i)%oqual2)) THEN
            DEALLOCATE(ONodes(i)%oqual2)
            NULLIFY(ONodes(i)%oqual2)
         END IF
         IF (associated(ONodes(i)%oqual3)) THEN
            DEALLOCATE(ONodes(i)%oqual3)
            NULLIFY(ONodes(i)%oqual3)
         END IF
         IF (associated(ONodes(i)%oqual4)) THEN
            DEALLOCATE(ONodes(i)%oqual4)
            NULLIFY(ONodes(i)%oqual4)
         END IF
         IF (associated(ONodes(i)%oqual5)) THEN
            DEALLOCATE(ONodes(i)%oqual5)
            NULLIFY(ONodes(i)%oqual5)
         END IF
         IF (associated(ONodes(i)%oqual6)) THEN
            DEALLOCATE(ONodes(i)%oqual6)
            NULLIFY(ONodes(i)%oqual6)
         END IF
      END DO
      DEALLOCATE(ONodes)

      DO i = 1, NObjects(LINK)
         IF (associated(OLinks(i)%oflow)) THEN
            DEALLOCATE(OLinks(i)%oflow)
            NULLIFY(OLinks(i)%oflow)
         END IF
         IF (associated(OLinks(i)%odepth)) THEN
            DEALLOCATE(OLinks(i)%odepth)
            NULLIFY(OLinks(i)%odepth)
         END IF
         IF (associated(OLinks(i)%ovolume)) THEN
            DEALLOCATE(OLinks(i)%ovolume)
            NULLIFY(OLinks(i)%ovolume)
         END IF
         IF (associated(OLinks(i)%oqual1)) THEN
            DEALLOCATE(OLinks(i)%oqual1)
            NULLIFY(OLinks(i)%oqual1)
         END IF
         IF (associated(OLinks(i)%oqual2)) THEN
            DEALLOCATE(OLinks(i)%oqual2)
            NULLIFY(OLinks(i)%oqual2)
         END IF
         IF (associated(OLinks(i)%oqual3)) THEN
            DEALLOCATE(OLinks(i)%oqual3)
            NULLIFY(OLinks(i)%oqual3)
         END IF
         IF (associated(OLinks(i)%oqual4)) THEN
            DEALLOCATE(OLinks(i)%oqual4)
            NULLIFY(OLinks(i)%oqual4)
         END IF
         IF (associated(OLinks(i)%oqual5)) THEN
            DEALLOCATE(OLinks(i)%oqual5)
            NULLIFY(OLinks(i)%oqual5)
         END IF
         IF (associated(OLinks(i)%oqual6)) THEN
            DEALLOCATE(OLinks(i)%oqual6)
            NULLIFY(OLinks(i)%oqual6)
         END IF
      END DO
      DEALLOCATE(OLinks)

   END SUBROUTINE output_close


   !
   !!=============================================================================
   !
   SUBROUTINE output_saveid(Id, File)
      !  char* id, FILE* file
      !  Input:   id = name of an object
      !           file = ptr. to binary output file
      !  Output:  none
      !  Purpose: writes an object's name to the binary output file.
      !
      !
      ! Dummy argument declarations
      !
      CHARACTER(*), INTENT(IN) :: Id
      INTEGER, INTENT(IN) :: File
      !
      ! End of declarations
      !

      !    INT4 n = strlen(id)
      !    fwrite(&n, sizeof(INT4), 1, file)
      !    fwrite(id, sizeof(char), n, file)
   END SUBROUTINE output_saveid


   !
   !!=============================================================================
   !
   SUBROUTINE output_savesubcatchresults(Areporttime, File)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   aReportTime = elapsed simulation time (millisec)
      !           file = ptr. to binary output file
      !  Output:  none
      !  Purpose: writes computed subcatchment results to binary file.
      !
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Areporttime
      INTEGER, INTENT(IN) :: File
      !
      ! End of declarations
      !

      !    totalArea = 0.0 !f
      !    reportDate = getDateTime(aReportTime)
      !
      !    ! --- update reported rainfall at each rain gage
      !    for ( j=0 j<Nobjects(GAGE) j++ )
      !    {
      !        gage_setReportRainfall(j, reportDate)
      !    }
      !
      !    ! --- find where current reporting time lies between latest runoff times
      !    f = (aReportTime - OldRunoffTime) / (NewRunoffTime - OldRunoffTime)
      !
      !    ! --- write subcatchment results to file
      !    for ( j=0 j<Nobjects(SUBCATCH) j++)
      !    {
      !        ! --- retrieve interpolated results for reporting time & write to file
      !        subcatch_getResults(j, f, SubcatchResults)
      !        if ( Subcatch(j).rptFlag )                                             !(5.0.014 -
      ! LR)
      !            fwrite(SubcatchResults, sizeof(REAL4), NsubcatchResults, file)    !(5.0.014 - LR)
      !
      !        ! --- update system-wide results
      !        area = Subcatch(j).area * UCF(LANDAREA)
      !        totalArea += (REAL4)area
      !        SysResults(SYS_RAINFALL) +=
      !            (REAL4)(SubcatchResults(SUBCATCH_RAINFALL) * area)
      !        SysResults(SYS_SNOWDEPTH) +=
      !            (REAL4)(SubcatchResults(SUBCATCH_SNOWDEPTH) * area)
      !        SysResults(SYS_LOSSES) +=
      !            (REAL4)(SubcatchResults(SUBCATCH_LOSSES) * area)
      !        SysResults(SYS_RUNOFF) += (REAL4)SubcatchResults(SUBCATCH_RUNOFF)
      !    }
      !
      !    ! --- normalize system-wide results to catchment area
      !    if ( UnitSystem == SI ) f = (5./9.) * (Temp.ta - 32.0)
      !    else f = Temp.ta
      !    SysResults(SYS_TEMPERATURE) = (REAL4)f
      !    SysResults(SYS_EVAPORATION) = (REAL4)(Evap.rate * UCF(EVAPRATE))
      !    SysResults(SYS_RAINFALL)  /= totalArea
      !    SysResults(SYS_SNOWDEPTH) /= totalArea
      !    SysResults(SYS_LOSSES)    /= totalArea
   END SUBROUTINE output_savesubcatchresults


   !
   !!=============================================================================
   !
   SUBROUTINE output_savenoderesults(Areporttime, File)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   aReportTime = elapsed simulation time (millisec)
      !           file = ptr. to binary output file
      !  Output:  none
      !  Purpose: writes computed node results to binary file.
      !
      USE headers
      USE swmm5futil
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Areporttime
      INTEGER(KIND=INT16), INTENT(IN) :: File
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: datatime, f
      INTEGER :: j, lstat, p
      EXTERNAL node_getresults
      !
      ! End of declarations
      !

      !    extern TRoutingTotals StepFlowTotals  ! defined in massbal.c

      ! --- find where current reporting time lies between latest routing times
      f = (Areporttime - OLdroutingtime) / (NEwroutingtime - OLdroutingtime)
      datatime = getdatetime(STartdatetime, Areporttime)

      Loop_1_1: DO j = 1, NObjects(E_NODE)
         !       if (Node(j)%datatype == E_OUTFALL) then
         !           exit !assume there is only one outlet
         !       end if
         CALL node_getresults(j, f) !, NodeResults)
         IF (OUtputcount > size(TSdatetime, 1)) THEN
            !          lStat = ReDim(TSOutletVals)
            !          if (lStat /= 0) exit
            lstat = redim(ONodes(j)%oflow)
            lstat = redim(ONodes(j)%odepth)
            lstat = redim(ONodes(j)%ovolume)
            lstat = redim(ONodes(j)%oqual1)
            lstat = redim(ONodes(j)%oqual2)
            lstat = redim(ONodes(j)%oqual3)
            lstat = redim(ONodes(j)%oqual4)
            lstat = redim(ONodes(j)%oqual5)
            lstat = redim(ONodes(j)%oqual6)
            lstat = redim(TSdatetime)
            IF (lstat/=0) EXIT Loop_1_1
         END IF

         !TSOutletVals(OutputCount) = NodeResults(NODE_INFLOW)
         TSdatetime(OUtputcount) = datatime
         ONodes(j)%oflow(OUtputcount) = NOderesults(NODE_INFLOW)
         ONodes(j)%odepth(OUtputcount) = NOderesults(NODE_DEPTH)
         ONodes(j)%ovolume(OUtputcount) = NOderesults(NODE_VOLUME)
         DO p = 1, NObjects(E_POLLUT)
            SELECT CASE (p)
            CASE (1)
               ONodes(j)%oqual1(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            CASE (2)
               ONodes(j)%oqual2(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            CASE (3)
               ONodes(j)%oqual3(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            CASE (4)
               ONodes(j)%oqual4(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            CASE (5)
               ONodes(j)%oqual5(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            CASE (6)
               ONodes(j)%oqual6(OUtputcount) = NOderesults(NODE_QUAL + p - 1)
            END SELECT
         END DO

         ONodes(j)%lastdepth = NOde(j)%newdepth
         ONodes(j)%lastlatflow = NOde(j)%newlatflow
         ONodes(j)%lastvolume = NOde(j)%newvolume
      END DO Loop_1_1
      !
      !    ! --- write node results to file
      !    for (j=0 j<Nobjects(NODE) j++)
      !    {
      !        ! --- retrieve interpolated results for reporting time & write to file
      !        node_getResults(j, f, NodeResults)
      !        if ( Node(j).rptFlag )                                                 !(5.0.014 -
      ! LR)
      !            fwrite(NodeResults, sizeof(REAL4), NnodeResults, file)            !(5.0.014 - LR)
      !
      !        ! --- update system-wide storage volume                               !(5.0.012 - LR)
      !        !SysResults(SYS_FLOODING) += NodeResults(NODE_OVERFLOW)              !(5.0.012 - LR)
      !        SysResults(SYS_STORAGE) += NodeResults(NODE_VOLUME)
      !        !if ( Node(j).degree == 0 )                                           !(5.0.012 - LR)
      !        !{                                                                    !(5.0.012 - LR)
      !        !    SysResults(SYS_OUTFLOW) += NodeResults(NODE_INFLOW)             !(5.0.012 - LR)
      !        !}                                                                    !(5.0.012 - LR)
      !    }
      !
      !    ! --- update system-wide flows                                            !(5.0.012 - LR)
      !    SysResults(SYS_FLOODING) = (REAL4) (StepFlowTotals.flooding * UCF(FLOW))  !(5.0.012 - LR)
      !    SysResults(SYS_OUTFLOW)  = (REAL4) (StepFlowTotals.outflow * UCF(FLOW))   !(5.0.012 - LR)
      !    SysResults(SYS_DWFLOW) = (REAL4)(StepFlowTotals.dwInflow * UCF(FLOW))
      !    SysResults(SYS_GWFLOW) = (REAL4)(StepFlowTotals.gwInflow * UCF(FLOW))
      !    SysResults(SYS_IIFLOW) = (REAL4)(StepFlowTotals.iiInflow * UCF(FLOW))
      !    SysResults(SYS_EXFLOW) = (REAL4)(StepFlowTotals.exInflow * UCF(FLOW))
      !    SysResults(SYS_INFLOW) = SysResults(SYS_RUNOFF) +
      !                             SysResults(SYS_DWFLOW) +
      !                             SysResults(SYS_GWFLOW) +
      !                             SysResults(SYS_IIFLOW) +
      !                             SysResults(SYS_EXFLOW)
   END SUBROUTINE output_savenoderesults


   !
   !!=============================================================================
   !
   SUBROUTINE output_savelinkresults(Areporttime, File)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   aReportTime = elapsed simulation time (millisec)
      !           file = ptr. to binary output file
      !  Output:  none
      !  Purpose: writes computed link results to binary file.
      !
      USE headers
      USE swmm5futil
      USE modlink
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Areporttime
      INTEGER(KIND=INT16), INTENT(IN) :: File
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: datatime, f, z
      INTEGER :: j, lstat, p
      !
      ! End of declarations
      !

      ! --- find where current reporting time lies between latest routing times
      f = (Areporttime - OLdroutingtime) / (NEwroutingtime - OLdroutingtime)
      datatime = getdatetime(STartdatetime, Areporttime)
      ! --- write link results to file
      Loop_1_1: DO j = 1, NObjects(LINK)
         ! --- retrieve interpolated results for reporting time & write to file
         CALL link_getresults(j, f, LInkresults)
         !        if ( arrLink(j)%rptFlag ) &                                      !(5.0.014 - LR)
         !           &fwrite(LinkResults, sizeof(REAL4), NlinkResults, file)       !(5.0.014 - LR)
         IF (OUtputcount > size(TSdatetime, 1)) THEN
            !          lStat = ReDim(TSOutletVals)
            !          if (lStat /= 0) exit
            lstat = redim(OLinks(j)%oflow)
            lstat = redim(OLinks(j)%odepth)
            lstat = redim(OLinks(j)%ovolume)
            lstat = redim(OLinks(j)%oqual1)
            lstat = redim(OLinks(j)%oqual2)
            lstat = redim(OLinks(j)%oqual3)
            lstat = redim(OLinks(j)%oqual4)
            lstat = redim(OLinks(j)%oqual5)
            lstat = redim(OLinks(j)%oqual6)

            lstat = redim(TSdatetime)
            IF (lstat/=0) EXIT Loop_1_1
         END IF

         !TSOutletVals(OutputCount) = NodeResults(NODE_INFLOW)
         TSdatetime(OUtputcount) = datatime
         OLinks(j)%oflow(OUtputcount) = LInkresults(LINK_FLOW)
         OLinks(j)%odepth(OUtputcount) = LInkresults(LINK_DEPTH)
         !olinks(j)%ovolume(OutputCount) = arrLink(j)%newVolume

         DO p = 1, NObjects(E_POLLUT)
            SELECT CASE (p)
            CASE (1)
               OLinks(j)%oqual1(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            CASE (2)
               OLinks(j)%oqual2(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            CASE (3)
               OLinks(j)%oqual3(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            CASE (4)
               OLinks(j)%oqual4(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            CASE (5)
               OLinks(j)%oqual5(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            CASE (6)
               OLinks(j)%oqual6(OUtputcount) = LInkresults(LINK_QUAL + p - 1)
            END SELECT
         END DO
         OLinks(j)%subindex = ARrlink(j)%subindex
         OLinks(j)%lastflow = ARrlink(j)%newflow
         OLinks(j)%lastdepth = ARrlink(j)%newdepth
         OLinks(j)%lastvolume = ARrlink(j)%newvolume
         OLinks(j)%lastsetting = ARrlink(j)%setting

         ! --- update system-wide results
         z = ((1.0 - f) * ARrlink(j)%oldvolume + f * ARrlink(j)%newvolume) * ucf(VOLUME)
         SYsresults(SYS_STORAGE) = REAL(SYsresults(SYS_STORAGE) + z, KIND=KIND(SYsresults(&
               SYS_STORAGE)))!(REAL4)
      END DO Loop_1_1
   END SUBROUTINE output_savelinkresults


   !
   !!=============================================================================
   !
   SUBROUTINE output_readdatetime(Period, Days)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   period = index of reporting time period
      !  Output:  days = date/time value, DateTime*
      !  Purpose: retrieves the date/time for a specific reporting period
      !           from the binary output file.
      !
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Period
      REAL(KIND=REAL64), INTENT(INOUT) :: Days
      !
      ! End of declarations
      !

      !    INT4 bytePos = OutputStartPos + (period-1)*BytesPerPeriod
      !    fseek(Fout.file, bytePos, SEEK_SET)
      !    *days = NO_DATE
      !    fread(days, sizeof(REAL8), 1, Fout.file)
   END SUBROUTINE output_readdatetime


   !
   !!=============================================================================
   !
   SUBROUTINE output_readsubcatchresults(Period, Index)
      !
      !  Input:   period = index of reporting time period
      !           index = subcatchment index
      !  Output:  none
      !  Purpose: reads computed results for a subcatchment at a specific time
      !           period.
      !
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Period
      INTEGER, INTENT(IN) :: Index
      !
      ! End of declarations
      !

      !    INT4 bytePos = OutputStartPos + (period-1)*BytesPerPeriod
      !    bytePos += sizeof(REAL8) + index*NsubcatchResults*sizeof(REAL4)
      !    fseek(Fout.file, bytePos, SEEK_SET)
      !    fread(SubcatchResults, sizeof(REAL4), NsubcatchResults, Fout.file)
   END SUBROUTINE output_readsubcatchresults


   !
   !!=============================================================================
   !
   SUBROUTINE output_readnoderesults(Period, Index)
      !
      !  Input:   period = index of reporting time period
      !           index = node index
      !  Output:  none
      !  Purpose: reads computed results for a node at a specific time period.
      !
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Period
      INTEGER, INTENT(IN) :: Index
      !
      ! End of declarations
      !

      !    INT4 bytePos = OutputStartPos + (period-1)*BytesPerPeriod
      !    bytePos += sizeof(REAL8) + NumSubcatch*NsubcatchResults*sizeof(REAL4)     !(5.0.014 - LR)
      !    bytePos += index*NnodeResults*sizeof(REAL4)
      !    fseek(Fout.file, bytePos, SEEK_SET)
      !    fread(NodeResults, sizeof(REAL4), NnodeResults, Fout.file)
   END SUBROUTINE output_readnoderesults


   !
   !!=============================================================================
   !
   SUBROUTINE output_readlinkresults(Period, Index)
      !
      !  Input:   period = index of reporting time period
      !           index = link index
      !  Output:  none
      !  Purpose: reads computed results for a link at a specific time period.
      !
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Period
      INTEGER, INTENT(IN) :: Index
      !
      ! End of declarations
      !

      !    INT4 bytePos = OutputStartPos + (period-1)*BytesPerPeriod
      !    bytePos += sizeof(REAL8) + NumSubcatch*NsubcatchResults*sizeof(REAL4)     !(5.0.014 - LR)
      !    bytePos += NumNodes*NnodeResults*sizeof(REAL4)                            !(5.0.014 - LR)
      !    bytePos += index*NlinkResults*sizeof(REAL4)
      !    fseek(Fout.file, bytePos, SEEK_SET)
      !    fread(LinkResults, sizeof(REAL4), NlinkResults, Fout.file)
      !    fread(SysResults, sizeof(REAL4), MAX_SYS_RESULTS, Fout.file)
   END SUBROUTINE output_readlinkresults

   !=============================================================================

END MODULE output
