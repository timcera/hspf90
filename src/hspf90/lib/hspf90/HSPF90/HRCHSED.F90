SUBROUTINE psed
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhse, ONLY: &
         aux3fg, &
         beddep, &
         bedwid, &
         db50, &
         db50e, &
         db50m, &
         delt60, &
         delth, &
         delts, &
         hydrfg, &
         len, &
         messu, &
         msgfl, &
         por, &
         rsed, &
         rssed, &
         sandfg, &
         sdecnt, &
         sdgpm, &
         sdpm, &
         sdwct1, &
         sdwct2, &
         slope, &
         ssed, &
         tsed, &
         uunits, &
         vol, &
         wsande
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section sedtrn of rchres application module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fact, rhomn, rwtsed, totl, volsed
   INTEGER :: i, i1, i2, i4, j, sclu, sgrp
   INTEGER, DIMENSION(1) :: ival
   REAL, DIMENSION(4) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, omsg, omstr, rtable, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 345
   i1 = 1

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION SEDTRN")
   END IF

   !     warning counters
   j = 0
   i = 6
   CALL zipi(i, j, SDwct1)
   i = 2
   CALL zipi(i, j, SDwct2)

   !     error counters
   i = 3
   CALL zipi(i, j, SDecnt)

   !     sandload method flag- table-type sandfg
   i2 = 28
   i4 = 1
   CALL itable(i2, i1, i4, UUnits, ival(1))

   SAndfg = ival(1)

   !     check that aux3fg in section hydr is on
   IF ((HYdrfg == 1 .OR. HYdrfg == 2) .AND. AUx3fg == 0) THEN
      !       error- sediment transport requires aux3fg to be on
      sgrp = 4
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     get general sediment-related parms- table-type sed-genparm
   i2 = 29
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, SDgpm(1))

   IF (HYdrfg == 0) THEN
      !       get values that would ordinarily be read in section hydr-
      !       table-type sed-hydparm
      i2 = 30
      i4 = 3
      CALL rtable(i2, i1, i4, UUnits, rval(1))

      LEn = rval(1)
      DElth = rval(2)
      DB50 = rval(3)
      SLope = DElth / LEn
   END IF

   IF (OUtlev > 2) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " SAND PARAMETERS")
   END IF

   !     get sand parameters- table-type sand-pm
   i2 = 31
   i4 = 5
   CALL rtable(i2, i1, i4, UUnits, SDpm(1, 1))

   !     convert settling velocity from m/sec to m/ivl
   SDpm(2, 1) = SDpm(2, 1) * DElts

   DO j = 2, 3
      !       get parameters for cohesive material- table-type
      !       silt-clay-pm
      i = j - 1

      IF (OUtlev > 2) THEN
         IF (j == 2) WRITE(MEssu, 99003)
         99003 FORMAT(/, " SILT PARAMETERS")
         IF (j == 3) WRITE(MEssu, 99004)
         99004 FORMAT(/, " CLAY PARAMETERS")
      END IF

      i2 = 32
      i4 = 6
      CALL rtable(i2, i, i4, UUnits, SDpm(1, j))

      !       convert settling velocity from m/sec to m/ivl
      SDpm(2, j) = SDpm(2, j) * DElts

      !       convert erodibility coeff from /day to /ivl
      SDpm(6, j) = SDpm(6, j) * DElt60 / 24.0

   END DO

   !     initial conditions

   !     suspended sediment concentrations- table-type ssed-init
   i2 = 33
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, SSed(1))

   !     find the total concentration
   totl = 0.0

   DO i = 1, 3
      totl = totl + SSed(i)
   END DO

   SSed(4) = totl

   !     bed sediment conditions- table-type bed-init
   i2 = 34
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, rval(1))

   !     check that sum of fractions is nearly 1.0
   totl = 0.0

   DO j = 1, 3
      totl = totl + rval(j + 1)
   END DO

   IF (abs(totl - 1.0) > 0.01) THEN
      !       sum of fractions is not close enough to 1.0
      CALL omstr(rval(2))
      CALL omstr(rval(3))
      CALL omstr(rval(4))
      sgrp = 5
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     justify the fractions to add to 1.0, and find the mean
   !     relative density of the sediment particles
   fact = (1.0 / totl)
   rhomn = 0.0

   DO j = 1, 3
      rval(j + 1) = rval(j + 1) * fact
      rhomn = rhomn + rval(j + 1) * SDpm(3, j)
   END DO

   BEddep = rval(1)

   !     find the total volume of sediment particles- ft3 or m3
   volsed = LEn * BEdwid * BEddep * (1.0 - POr)

   !     total weight relative to water- rhomn is in parts/part (same as
   !     kg/l)
   rwtsed = volsed * rhomn

   !     find the weight of each fraction- units are (mg/l)*ft3 or
   !     (mg/l)*m3

   !     factor 1.0e06 converts from kg/l to mg/l
   rwtsed = rwtsed * 1.0E06

   DO j = 1, 3
      RSed(j + 3) = rval(j + 1) * rwtsed
   END DO

   !     find the total quantity (bed and suspended) of each sediment
   !     size fraction
   RSed(10) = 0.0
   TSed(1) = 0.0
   TSed(2) = 0.0

   DO j = 1, 3
      RSed(j) = REAL(SSed(j) * VOl, KIND=KIND(RSed(j)))
      RSed(j + 6) = RSed(j) + RSed(j + 3)
      RSsed(j) = RSed(j + 6)
      RSed(10) = RSed(10) + RSed(j + 6)
      TSed(1) = TSed(1) + RSed(j)
      TSed(2) = TSed(2) + RSed(j + 3)
   END DO
   TSed(3) = RSed(10)

   !     evaluate some quantities used in colby and/or toffaleti sand
   !     transport simulation methods
   IF (UUnits == 1) THEN
      DB50e = DB50
      DB50m = DB50 * 304.8
   ELSE
      DB50e = DB50 * 3.28
      DB50m = DB50 * 1000.0
   END IF

   !     convert fall velocity from m/ivl to ft/sec
   WSande = SDpm(2, 1) * 3.28 / DElts

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99005)
      99005 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION SEDTRN")
   END IF

END SUBROUTINE psed


SUBROUTINE sedtrn
   USE hspf_scratch_crhse, ONLY: &
         avdep, &
         avdfp, &
         avvel, &
         avvfp, &
         beddep, &
         bedwid, &
         bedwrn, &
         datim, &
         db50e, &
         db50m, &
         depscr, &
         eovol, &
         erovol, &
         hrad, &
         hradfp, &
         htfg, &
         hydrfg, &
         ised, &
         ivl1, &
         len, &
         messu, &
         msgfl, &
         nexits, &
         osed, &
         por, &
         rchno, &
         ro, &
         rosed, &
         rsed, &
         rssed, &
         sandfg, &
         sdecnt, &
         sdiffp, &
         sdpm, &
         sdwct1, &
         sdwct2, &
         sedfg, &
         slope, &
         sovol, &
         srovol, &
         ssed, &
         stcor, &
         tau, &
         taufp, &
         tsed, &
         tw, &
         twfp, &
         twid, &
         twidfp, &
         uunits, &
         vol, &
         vols, &
         wsande
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of inorganic sediment

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: avdepe, avdepm, avvele, expsnd, fsl, hrade, ksand, rom, twide, volsed
   INTEGER :: dnfg, flgval, j, n, reqfg, sclu, sgrp
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "SEDTRN"/

   !  + + + EXTERNALS + + +
   EXTERNAL cohesv, hreqts, omsg, omstd, omsti, omstr, sandld

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 345
   !     get input time series- inflow of sediment is in units
   !     of mg.ft3/l.ivl (english) or mg.m3/l.ivl (metric)

   ISed(4) = 0.0
   DO j = 1, 3
      IF (SDiffp(j) > 0) THEN
         !         there is external input of sediment fraction j
         ISed(j) = PAd(SDiffp(j) + IVl1)
      ELSE
         ISed(j) = 0.0
      END IF
      ISed(4) = ISed(4) + ISed(j)
   END DO

   IF (HYdrfg == 0) THEN
      !       get time series computed by section hydr
      !THJ        TAU  = PAD(TAUFP + IVL1)
      reqfg = 3
      msecnm = "HYDR  "
      tsnam = "TAU   "
      CALL hreqts(TAufp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, TAu)
      !THJ        AVDEP= PAD(AVDFP + IVL1)
      tsnam = "AVDEP "
      CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVdep)
      !THJ        AVVEL= PAD(AVVFP + IVL1)
      tsnam = "AVVEL "
      CALL hreqts(AVvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVvel)

      IF (SAndfg/=3) THEN
         !         get additional time series
         !THJ          RO  = PAD(ROFP + IVL1)
         reqfg = 5
         opfgnm = "SANDFG"
         tsnam = "RO    "
         CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, SAndfg, AVdep)
         !THJ          HRAD= PAD(HRADFP + IVL1)
         tsnam = "HRAD  "
         CALL hreqts(HRadfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam,&
               & msecnm, opfgnm, SAndfg, HRad)
         !THJ          TWID= PAD(TWIDFP + IVL1)
         tsnam = "TWID  "
         CALL hreqts(TWidfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam,&
               & msecnm, opfgnm, SAndfg, TWid)
      END IF
   END IF

   IF (HTfg == 0 .AND. SAndfg/=3) THEN
      !       water temperature must be read in
      !THJ        TW= PAD(TWFP + IVL1)
      reqfg = 5
      msecnm = "HTRCH "
      opfgnm = "SANDFG"
      tsnam = "TW    "
      CALL hreqts(TWfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, SAndfg, TW)
      !       set undefined temp value to 20 degc
      IF (TW < -100.0) TW = 20.0
   END IF

   !     perform any necessary unit conversions
   IF (UUnits == 2) THEN
      !       uci is in metric units
      avvele = AVvel * 3.28
      avdepm = AVdep
      avdepe = AVdep * 3.28
      rom = RO
      hrade = HRad * 3.28
      twide = TWid * 3.28
   ELSE
      !       uci is in english units
      avvele = AVvel
      avdepm = AVdep * 0.3048
      avdepe = AVdep
      rom = RO * 0.0283
      hrade = HRad
      twide = TWid
   END IF

   !     simulate silt and clay
   CALL cohesv(SEdfg, STcor, ISed(1), VOls, SRovol, VOl, ERovol, SOvol(1), EOvol(1), NExits, &
         & avdepm, avdepe, SDpm(1, 1), TAu, SSed(1), RSed(1), ROsed(1), OSed(1, 1), DEpscr(1))

   !     simulate sandload.  done after washload because washload
   !     affects sand transport if the colby method is used

   !     compute fine sediment load
   fsl = SSed(2) + SSed(3)
   ksand = SDpm(4, 1)
   expsnd = SDpm(5, 1)

   CALL sandld(SEdfg, STcor, ISed(1), VOls, SRovol, VOl, ERovol, SOvol(1), EOvol(1), NExits, &
         & ksand, avvele, expsnd, rom, SAndfg, DB50e, hrade, SLope, TW, WSande, twide, DB50m, &
         & fsl, RChno, MEssu, MSgfl, DAtim, avdepe, SSed(1), RSed(1), RSed(4), SDecnt(1), &
         & DEpscr(1), ROsed(1), OSed(1, 1))

   !     set small concentrations to zero
   DO j = 1, 3
      IF (abs(SSed(j)) < 1.0E-15) THEN
         !         small conc., set to zero
         IF (DEpscr(j) > 0.0) THEN
            !           deposition has occurred, add small storage to deposition
            DEpscr(j) = DEpscr(j) + RSed(j)
            RSed(j + 3) = RSed(j + 3) + RSed(j)
         ELSE
            !           add small storage to outflow
            ROsed(j) = ROsed(j) + RSed(j)
            DEpscr(j) = 0.0
            IF (NExits > 1) THEN
               dnfg = 0
               DO n = 1, NExits
                  IF (OSed(n, j) > 0.0 .AND. dnfg == 0) THEN
                     OSed(n, j) = OSed(n, j) + RSed(j)
                     dnfg = 1
                  END IF
               END DO
            END IF
         END IF

         RSed(j) = 0.0
         SSed(j) = 0.0
      END IF
   END DO

   !     calculate total quantity of material in suspension and in
   !     the bed; check bed conditions

   volsed = 0.0
   SSed(4) = 0.0
   RSed(10) = 0.0
   TSed(1) = 0.0
   TSed(2) = 0.0
   DEpscr(4) = 0.0
   ROsed(4) = 0.0

   IF (NExits > 1) THEN
      DO n = 1, NExits
         OSed(n, 4) = 0.0
      END DO
   END IF

   DO j = 1, 3
      SSed(4) = SSed(4) + SSed(j)
      DEpscr(4) = DEpscr(4) + DEpscr(j)
      ROsed(4) = ROsed(4) + ROsed(j)

      IF (NExits > 1) THEN
         DO n = 1, NExits
            OSed(n, 4) = OSed(n, 4) + OSed(n, j)
         END DO
      END IF

      !       total storage in mg.vol/l
      RSed(j + 6) = RSed(j) + RSed(j + 3)
      RSed(10) = RSed(10) + RSed(j + 6)
      TSed(1) = TSed(1) + RSed(j)
      TSed(2) = TSed(2) + RSed(j + 3)
      !       rssed is used in material balance checks
      RSsed(j) = RSed(j + 6)

      IF ((abs(RSed(j + 3))) <= 0.0) THEN
         !         warn that bed is empty
         CALL omstd(DAtim)
         CALL omsti(RChno)
         CALL omsti(j)
         sgrp = 1
         CALL omsg(MEssu, MSgfl, sclu, sgrp, SDwct1(2, j))
      END IF

      !       find the volume occupied by this fraction of bed sediment-
      !       ft3 or m3

      volsed = volsed + RSed(j + 3) / (SDpm(3, j) * 1.0E06)

   END DO
   TSed(3) = RSed(10)

   !     find total depth of sediment

   !     allow for porosity
   volsed = volsed / (1.0 - POr)
   !     calculate thickness of bed- ft or m
   BEddep = volsed / (LEn * BEdwid)

   IF (BEddep > BEdwrn) THEN
      !       warn that bed depth appears excessive
      CALL omstd(DAtim)
      CALL omsti(RChno)
      CALL omstr(BEddep)
      CALL omstr(BEdwrn)
      sgrp = 2
      CALL omsg(MEssu, MSgfl, sclu, sgrp, SDwct2(1))
   END IF

END SUBROUTINE sedtrn


SUBROUTINE bdexch(Avdepm, W, Tau, Taucd, Taucs, M, Vol, Frcsed, Susp, Bed, Depscr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate deposition and scour of a cohesive sediment fraction-
   !     silt or clay

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Avdepm
   REAL, INTENT(IN) :: W
   REAL, INTENT(IN) :: Tau
   REAL, INTENT(IN) :: Taucd
   REAL, INTENT(IN) :: Taucs
   REAL, INTENT(IN) :: M
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Frcsed
   REAL, INTENT(INOUT) :: Susp
   REAL, INTENT(INOUT) :: Bed
   REAL, INTENT(OUT) :: Depscr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     AVDEPM - ???
   !     W      - ???
   !     TAU    - ???
   !     TAUCD  - ???
   !     TAUCS  - ???
   !     M      - ???
   !     VOL    - volume of water in reach above bed
   !     FRCSED - ???
   !     SUSP   - ???
   !     BED    - ???
   !     DEPSCR - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: depmas, expnt, scr, scrmas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (W > 0.0 .AND. Tau < Taucd .AND. Susp > 1.0E-30) THEN
      !       deposition will occur
      expnt = -W / Avdepm * (1.0 - Tau / Taucd)
      depmas = Susp * (1.0 - exp(expnt))
      Susp = Susp - depmas
      Bed = Bed + depmas
   ELSE
      !       no deposition- concentrations unchanged
      depmas = 0.0
   END IF

   IF (Tau > Taucs .AND. M > 0.0) THEN
      !       scour can occur- units are:
      !        m- kg/m2.ivl  avdepm- m  scr- mg/l

      scr = Frcsed * M / Avdepm * 1000.0 * (Tau / Taucs - 1.0)

      !       check availability of material
      scrmas = REAL(scr * Vol, KIND=KIND(scrmas))

      IF (scrmas > Bed) scrmas = Bed

      !       update storages
      Susp = Susp + scrmas
      Bed = Bed - scrmas
   ELSE
      !       no scour
      scrmas = 0.0
   END IF

   !     calculate net deposition or scour
   Depscr = depmas - scrmas

END SUBROUTINE bdexch


SUBROUTINE cohesv(Sedfg, Stcor, Ised, Vols, Srovol, Vol, Erovol, Sovol, Eovol, Nexits, Avdepm, &
      & Avdepe, Sdpm, Tau, Ssed, Rsed, Rosed, Osed, Depscr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of cohesive sediments (silt and clay)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sedfg
   REAL, INTENT(IN) :: Stcor
   REAL, INTENT(IN), DIMENSION(3) :: Ised
   REAL(KIND=REAL64), INTENT(IN) :: Vols
   REAL, INTENT(IN) :: Srovol
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Erovol
   REAL, INTENT(IN), DIMENSION(5) :: Sovol
   REAL, INTENT(IN), DIMENSION(5) :: Eovol
   INTEGER, INTENT(IN) :: Nexits
   REAL, INTENT(IN) :: Avdepm
   REAL, INTENT(IN) :: Avdepe
   REAL, INTENT(IN), DIMENSION(6, 3) :: Sdpm
   REAL, INTENT(IN) :: Tau
   REAL, INTENT(OUT), DIMENSION(3) :: Ssed
   REAL, INTENT(INOUT), DIMENSION(6) :: Rsed
   REAL, INTENT(OUT), DIMENSION(3) :: Rosed
   REAL, INTENT(OUT), DIMENSION(5, 3) :: Osed
   REAL, INTENT(OUT), DIMENSION(3) :: Depscr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SEDFG  - sediment activity flag
   !     STCOR  - stage correction / threshold for conc calc
   !     ISED   - ???
   !     VOLS   - ???
   !     SROVOL - ???
   !     VOL    - volume of water in reach above bed
   !     EROVOL - ???
   !     SOVOL  - ???
   !     EOVOL  - ???
   !     NEXITS - number of exits from the operation
   !     AVDEPM - ???
   !     AVDEPE - ???
   !     SDPM   - ???
   !     TAU    - ???
   !     SSED   - ???
   !     RSED   - ???
   !     ROSED  - ???
   !     OSED   - ???
   !     DEPSCR - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64), DIMENSION(3) :: dpssed
   REAL, DIMENSION(2) :: frcsed
   INTEGER :: j
   REAL :: tmpsed, totbed

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL advect, bdexch

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     compute bed fractions for scour apportionment
   totbed = Rsed(5) + Rsed(6)

   IF (totbed > 0.0) THEN
      !       compute bed fractions based on relative storages
      frcsed(1) = Rsed(5) / totbed
      frcsed(2) = Rsed(6) / totbed
   ELSE
      !       no bed at start of interval, assume equal fractions
      frcsed(1) = 0.5
      frcsed(2) = 0.5
   END IF

   DO j = 2, 3
      !         water level is low and using option, save conc for later
      IF (Sedfg == 2 .AND. Avdepe < Stcor) tmpsed = Ssed(j)

      dpssed(j) = Ssed(j)
      CALL advect(Ised(j), Vols, Srovol, Vol, Erovol, Sovol(1), Eovol(1), Nexits, dpssed(j), &
            & Rosed(j), Osed(1, j))
      Ssed(j) = REAL(dpssed(j), KIND=KIND(Ssed(j)))

      !       calculate exchange between bed and suspended sediment
      Rsed(j) = REAL(Ssed(j) * Vol, KIND=KIND(Rsed(j)))

      IF (Avdepe > 0.17) THEN
         !         consider deposition and scour

         CALL bdexch(Avdepm, Sdpm(2, j), Tau, Sdpm(4, j), Sdpm(5, j), Sdpm(6, j), Vol, &
               frcsed(j - 1), Rsed(j), Rsed(j + 3), Depscr(j))

      ELSE
         !         rchres depth is less than two inches -
         !         no deposition or scour is allowed
         Depscr(j) = 0.0
      END IF

      IF (Vol > 0.0) THEN
         !         water is present in the rchres
         Ssed(j) = REAL(Rsed(j) / Vol, KIND=KIND(Ssed(j)))
      ELSE
         !         rchres is dry
         Ssed(j) = -1.0E30
      END IF

      !         water level is low and using option, don't use recalc concentration,
      !         use previous value
      IF (Sedfg == 2 .AND. Avdepe < Stcor) Ssed(j) = tmpsed

   END DO

END SUBROUTINE cohesv


SUBROUTINE colby(V, Db50m, Fhrad, Fsl, Messu, Tempr, Gsi, Ferror, D50err, Hrerr, Velerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This subroutine uses colby's method to calculate the capacity of
   !     the flow to transport sand.
   !      called by: sandld
   !     the colby method has the following units and applicable ranges of
   !     variables.
   !        average velocity.............v.......fps.........1-10 fps
   !        hydraulic radius.............fhrad...ft..........1-100 ft
   !        median bed material size.....db50....mm..........0.1-0.8 mm
   !        temperature..................tmpr....deg f.......32-100 deg.
   !        fine sediment concentration..fsl.....mg/liter....0-200000 ppm
   !        total sediment load..........gsi.....ton/day.ft..

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: V
   REAL, INTENT(IN) :: Db50m
   REAL, INTENT(IN) :: Fhrad
   REAL, INTENT(IN) :: Fsl
   INTEGER, INTENT(IN) :: Messu
   REAL, INTENT(IN) :: Tempr
   REAL, INTENT(OUT) :: Gsi
   INTEGER, INTENT(INOUT) :: Ferror
   INTEGER, INTENT(OUT) :: D50err
   INTEGER, INTENT(OUT) :: Hrerr
   INTEGER, INTENT(OUT) :: Velerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     V      - average velocity (ft/s)
   !     DB50M  - median bed sediment diameter (mm)
   !     FHRAD  - hydraulic radius   (ft)
   !     FSL    - total concentration of suspended silt and clay
   !              (fine sediment) (mg/l)
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     TEMPR  - water temperature (degrees c)
   !     GSI    - total sand transport (tons/day.ft width)
   !     FERROR - fatal error flag (if on, switch to toffaleti method)
   !     D50ERR - ???
   !     HRERR  - ???
   !     VELERR - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, DIMENSION(5), SAVE :: cf
   REAL, DIMENSION(6), SAVE :: d50g
   REAL, DIMENSION(10), SAVE :: df
   REAL, DIMENSION(4), SAVE :: dg
   REAL, DIMENSION(11), SAVE :: dp, p
   REAL, DIMENSION(5, 10), SAVE :: f
   REAL, DIMENSION(4, 8, 6), SAVE :: g
   REAL, DIMENSION(7, 4), SAVE :: t
   REAL, DIMENSION(7), SAVE :: temp
   REAL, DIMENSION(8), SAVE :: vg

   !  + + + LOCAL VARIABLES + + +
   REAL :: cfd, cff, cft, db50, fff, gtuc, p1, p2, tcf, tmpr, xd, xdx, xdy, xdz, xn1, xn2, xn3, &
         & xn4, xnt, xr, xv
   INTEGER :: i, i1, id1, id2, id501, id502, if1, if2, ip1, ip2, it1, it2, iv1, iv2, j, j1, j3, k,&
         & k1
   INTEGER, DIMENSION(2) :: ii, jj, kk
   REAL, DIMENSION(2, 2) :: x, xf, xt
   REAL, DIMENSION(2) :: xa, xct, xg, xx, yy, zz

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA g(1, 1, 1), g(2, 1, 1), g(3, 1, 1), g(4, 1, 1)/1.0, 0.30, 0.06, 0.00/
   DATA g(1, 2, 1), g(2, 2, 1), g(3, 2, 1), g(4, 2, 1)/3.00, 3.30, 2.50, 2.00/
   DATA g(1, 3, 1), g(2, 3, 1), g(3, 3, 1), g(4, 3, 1)/5.40, 9.0, 10.0, 20.0/
   DATA g(1, 4, 1), g(2, 4, 1), g(3, 4, 1), g(4, 4, 1)/11.0, 26.0, 50.0, 150.0/
   DATA g(1, 5, 1), g(2, 5, 1), g(3, 5, 1), g(4, 5, 1)/17.0, 49.0, 130.0, 500.0/
   DATA g(1, 6, 1), g(2, 6, 1), g(3, 6, 1), g(4, 6, 1)/29.0, 101.0, 400.0, 1350.0/
   DATA g(1, 7, 1), g(2, 7, 1), g(3, 7, 1), g(4, 7, 1)/44.0, 160.0, 700.0, 2500.0/
   DATA g(1, 8, 1), g(2, 8, 1), g(3, 8, 1), g(4, 8, 1)/60.0, 220.0, 1000.0, 4400.0/
   DATA g(1, 1, 2), g(2, 1, 2), g(3, 1, 2), g(4, 1, 2)/0.38, 0.06, 0.0, 0.0/
   DATA g(1, 2, 2), g(2, 2, 2), g(3, 2, 2), g(4, 2, 2)/1.60, 1.20, 0.65, 0.10/
   DATA g(1, 3, 2), g(2, 3, 2), g(3, 3, 2), g(4, 3, 2)/3.70, 5.0, 4.0, 3.0/
   DATA g(1, 4, 2), g(2, 4, 2), g(3, 4, 2), g(4, 4, 2)/10.0, 18.0, 30.0, 52.0/
   DATA g(1, 5, 2), g(2, 5, 2), g(3, 5, 2), g(4, 5, 2)/17.0, 40.0, 80.0, 160.0/
   DATA g(1, 6, 2), g(2, 6, 2), g(3, 6, 2), g(4, 6, 2)/36.0, 95.0, 230.0, 650.0/
   DATA g(1, 7, 2), g(2, 7, 2), g(3, 7, 2), g(4, 7, 2)/60.0, 150.0, 415.0, 1200.0/
   DATA g(1, 8, 2), g(2, 8, 2), g(3, 8, 2), g(4, 8, 2)/81.0, 215.0, 620.0, 1500.0/
   DATA g(1, 1, 3), g(2, 1, 3), g(3, 1, 3), g(4, 1, 3)/0.14, 0.0, 0.0, 0.0/
   DATA g(1, 2, 3), g(2, 2, 3), g(3, 2, 3), g(4, 2, 3)/1.0, 0.60, 0.15, 0.0/
   DATA g(1, 3, 3), g(2, 3, 3), g(3, 3, 3), g(4, 3, 3)/3.30, 3.00, 1.70, 0.50/
   DATA g(1, 4, 3), g(2, 4, 3), g(3, 4, 3), g(4, 4, 3)/11.0, 15.0, 17.0, 14.0/
   DATA g(1, 5, 3), g(2, 5, 3), g(3, 5, 3), g(4, 5, 3)/20.0, 35.0, 49.0, 70.0/
   DATA g(1, 6, 3), g(2, 6, 3), g(3, 6, 3), g(4, 6, 3)/44.0, 85.0, 150.0, 250.0/
   DATA g(1, 7, 3), g(2, 7, 3), g(3, 7, 3), g(4, 7, 3)/71.0, 145.0, 290.0, 500.0/
   DATA g(1, 8, 3), g(2, 8, 3), g(3, 8, 3), g(4, 8, 3)/100.0, 202.0, 400.0, 700.0/
   DATA g(1, 1, 4), g(2, 1, 4), g(3, 1, 4), g(4, 1, 4)/0.0, 0.0, 0.0, 0.0/
   DATA g(1, 2, 4), g(2, 2, 4), g(3, 2, 4), g(4, 2, 4)/0.70, 0.30, 0.06, 0.0/
   DATA g(1, 3, 4), g(2, 3, 4), g(3, 3, 4), g(4, 3, 4)/2.9, 2.3, 1.0, 0.06/
   DATA g(1, 4, 4), g(2, 4, 4), g(3, 4, 4), g(4, 4, 4)/11.5, 13.0, 12.0, 7.0/
   DATA g(1, 5, 4), g(2, 5, 4), g(3, 5, 4), g(4, 5, 4)/22.0, 31.0, 40.0, 50.0/
   DATA g(1, 6, 4), g(2, 6, 4), g(3, 6, 4), g(4, 6, 4)/47.0, 84.0, 135.0, 210.0/
   DATA g(1, 7, 4), g(2, 7, 4), g(3, 7, 4), g(4, 7, 4)/75.0, 140.0, 240.0, 410.0/
   DATA g(1, 8, 4), g(2, 8, 4), g(3, 8, 4), g(4, 8, 4)/106.0, 190.0, 350.0, 630.0/
   DATA g(1, 1, 5), g(2, 1, 5), g(3, 1, 5), g(4, 1, 5)/0.0, 0.0, 0.0, 0.0/
   DATA g(1, 2, 5), g(2, 2, 5), g(3, 2, 5), g(4, 2, 5)/0.44, 0.06, 0.0, 0.0/
   DATA g(1, 3, 5), g(2, 3, 5), g(3, 3, 5), g(4, 3, 5)/2.8, 1.8, 0.6, 0.0/
   DATA g(1, 4, 5), g(2, 4, 5), g(3, 4, 5), g(4, 4, 5)/12.0, 12.5, 10.0, 4.5/
   DATA g(1, 5, 5), g(2, 5, 5), g(3, 5, 5), g(4, 5, 5)/24.0, 30.0, 35.0, 37.0/
   DATA g(1, 6, 5), g(2, 6, 5), g(3, 6, 5), g(4, 6, 5)/52.0, 78.0, 120.0, 190.0/
   DATA g(1, 7, 5), g(2, 7, 5), g(3, 7, 5), g(4, 7, 5)/83.0, 180.0, 215.0, 380.0/
   DATA g(1, 8, 5), g(2, 8, 5), g(3, 8, 5), g(4, 8, 5)/120.0, 190.0, 305.0, 550.0/
   DATA g(1, 1, 6), g(2, 1, 6), g(3, 1, 6), g(4, 1, 6)/0.0, 0.0, 0.0, 0.0/
   DATA g(1, 2, 6), g(2, 2, 6), g(3, 2, 6), g(4, 2, 6)/0.3, 0.0, 0.0, 0.0/
   DATA g(1, 3, 6), g(2, 3, 6), g(3, 3, 6), g(4, 3, 6)/2.9, 1.4, 0.3, 0.0/
   DATA g(1, 4, 6), g(2, 4, 6), g(3, 4, 6), g(4, 4, 6)/14.0, 11.0, 7.7, 3.0/
   DATA g(1, 5, 6), g(2, 5, 6), g(3, 5, 6), g(4, 5, 6)/27.0, 29.0, 30.0, 30.0/
   DATA g(1, 6, 6), g(2, 6, 6), g(3, 6, 6), g(4, 6, 6)/57.0, 75.0, 110.0, 170.0/
   DATA g(1, 7, 6), g(2, 7, 6), g(3, 7, 6), g(4, 7, 6)/90.0, 140.0, 200.0, 330.0/
   DATA g(1, 8, 6), g(2, 8, 6), g(3, 8, 6), g(4, 8, 6)/135.0, 190.0, 290.0, 520.0/
   DATA f(1, 1), f(2, 1), f(3, 1), f(4, 1), f(5, 1)/1.0, 1.1, 1.6, 2.6, 4.2/
   DATA f(1, 2), f(2, 2), f(3, 2), f(4, 2), f(5, 2)/1.0, 1.1, 1.65, 2.75, 4.9/
   DATA f(1, 3), f(2, 3), f(3, 3), f(4, 3), f(5, 3)/1.0, 1.1, 1.7, 3.0, 5.5/
   DATA f(1, 4), f(2, 4), f(3, 4), f(4, 4), f(5, 4)/1.0, 1.12, 1.9, 3.6, 7.0/
   DATA f(1, 5), f(2, 5), f(3, 5), f(4, 5), f(5, 5)/1.0, 1.17, 2.05, 4.3, 8.7/
   DATA f(1, 6), f(2, 6), f(3, 6), f(4, 6), f(5, 6)/1.0, 1.2, 2.3, 5.5, 11.2/
   DATA f(1, 7), f(2, 7), f(3, 7), f(4, 7), f(5, 7)/1.0, 1.22, 2.75, 8.0, 22.0/
   DATA f(1, 8), f(2, 8), f(3, 8), f(4, 8), f(5, 8)/1.0, 1.25, 3.0, 9.6, 29.0/
   DATA f(1, 9), f(2, 9), f(3, 9), f(4, 9), f(5, 9)/1.0, 1.3, 3.5, 12.0, 43.0/
   DATA f(1, 10), f(2, 10), f(3, 10), f(4, 10), f(5, 10)/1.0, 1.4, 4.9, 22.0, 120.0/

   DATA t/1.2, 1.15, 1.10, 0.96, 0.90, 0.85, 0.82, 1.35, 1.25, 1.12, 0.92, 0.86, 0.80, 0.75, 1.60,&
         & 1.40, 1.20, 0.89, 0.80, 0.72, 0.66, 2.00, 1.65, 1.30, 0.85, 0.72, 0.63, 0.55/

   DATA df/0.10, 0.20, 0.30, 0.60, 1.00, 2.00, 6.00, 10.00, 20.00, 1.0E2/

   DATA cf/0.00, 1.0E4, 5.0E4, 1.0E5, 1.5E5/

   DATA p/0.60, 0.90, 1.0, 1.0, 0.83, 0.60, 0.40, 0.25, 0.15, 0.09, 0.05/

   DATA dp/0.10, 0.15, 0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90, 1.00/

   DATA dg/0.10, 1.00, 10.0, 100.0/

   DATA vg/1.0, 1.5, 2.0, 3.0, 4.0, 6.0, 8.0, 10.0/

   DATA d50g/0.10, 0.20, 0.30, 0.40, 0.60, 0.80/

   DATA temp/32.0, 40.0, 50.0, 70.0, 80.0, 90.0, 100.0/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   db50 = Db50m
   tmpr = Tempr * 1.8 + 32.0

   !     *** fsl....fine sediment (i.e. cohesive sediment or wash) load
   !         in mg/liter ***

   Ferror = 0
   D50err = 0
   Hrerr = 0
   Velerr = 0

   IF ((db50 < d50g(1)) .OR. (db50 > d50g(6))) THEN
      Ferror = 1
      D50err = 1
   END IF
   IF ((Fhrad < dg(1)) .OR. (Fhrad > dg(4))) THEN
      Ferror = 1
      Hrerr = 1
   END IF
   IF ((V < vg(1)) .OR. (V > vg(8))) THEN
      Ferror = 1
      Velerr = 1
   END IF
   IF (Ferror == 0) THEN
      IF (tmpr < 32.0) tmpr = 32.0
      IF (tmpr > 100) tmpr = 100.0
      id1 = 0
      id2 = 0
      Loop_1_1: DO i = 1, 3
         IF ((Fhrad >= dg(i)) .AND. (Fhrad <= dg(i + 1))) THEN
            id1 = i
            id2 = i + 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
      iv1 = 0
      iv2 = 0
      Loop_1_2: DO i = 1, 7
         IF ((V >= vg(i)) .AND. (V <= vg(i + 1))) THEN
            iv1 = i
            iv2 = i + 1
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
      id501 = 0
      id502 = 0
      Loop_1_3: DO i = 1, 5
         IF ((db50 >= d50g(i)) .AND. (db50 <= d50g(i + 1))) THEN
            id501 = i
            id502 = i + 1
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
      ii(1) = id1
      ii(2) = id2
      jj(1) = iv1
      jj(2) = iv2
      kk(1) = id501
      kk(2) = id502
      DO i = 1, 2
         i1 = ii(i)
         xx(i) = log10(dg(i1))
         DO j = 1, 2
            j1 = jj(j)
            yy(j) = log10(vg(j1))
            DO k = 1, 2
               k1 = kk(k)
               zz(k) = log10(d50g(k1))
               IF (g(i1, j1, k1) > 0.0) THEN
                  x(j, k) = log10(g(i1, j1, k1))
               ELSE
                  Loop_4_4: DO j3 = j1, 7
                     IF (g(i1, j3, k1) > 0.0) EXIT Loop_4_4
                  END DO Loop_4_4
                  x(j, k) = log10(g(i1, j3, k1)) + (log10(vg(j1) / vg(j3))) &
                        & * (log10(g(i1, j3 + 1, k1) / g(i1, j3, k1))) &
                        / (log10(vg(j3 + 1) / vg(j3)))
               END IF
            END DO
         END DO
         xd = log10(db50) - zz(1)
         xn1 = x(1, 2) - x(1, 1)
         xn2 = x(2, 2) - x(2, 1)
         xdz = zz(2) - zz(1)
         xa(1) = x(1, 1) + xn1 * xd / xdz
         xa(2) = x(2, 1) + xn2 * xd / xdz
         xv = log10(V) - yy(1)
         xn3 = xa(2) - xa(1)
         xdy = yy(2) - yy(1)
         xg(i) = xa(1) + xn3 * xv / xdy
      END DO
      xn4 = xg(2) - xg(1)
      xr = log10(Fhrad) - xx(1)
      xdx = xx(2) - xx(1)
      gtuc = xg(1) + xn4 * xr / xdx
      gtuc = 10.0**gtuc

      !       *** gtuc is uncorrected gt in lb/sec/ft ***

      !       *** next apply fine sediment load and temperature
      !                                             corrections ***

      !       if (tmpr .ne. 60.) go to 210
      IF ((abs(tmpr - 60.0)) > 1.0E-5) THEN
         it1 = 0
         it2 = 0
         Loop_1_5: DO i = 1, 6
            IF ((tmpr >= temp(i)) .AND. (tmpr <= temp(i + 1))) THEN
               it1 = i
               it2 = i + 1
               EXIT Loop_1_5
            END IF
         END DO Loop_1_5
         xt(1, 1) = log10(t(it1, id1))
         xt(2, 1) = log10(t(it2, id1))
         xt(1, 2) = log10(t(it1, id2))
         xt(2, 2) = log10(t(it2, id2))
         xnt = log10(tmpr / temp(it1)) / log10(temp(it2) / temp(it1))
         xct(1) = xt(1, 1) + xnt * (xt(2, 1) - xt(1, 1))
         xct(2) = xt(1, 2) + xnt * (xt(2, 2) - xt(1, 2))
         cft = xct(1) + (xct(2) - xct(1)) * xr / xdx
         cft = 10.0**cft
      ELSE
         cft = 1.0
      END IF

      !       *** fine sediment load correction ***

      IF (Fsl > 10.0) THEN
         id1 = 0
         id2 = 0
         Loop_1_6: DO i = 1, 9
            IF ((Fhrad >= df(i)) .AND. Fhrad <= df(i + 1)) THEN
               id1 = i
               id2 = i + 1
               EXIT Loop_1_6
            END IF
         END DO Loop_1_6
         IF (Fsl <= 1.0E+5) THEN
            if1 = 0
            if2 = 0
            Loop_1_7: DO i = 1, 4
               IF ((Fsl >= cf(i)) .AND. (Fsl <= cf(i + 1))) THEN
                  if1 = i
                  if2 = i + 1
                  EXIT Loop_1_7
               END IF
            END DO Loop_1_7
         ELSE
            WRITE(Messu, 99001)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(//10X, "***** SUBROUTINE COLBY -- FSL WENT > 1.E+5")
            if1 = 4
            if2 = 5
         END IF
         xf(1, 1) = log10(f(if1, id1))
         xf(2, 2) = log10(f(if2, id2))
         xf(1, 2) = log10(f(if1, id2))
         xf(2, 1) = log10(f(if2, id1))
         xnt = (Fsl - cf(if1)) / (cf(if2) - cf(if1))
         xct(1) = xf(1, 1) + xnt * (xf(2, 1) - xf(1, 1))
         xct(2) = xf(1, 2) + xnt * (xf(2, 2) - xf(1, 2))
         xnt = log10(Fhrad / df(id1)) / log10(df(id2) / df(id1))
         cff = xct(1) + xnt * (xct(2) - xct(1))
         cff = 10.0**cff
      ELSE
         cff = 1.0
      END IF
      tcf = cft * cff - 1.0
      cfd = 1.0
      IF ((db50 < 0.20) .OR. (db50 > 0.30)) THEN
         ip1 = 0
         ip2 = 0
         Loop_1_8: DO i = 1, 10
            IF ((db50 >= dp(i)) .AND. (db50 <= dp(i + 1))) THEN
               ip1 = i
               ip2 = i + 1
               EXIT Loop_1_8
            END IF
         END DO Loop_1_8
         p2 = log10(p(ip2))
         p1 = log10(p(ip1))
         xnt = log10(db50 / dp(ip1)) / log10(dp(ip2) / dp(ip1))
         cfd = p1 + xnt * (p2 - p1)
         cfd = 10.0**cfd
      END IF
      fff = cfd * tcf
      fff = fff + 1.0
      Gsi = fff * gtuc
   END IF

END SUBROUTINE colby


SUBROUTINE sandld(Sedfg, Stcor, Isand, Vols, Srovol, Vol, Erovol, Sovol, Eovol, Nexits, Ksand, &
      & Avvele, Expsnd, Rom, Sandfg, Db50e, Hrade, Slope, Tw, Wsande, Twide, Db50m, Fsl,&
      & Rchno, Messu, Msgfl, Datim, Avdepe, Sand, Rsand, Bdsand, Sdwct2, Depscr, Rosand,&
      & Osand)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of sand/gravel
   !     variables are r4 unless otherwise stated

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sedfg
   REAL, INTENT(IN) :: Stcor
   REAL, INTENT(IN) :: Isand
   REAL(KIND=REAL64), INTENT(IN) :: Vols
   REAL, INTENT(IN) :: Srovol
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Erovol
   REAL, INTENT(IN), DIMENSION(5) :: Sovol
   REAL, INTENT(IN), DIMENSION(5) :: Eovol
   INTEGER, INTENT(IN) :: Nexits
   REAL, INTENT(IN) :: Ksand
   REAL, INTENT(IN) :: Avvele
   REAL, INTENT(IN) :: Expsnd
   REAL, INTENT(IN) :: Rom
   INTEGER, INTENT(IN) :: Sandfg
   REAL, INTENT(IN) :: Db50e
   REAL, INTENT(IN) :: Hrade
   REAL, INTENT(IN) :: Slope
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Wsande
   REAL, INTENT(IN) :: Twide
   REAL, INTENT(IN) :: Db50m
   REAL, INTENT(IN) :: Fsl
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: Avdepe
   REAL, INTENT(INOUT) :: Sand
   REAL, INTENT(OUT) :: Rsand
   REAL, INTENT(INOUT) :: Bdsand
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Sdwct2
   REAL, INTENT(OUT) :: Depscr
   REAL, INTENT(OUT) :: Rosand
   REAL, INTENT(OUT), DIMENSION(5) :: Osand

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SEDFG  - sediment activity flag
   !     STCOR  - stage correction / threshold for conc calc
   !     ISAND  - ???
   !     VOLS   - ???
   !     SROVOL - ???
   !     VOL    - volume of water in reach above bed
   !     EROVOL - ???
   !     SOVOL  - ???
   !     EOVOL  - ???
   !     NEXITS - number of exits from the operation
   !     KSAND  - ???
   !     AVVELE - ???
   !     EXPSND - ???
   !     ROM    - ???
   !     SANDFG - ???
   !     DB50E  - ???
   !     HRADE  - ???
   !     SLOPE  - ???
   !     TW     - water temperature in degrees C
   !     WSANDE - ???
   !     TWIDE  - ???
   !     DB50M  - ???
   !     FSL    - ???
   !     RCHNO  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     AVDEPE - ???
   !     SAND   - ???
   !     RSAND  - ???
   !     BDSAND - ???
   !     SDWCT2 - ???
   !     DEPSCR - ???
   !     ROSAND - ???
   !     OSAND  - ???
   !     DATIM  - date and time

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: d50err, ferror, hrerr, n, sclu, sgrp, velerr
   REAL :: gsi, prosnd, psand, pscour, sands, scour

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL colby, omsg, omstd, omsti, omstr, toffal

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 345
   !     save starting concentration value
   sands = Sand

   IF (Vol <= 0.0) THEN
      !       rchres is dry; set sand equal to an undefined number

      Sand = -1.0E30
      Rsand = 0.0

      !       calculate total amount of sand settling out during interval;
      !       this is equal to sand inflow + sand initially present

      scour = REAL(-Isand - (sands * Vols), KIND=KIND(scour))

      !       update bed storage

      Bdsand = Bdsand - scour

      !       assume zero outflow of sand

      Rosand = 0.0
      DO n = 1, 5
         Osand(n) = 0.0
      END DO

      !       rchres contains water

   ELSE IF (Rom > 0.0 .AND. Avdepe > 0.17) THEN

      !         there is outflow from the rchres- perform advection

      !         calculate potential value of sand

      !         casentry sandfg
      SELECT CASE (Sandfg)
      CASE (1)
      CASE (2)

         !         case 2 colby equation
         CALL colby(Avvele, Db50m, Hrade, Fsl, Messu, Tw, gsi, ferror, d50err, hrerr, velerr)

         IF (ferror == 1) THEN
            !             fatal error ocurred in colby method- one or more
            !             variables went outside valid range- warn and switch to
            !             toffaleti method

            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(Db50m)
            CALL omstr(Hrade)
            CALL omstr(Avvele)
            sgrp = 3
            CALL omsg(Messu, Msgfl, sclu, sgrp, Sdwct2(2))

            !             switch to toffaleti method

            CALL toffal(Avvele, Db50e, Hrade, Slope, Tw, Wsande, gsi)
         END IF

         !           convert potential sand transport rate to conc in mg/l
         psand = (gsi * Twide * 10.5) / Rom
         GOTO 50
      CASE (3)

         !         case 3 input power function
         psand = Ksand * Avvele**Expsnd
         GOTO 50
      END SELECT

      !         case 1 toffaleti equation
      CALL toffal(Avvele, Db50e, Hrade, Slope, Tw, Wsande, gsi)
      !           convert potential sand transport rate to a concentration
      !           in mg/l
      psand = (gsi * Twide * 10.5) / Rom

      !         endcase

      !         calculate potential outflow of sand during ivl

      50 prosnd = (sands * Srovol) + (psand * Erovol)

      !         calculate potential scour from, or to deposition , bed
      !         storage
      !         scour is expressed as qty.vol/l.ivl

      pscour = REAL((Vol * psand) - (Vols * sands) + prosnd - Isand, KIND=KIND(pscour))

      IF (pscour < Bdsand) THEN
         !           potential scour is satisfied by bed storage; new conc.
         !           of sandload is potential conc.

         scour = pscour
         Sand = psand
         Rsand = REAL(Sand * Vol, KIND=KIND(Rsand))
         Bdsand = Bdsand - scour
      ELSE
         !           potential scour cannot be satisfied; all of the
         !           available bed storage is scoured

         scour = Bdsand
         Bdsand = 0.0

         !           calculate new conc. of suspended sandload

         Sand = REAL((Isand + scour + sands * (Vols - Srovol)) / (Vol + Erovol), KIND=KIND(Sand))

         !           calculate new storage of suspended sandload
         Rsand = REAL(Sand * Vol, KIND=KIND(Rsand))
      END IF

      !         calculate total amount of sand leaving rchres during ivl

      Rosand = Srovol * sands + Erovol * Sand

      IF (Nexits > 1) THEN
         !           calculate amount of sand leaving through each exit gate;
         !           osand is expressed as qty.vol/l.ivl

         DO n = 1, Nexits
            Osand(n) = Sovol(n) * sands + Eovol(n) * Sand
         END DO
      END IF
   ELSE
      !         no outflow (still water) or water depth less than two inches
      Sand = 0.0
      Rsand = 0.0
      scour = REAL(-Isand - (sands * Vols), KIND=KIND(scour))
      Bdsand = Bdsand - scour
      Rosand = 0.0
      DO n = 1, 5
         Osand(n) = 0.0
      END DO
   END IF

   !       water level is low and using option, don't recalc concentration
   IF (Sedfg == 2 .AND. Avdepe < Stcor) Sand = sands

   !     calculate depth of bed scour or deposition; positive for
   !     deposition
   Depscr = -scour

END SUBROUTINE sandld


SUBROUTINE sedacc(Frmrow, Torow)
   USE hspf_scratch_crhse, ONLY: &
         nexits, &
         sdcf1, &
         sdcf2, &
         sdcf3, &
         sdif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module section sedtrn for printout
   !     handle flux groups dealing with reach-wide variables

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   CALL accvec(i4, SDif(1, Frmrow), SDif(1, Torow))
   CALL accvec(i4, SDcf1(1, Frmrow), SDcf1(1, Torow))
   CALL accvec(i4, SDcf2(1, Frmrow), SDcf2(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 4
         CALL accvec(NExits, SDcf3(1, i, Frmrow), SDcf3(1, i, Torow))
      END DO
   END IF

END SUBROUTINE sedacc


SUBROUTINE sedprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_crhse, ONLY: &
         beddep, &
         bflag, &
         datim, &
         messu, &
         msgfl, &
         nexits, &
         pflag, &
         rchno, &
         rsed, &
         sdcf1, &
         sdcf2, &
         sdcf3, &
         sdif, &
         sdst, &
         sdwct1, &
         ssed, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance and print out results
   !     Note: unless otherwise stated, local arrays have same dimensions
   !      as corresponding arrays in osv, except for dropping of dimension
   !      lev, where applicable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i10, i2, i3, i4, ix, j, jlen, l
   REAL, DIMENSION(29 + NExits * 4) :: aprint
   REAL :: bsedst, dif, facta, factb, lfacta, pbeddp, ssedst
   CHARACTER(16), DIMENSION(4) :: ccflx1, ccflx2, ccflx3, ciflx, cssed
   CHARACTER(256), DIMENSION(29 + NExits * 4) :: chead
   INTEGER, DIMENSION(29 + NExits * 4) :: clen
   CHARACTER(16), DIMENSION(10) :: crsed
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(4) :: pcflx1, pcflx2, piflx
   REAL, DIMENSION(5, 4) :: pcflx3
   REAL, DIMENSION(3) :: prsd, prsds
   REAL, DIMENSION(10) :: prsed
   CHARACTER(16) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99006 FORMAT(/, 5X, "STORAGES (TONNES)", 25X, "SAND      SILT      CLAY", "     TOTAL")

   EXTERNAL balchk, binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i10 = 10

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cssed(1) = "SSED-SAND"
   cssed(2) = "SSED-SILT"
   cssed(3) = "SSED-CLAY"
   cssed(4) = "SSED-TOT"
   crsed(1) = "RSED-SUSP-SAND"
   crsed(2) = "RSED-SUSP-SILT"
   crsed(3) = "RSED-SUSP-CLAY"
   crsed(4) = "RSED-BED-SAND"
   crsed(5) = "RSED-BED-SILT"
   crsed(6) = "RSED-BED-CLAY"
   crsed(7) = "RSED-TOT-SAND"
   crsed(8) = "RSED-TOT-SILT"
   crsed(9) = "RSED-TOT-CLAY"
   crsed(10) = "RSED-TOT-TOT"
   ccflx3(1) = "OSED-SAND"
   ccflx3(2) = "OSED-SILT"
   ccflx3(3) = "OSED-CLAY"
   ccflx3(4) = "OSED-TOT"
   ciflx(1) = "ISED-SAND"
   ciflx(2) = "ISED-SILT"
   ciflx(3) = "ISED-CLAY"
   ciflx(4) = "ISED-TOT"
   ccflx1(1) = "DEPSCOUR-SAND"
   ccflx1(2) = "DEPSCOUR-SILT"
   ccflx1(3) = "DEPSCOUR-CLAY"
   ccflx1(4) = "DEPSCOUR-TOT"
   ccflx2(1) = "ROSED-SAND"
   ccflx2(2) = "ROSED-SILT"
   ccflx2(3) = "ROSED-CLAY"
   ccflx2(4) = "ROSED-TOT"

   !     Convert quantities from internal to external units, calculate
   !     Materials balance and print out results

   !       assign values to parameters used for conversion from internal to
   !       external units

   IF (Unitfg == 1) THEN
      !       printout is in english system
      IF (UUnits == 1) THEN
         !         english to english

         facta = 3.121E-08
         factb = 0.0
         lfacta = 1.0
      ELSE
         !         metric to english
         facta = 1.1E-06
         factb = 0.0
         lfacta = 3.28
      END IF
      !       printout is in metric system
   ELSE IF (UUnits == 1) THEN
      !         english to metric
      facta = 2.83E-08
      factb = 0.0
      lfacta = 0.305
   ELSE
      !         metric to metric
      facta = 1.0E-06
      factb = 0.0
      lfacta = 1.0
   END IF

   !     convert variables to external units

   !     rchres-wide variables

   !     state variables

   CALL trnvec(i10, RSed(1), facta, factb, prsed(1))

   ssedst = prsed(1) + prsed(2) + prsed(3)
   bsedst = prsed(4) + prsed(5) + prsed(6)
   pbeddp = BEddep * lfacta

   !     inflow fluxes

   CALL trnvec(i4, SDif(1, Lev), facta, factb, piflx(1))

   !     storages

   prsd(1) = REAL(SDst(1, 1) * facta + factb, KIND=KIND(prsd(1)))
   prsd(2) = REAL(SDst(2, 1) * facta + factb, KIND=KIND(prsd(2)))
   prsd(3) = REAL(SDst(3, 1) * facta + factb, KIND=KIND(prsd(3)))

   prsds(1) = REAL(SDst(1, Lev) * facta + factb, KIND=KIND(prsds(1)))
   prsds(2) = REAL(SDst(2, Lev) * facta + factb, KIND=KIND(prsds(2)))
   prsds(3) = REAL(SDst(3, Lev) * facta + factb, KIND=KIND(prsds(3)))

   !     computed fluxes

   CALL trnvec(i4, SDcf1(1, Lev), facta, factb, pcflx1(1))

   CALL trnvec(i4, SDcf2(1, Lev), facta, factb, pcflx2(1))

   IF (NExits > 1) THEN

      !       exit-specific variables

      DO i = 1, 4
         CALL trnvec(NExits, SDcf3(1, i, Lev), facta, factb, pcflx3(1, i))
      END DO
   END IF

   !     do printout on unit printu

   IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** SEDTRN ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")
      WRITE(Printu, 99003)
      99003 FORMAT(47X, "SAND      SILT      CLAY     TOTAL")
      WRITE(Printu, 99004) SSed
      99004 FORMAT(5X, "CONC. IN SUSPENSION (MG/L)", 10X, 4G10.3)

      IF (Unitfg == 1) THEN
         !         english
         WRITE(Printu, 99005)
      ELSE
         !         metric
         WRITE(Printu, 99005)
      END IF

      WRITE(Printu, 99007)(prsed(l), l = 1, 3), ssedst
      99007 FORMAT(14X, "SUSPENSION", 17X, 1P4E10.3)
      WRITE(Printu, 99008)(prsed(l), l = 4, 6), bsedst
      99008 FORMAT(14X, "BED", 24X, 1P4E10.3)
      WRITE(Printu, 99009)(prsed(l), l = 7, 10)
      99009 FORMAT(14X, "TOTAL", 22X, 1P4E10.3)

      IF (Unitfg == 1) THEN
         !         english
         WRITE(Printu, 99010) pbeddp
         99010 FORMAT(/, 5X, "BED DEPTH (FT)", 22X, 1F10.2)
         WRITE(Printu, 99011)
         99011 FORMAT(/, 3X, "FLUXES (TONS)", 31X, "SAND      SILT      CLAY", "     TOTAL")
      ELSE
         !         metric
         WRITE(Printu, 99012) pbeddp
         99012 FORMAT(/, 5X, "BED DEPTH (M)", 23X, 1F10.2)
         WRITE(Printu, 99013)
         99013 FORMAT(/, 3X, "FLUXES (TONNES)", 29X, "SAND      SILT      CLAY", "     TOTAL")
      END IF

      WRITE(Printu, 99014) piflx
      99014 FORMAT(/, 5X, "TOTAL INFLOWS", 23X, 1P4E10.3)
      WRITE(Printu, 99015) pcflx1
      99015 FORMAT(5X, "DEPOSITION/SCOUR", 20X, 1P4E10.3)
      WRITE(Printu, 99016) pcflx2
      99016 FORMAT(5X, "TOTAL OUTFLOWS", 22X, 1P4E10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = SSed(i)
         chead(acnt) = cssed(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = prsed(i)
         chead(acnt) = crsed(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = ssedst
      chead(acnt) = "RSED-SUSP-TOT"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 4, 6
         acnt = acnt + 1
         aprint(acnt) = prsed(i)
         chead(acnt) = crsed(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = bsedst
      chead(acnt) = "RSED-BED-TOT"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 7, 10
         acnt = acnt + 1
         aprint(acnt) = prsed(i)
         chead(acnt) = crsed(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = pbeddp
      chead(acnt) = "BEDDEP"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = piflx(i)
         chead(acnt) = ciflx(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pcflx2(i)
         chead(acnt) = ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (NExits > 1) THEN
      !       write outflows by exit
      IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
         WRITE(Printu, 99017)
         99017 FORMAT(/, 5X, "OUTFLOWS FOR EACH EXIT:")
         DO i = 1, NExits
            WRITE(Printu, 99018) i, (pcflx3(i, j), j = 1, 4)
            99018 FORMAT(7X, "EXIT", i2, 28X, 1P4E10.3)
         END DO
      END IF
      IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            DO j = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx3(i, j)
               chead(acnt) = trim(ccflx3(j)) // "-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END DO
      END IF
   END IF

   !     material balance check

   IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
      WRITE(Printu, 99019)
      99019 FORMAT(/, 31X, "FOR SAND, SILT, CLAY")
   END IF
   IF (Unitfg == 1) THEN
      !       english
      unitid = "    TONS"
   ELSE
      !       metric
      unitid = "  TONNES"
   END IF

   DO i = 1, 3

      !       calculate net quantity of material entering rchres
      dif = piflx(i) - pcflx2(i)

      CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, prsds(i), prsd(i), piflx(i), dif, &
            & unitid, i, SDwct1(1, i))
   END DO
   IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
      CALL exdate(DAtim, exdat)
      !       write binary output
      IF (BFlag(5) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'SEDTRN  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "SEDTRN  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(5) = -BFlag(5)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'SEDTRN  ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "SEDTRN  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99005 FORMAT(/, 5X, "STORAGES (TONS)", 27X, "SAND      SILT      CLAY", "     TOTAL")

END SUBROUTINE sedprt


SUBROUTINE sedrb
   USE hspf_scratch_crhse, ONLY: &
         depscr, &
         depsfp, &
         ised, &
         ivl1, &
         nexits, &
         osed, &
         osedfp, &
         rcsdfp, &
         rosdfp, &
         rosed
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section sedtrn

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      IF (DEpsfp(i) >= 1) PAd(DEpsfp(i) + IVl1) = DEpscr(i)
      IF (ROsdfp(i) >= 1) PAd(ROsdfp(i) + IVl1) = ROsed(i)
      IF (RCsdfp(i) >= 1) PAd(RCsdfp(i) + IVl1) = ISed(i)
   END DO

   IF (NExits > 1) THEN
      DO j = 1, 4
         DO i = 1, NExits
            !           quantities belonging to exit i
            IF (OSedfp(i, j) >= 1) PAd(OSedfp(i, j) + IVl1) = OSed(i, j)
         END DO
      END DO
   END IF

END SUBROUTINE sedrb


SUBROUTINE sedrp
   USE hspf_scratch_crhse, ONLY: &
         bddpfp, &
         beddep, &
         ivl1, &
         rsed, &
         rsedfp, &
         ssed, &
         ssedfp, &
         tsed, &
         tsedfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section sedtrn

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      IF (SSedfp(i) >= 1) PAd(SSedfp(i) + IVl1) = SSed(i)
   END DO
   DO i = 1, 10
      IF (RSedfp(i) >= 1) PAd(RSedfp(i) + IVl1) = RSed(i)
   END DO
   DO i = 1, 3
      IF (TSedfp(i) >= 1) PAd(TSedfp(i) + IVl1) = TSed(i)
   END DO
   IF (BDdpfp >= 1) PAd(BDdpfp + IVl1) = BEddep

END SUBROUTINE sedrp


SUBROUTINE sedrst(Lev)
   USE hspf_scratch_crhse, ONLY: &
         nexits, &
         sdcf1, &
         sdcf2, &
         sdcf3, &
         sdif, &
         sdst
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for module section sedtrn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SED2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4
   REAL :: rzero

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle flux groups dealing with reach-wide variables

   rzero = 0.0
   i4 = 4
   CALL setvec(i4, rzero, SDif(1, Lev))
   CALL setvec(i4, rzero, SDcf1(1, Lev))
   CALL setvec(i4, rzero, SDcf2(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 4
         CALL setvec(NExits, rzero, SDcf3(1, i, Lev))
      END DO
   END IF

   !     keep present sediment storages in state variable array used
   !     for material balance check
   DO i = 1, 3
      SDst(i, Lev) = SDst(i, 1)
   END DO

END SUBROUTINE sedrst


SUBROUTINE toffal(V, Fdiam, Fhrad, Slope, Tempr, Vset, Gsi)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This subroutine uses toffaleti's method to calculate the capacity
   !     of the flow to transport sand.
   !      called by: sandld

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: V
   REAL, INTENT(IN) :: Fdiam
   REAL, INTENT(IN) :: Fhrad
   REAL, INTENT(IN) :: Slope
   REAL, INTENT(IN) :: Tempr
   REAL, INTENT(IN) :: Vset
   REAL, INTENT(INOUT) :: Gsi

   !  + + + ARGUMENT DEFINITIONS + + +
   !     V     - average velocity of flow (ft/s)
   !     FDIAM - median bed sediment diameter (ft)
   !     FHRAD - hydraulic radius (ft)
   !     SLOPE - energy or river bed slope
   !     TEMPR - water temperature (deg c)
   !     VSET  - settling velocity (ft/s)
   !     GSI   - total capacity of the rchres (tons/day.ft)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ac, ack4, afunc, c2d, cli, cmi, cnv, cz, d65, fd11, fd25, gsb, gsl, gsm, gsu, k4, &
         & k4func, oczl, oczm, oczu, p1, rprime, tmpr, tt, ustar, vis, zi, zinv, zm, zn, zo, zo2, &
         & zp, zq

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Convert water temp from degrees c to degrees f

   tmpr = Tempr * 1.80 + 32.0

   !     For water temperatures greater than 32f and less than 100f
   !     The kinematic viscosity can be written as the following:

   vis = 4.106E-4 * (tmpr**(-0.864))

   !     Assuming the d50 grain size is approximately equal to the
   !     Geometric mean grain size and sigma-g = 1.5, the d65 grain
   !     Size can be determined as 1.17*d50.

   d65 = 1.17 * Fdiam
   cnv = 0.1198 + 0.00048 * tmpr
   cz = 260.67 - 0.667 * tmpr
   tt = 1.10 * (0.051 + 0.00009 * tmpr)
   zi = Vset * V / (cz * Fhrad * Slope)
   IF (zi < cnv) zi = 1.5 * cnv

   !     The manning-strickler equation is used here to
   !     Determine the hydraulic radius component due to
   !     Grain roughness (r').  taken from the 1975 asce
   !     "sedimentation engineering",pg. 128.

   rprime = ((V**1.5) * (d65**0.25) / (Slope**0.75)) * 0.00349
   ustar = (rprime * Slope * 32.2)**0.5
   afunc = (vis * 1.0E5)**0.333 / (10.0 * ustar)
   IF (afunc <= 0.500) THEN
      ac = (afunc / 4.89)**(-1.45)
   ELSE IF (afunc <= 0.660) THEN
      ac = (afunc / 0.0036)**0.67
   ELSE IF (afunc <= 0.720) THEN
      ac = (afunc / 0.29)**4.17
   ELSE IF (afunc <= 1.25) THEN
      ac = 48.0
   ELSE IF (afunc > 1.25) THEN
      ac = (afunc / 0.304)**2.74
   END IF

   k4func = afunc * Slope * d65 * 1.0E5
   IF (k4func <= 0.24) THEN
      k4 = 1.0
   ELSE IF (k4func <= 0.35) THEN
      k4 = (k4func**1.10) * 4.81
   ELSE IF (k4func > 0.35) THEN
      k4 = (k4func**(-1.05)) * 0.49
   END IF

   ack4 = ac * k4
   IF (ack4 - 16.0 < 0.0) THEN
      ack4 = 16.0
      k4 = 16.0 / ac
   END IF
   oczu = 1.0 + cnv - 1.5 * zi
   oczm = 1.0 + cnv - zi
   oczl = 1.0 + cnv - 0.756 * zi
   zinv = cnv - 0.758 * zi
   zm = -zinv
   zn = 1.0 + zinv
   zo = -0.736 * zi
   zp = 0.244 * zi
   zq = 0.5 * zi

   !     Cli has been multiplied by 1.0e30 to keep it from
   !     Exceeding the computer overflow limit

   cli = 5.6E+22 * oczl * (V**2.333) / Fhrad**(zm) / ((tt * ac * k4 * Fdiam)**1.667) / (1.0 + cnv) &
         & / ((Fhrad / 11.24)**(zn) - (2.0 * Fdiam)**oczl)

   zo2 = zo / 2.0
   p1 = (2.0 * Fdiam / Fhrad)**zo2
   c2d = cli * p1
   c2d = c2d * p1 / 1.0E+30

   !     Check to see if the calculated value is reasonable
   !     (< 100.0), and adjust it if it is not.

   IF (c2d > 100.0) cli = cli * 100.0 / c2d

   !     Cmi has been multiplied by 1.0e30 to keep it from
   !     Exceeding the computer overflow limit

   cmi = 43.2 * cli * (1.0 + cnv) * V * (Fhrad**(zm))

   !     Calculate transport capacity of the upper layer

   fd11 = Fhrad / 11.24
   fd25 = Fhrad / 2.5
   gsu = (cmi * (fd11**(zp)) * (fd25**(zq)) * (Fhrad**(oczu) - (fd25**(oczu)))) / (oczu * 1.0E+30)

   !     Calculate the capacity of the middle layer

   gsm = (cmi * (fd11**(zp)) * ((fd25**(oczm)) - (fd11**(oczm)))) / (oczm * 1.0E+30)

   !     Calculate the capacity of the lower layer

   gsl = (cmi * ((fd11**(zn)) - ((2.0 * Fdiam)**(oczl)))) / (oczl * 1.0E+30)

   !     Calculate the capacity of the bed layer

   gsb = (cmi * ((2.0 * Fdiam)**(zn))) / 1.0E+30

   !     Total capacity of the rchres (gsi has units of tons/day/ft)

   Gsi = gsu + gsm + gsl + gsb

   IF (Gsi <= 0.0) Gsi = 0.0

END SUBROUTINE toffal
