SUBROUTINE piwtgs(Outlev)
   USE hspf_scratch_cilig, ONLY: &
         awtf, &
         awtfm, &
         bwtf, &
         bwtfm, &
         csnofg, &
         elevgc, &
         igst1, &
         iwatfg, &
         lifac, &
         messu, &
         uunits, &
         wtfvfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section iwtgas

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interp output level

   !  + + + COMMON BLOCKS + + +
   !      + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: elev
   INTEGER, DIMENSION(2) :: ival
   INTEGER :: nval, tbno, tbsb
   REAL, DIMENSION(3) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Outlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION IWTGAS")
   END IF

   !     process values in table-type iwt-parm1
   tbno = 25
   tbsb = 1
   nval = 2
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   WTfvfg = ival(1)

   IF (IWatfg == 0) CSnofg = ival(2)

   !     process values in table-type iwt-parm2
   tbno = 26
   tbsb = 1
   nval = 3
   CALL rtable(tbno, tbsb, nval, UUnits, rval)
   elev = rval(1)

   !     compute factor for correcting dissolved gas
   !     saturated concentrations for altitude
   ELevgc = ((288.0 - 0.00198 * elev) / 288.0)**5.256

   !     dissolved gas concentrations in interflow and groundwater
   AWtf = rval(2)
   BWtf = rval(3)

   !     process values in table-type lat-factor
   tbno = 27
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, LIfac)

   IF (WTfvfg == 1) THEN
      !       check for monthly values of awtf - table-type mon-awtf
      tbno = 28
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, AWtfm)
   END IF

   IF (WTfvfg == 1) THEN
      !       check for monthly values of bwtf -
      !       table-type mon-bwtf
      tbno = 29
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, BWtfm)
   END IF

   !     initial values - table-type iwt-init
   tbno = 30
   tbsb = 1
   nval = 3
   CALL rtable(tbno, tbsb, nval, UUnits, IGst1)

   IF (Outlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION IWTGAS")
   END IF

END SUBROUTINE piwtgs


SUBROUTINE iwtgas
   USE hspf_scratch_cilig, ONLY: &
         airtc, &
         airtfg, &
         airtfp, &
         airtmp, &
         awtf, &
         awtfm, &
         bwtf, &
         bwtfm, &
         csnofg, &
         datim, &
         day, &
         dayfg, &
         elevgc, &
         ivl1, &
         iwatfg, &
         lifac, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nxtmon, &
         slcofp, &
         sldofp, &
         slico2, &
         slidox, &
         slifp, &
         slitfp, &
         slitmp, &
         snowfg, &
         soco2, &
         soco2m, &
         sodox, &
         sodoxm, &
         sofp, &
         soht, &
         sotmp, &
         surli, &
         suro, &
         wtfvfg, &
         wyfp, &
         wyield
   USE hspf_scratch_state, ONLY: pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate water temperature, dissolved oxygen, and carbon
   !     dioxide in the outflows from a impervious land
   !     segment. calculate associated fluxes through exit gate

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: abstmp, dummy
   INTEGER :: flgval, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"IMPLND", "IWTGAS"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts

   !     + + + LOCAL VARIABLES + + + +

   !     + + + FUNCTIONS + + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get hydrological time series
   IF (IWatfg == 0) THEN
      !       get time series from inpad
      !THJ        SURO= PAD(SOFP+IVL1)
      reqfg = 3
      msecnm = "IWATER"
      tsnam = "SURO  "
      CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUro)
      IF (SLifp >= 1) THEN
         !         surface lateral inflow present
         SUrli = PAd(SLifp + IVl1)
      ELSE
         !         no surface lateral inflow
         SUrli = 0.0
      END IF
      !     ELSE
      !       suro, and optionally surli, are available from iwater
   END IF

   IF (AIrtfg == 0) THEN
      !       get air temperature in deg f from the inpad
      !THJ        AIRTMP= PAD(AIRTFP+IVL1)
      reqfg = 2
      tsnam = "AIRTMP"
      CALL hreqts(AIrtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AIrtmp)
      !       air temperatures, in degrees f, are available from section atemp
   END IF

   !     convert to centigrade
   AIrtc = (AIrtmp - 32.0) * 0.555

   !     get surface lateral inflow temp and concentrations
   IF (SUrli > 0.0) THEN
      !       there is lateral inflow
      IF (SLitfp >= 1) THEN
         !         there is temperature of surface lateral inflow
         SLitmp = PAd(SLitfp + IVl1)
      ELSE
         !         no defined temp for surface lateral inflow
         SLitmp = -1.0E30
      END IF
      IF (SLdofp >= 1) THEN
         !         there is do conc of surface lateral inflow
         SLidox = PAd(SLdofp + IVl1)
      ELSE
         !         no defined do conc for surface lateral inflow
         SLidox = -1.0E30
      END IF
      IF (SLcofp >= 1) THEN
         !         there is co2 conc of surface lateral inflow
         SLico2 = PAd(SLcofp + IVl1)
      ELSE
         !         no defined temp for surface lateral inflow
         SLico2 = -1.0E30
      END IF
   ELSE
      !       no surface lateral inflow
      SLitmp = -1.0E30
      SLidox = -1.0E30
      SLico2 = -1.0E30
   END IF

   !     obtain latest values for temperature calculation parameters
   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      IF (WTfvfg == 1) THEN
         !         water temperature regression parameters are allowed to
         !         vary throughout the year
         !         interpolate for the daily values
         !         linearly interpolate awtf between two values from the
         !         monthly array awtfm(12)
         AWtf = dayval(AWtfm(MOn), AWtfm(NXtmon), DAy, NDays)
         !         linearly interpolate bwtf between two values from the
         !         monthly array bwtfm(12)
         BWtf = dayval(BWtfm(MOn), BWtfm(NXtmon), DAy, NDays)
         !         water temperature regression parameters do not vary
         !         throughout the year. values for awtf and bwtf have been
         !         supplied by the run interpreter
      END IF
   END IF

   IF (SUro > 0.0) THEN
      !       there is surface outflow

      !       calculate impervious surface outflow temperature - in deg. c
      SOtmp = AWtf + BWtf * AIrtc

      !         don't let water temp drop below 0.5 deg c
      IF (SOtmp < 0.5) SOtmp = 0.5

      IF (CSnofg == 1) THEN
         !         effects of snow are considered
         !         adjust surface outflow temperature if snowmelt is occurring
         IF (SNowfg == 0) THEN
            !           section SNOW inactive - need time series
            !THJ            WYIELD= PAD(WYFP+IVL1)
            reqfg = 5
            tsnam = "WYIELD"
            msecnm = "SNOW  "
            CALL hreqts(WYfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, CSnofg, WYield)
            !           wyield is available from snow
         END IF
         !           snowmelt is occurring - use min temp
         IF (WYield > 0.0) SOtmp = 0.5
      END IF

      !       calculate dissolved oxygen and carbon dioxide concentrations
      !       in impervious surface runoff - units are mg/l of do and
      !       and mg c/l of co2

      !       oxygen calculation
      dummy = SOtmp * (0.007991 - 0.77774E-4 * SOtmp)
      SOdox = (14.652 + SOtmp * (-0.41022 + dummy)) * ELevgc

      !       carbon dioxide calculation
      abstmp = SOtmp + 273.16
      dummy = 2385.73 / abstmp - 14.0184 + 0.0152642 * abstmp
      SOco2 = 10.0**dummy * 3.16E-04 * ELevgc * 12000.0

      IF ((SUrli > 0.0) .AND. (LIfac(2) > 0.0)) THEN
         !         check for effects of lateral inflow

         !           there is temperature of surface lateral inflow
         IF (SLitmp >= -1.0E10) SOtmp = SLitmp * LIfac(2) + SOtmp * (1.0 - LIfac(2))
         !           there is do conc of surface lateral inflow
         IF (SLidox >= 0.0) SOdox = SLidox * LIfac(2) + SOdox * (1.0 - LIfac(2))
         !           there is co2 conc of surface lateral inflow
         IF (SLico2 >= 0.0) SOco2 = SLico2 * LIfac(2) + SOco2 * (1.0 - LIfac(2))
      END IF
   ELSE
      !       for zero outflow, report outflow temps and concentrations as "undefined"
      SOtmp = -1.0E30
      SOdox = -1.0E30
      SOco2 = -1.0E30
   END IF

   !     compute outflow of heat energy in water - units are deg. c-in./ivl
   SOht = SOtmp * SUro

   !     calculate outflow mass of dox - units are mg-in./l-ivl
   SOdoxm = SOdox * SUro

   !     calculate outflow mass of co2 - units are mg-in./l-ivl
   SOco2m = SOco2 * SUro

END SUBROUTINE iwtgas


SUBROUTINE iwgacc(Frmrow, Torow)
   USE hspf_scratch_cilig, ONLY: &
         igcf1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section iwtgas

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i3

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   CALL accvec(i3, IGcf1(1, Frmrow), IGcf1(1, Torow))

END SUBROUTINE iwgacc


SUBROUTINE iwgprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cilig, ONLY: &
         bflag, &
         datim, &
         igcf1, &
         lsno, &
         pflag, &
         slcofp, &
         sldofp, &
         slico2, &
         slidox, &
         slitfp, &
         slitmp, &
         soco2, &
         sodox, &
         sotmp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units.
   !     Note: local arrays have identical sizes and structures to the
   !     corresponding arrays in the osv apart from dropping
   !     the dimension lev for fluxes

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i0, i1, latfg
   REAL, DIMENSION(9) :: aprint
   CHARACTER(256), DIMENSION(9) :: chead
   INTEGER, DIMENSION(9) :: clen
   REAL :: efacta, mfacta, pcflx1, pcflx2, pcflx3, plitmp, pstat, tfacta, tfactb
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     initialize array counter for binary printout
   acnt = 0

   !     assign values to parameters used for conversion from internal
   !     to external units

   IF (Unitfg == 1) THEN
      !       english system
      !       parameters for variables with energy units
      efacta = 407960.0

      !       parameters for variables with temperature units
      tfacta = 1.8
      tfactb = 32.0

      !       parameters for variables for dissolved gases with mass units
      mfacta = 0.2266
   ELSE
      !       metric system
      !       parameters for variables with energy units
      efacta = 253900.0

      !       parameters for variables with temperature units
      tfacta = 1.0
      tfactb = 0.0

      !       parameters for variables for dissolved gases with mass units
      mfacta = 0.2540
   END IF

   latfg = 0
   !       some lateral inflow defined
   IF ((SLitfp >= 1) .OR. (SLdofp >= 1) .OR. (SLcofp >= 1)) latfg = 1

   IF (SLitmp > -1.0E+29) THEN
      !       convert to printout units
      plitmp = SLitmp * tfacta + tfactb
   ELSE
      !       leave undefined value alone
      plitmp = SLitmp
   END IF
   IF (SOtmp > -1.0E+29) THEN
      !       convert to printout units
      pstat = SOtmp * tfacta + tfactb
   ELSE
      !       leave undefined value alone
      pstat = SOtmp
   END IF

   !     state variables with concentration units do not
   !     have to be converted

   !     fluxes - energy units
   pcflx1 = IGcf1(1, Lev) * efacta
   !     fluxes - mass units
   pcflx2 = IGcf1(2, Lev) * mfacta
   pcflx3 = IGcf1(3, Lev) * mfacta

   IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** IWTGAS ***")
   END IF

   IF (latfg == 0) THEN
      !       no lateral inflow state variables
      IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
         WRITE(Printu, 99002)
         99002 FORMAT(/, "   STATE VARIABLES", 13X, "WATER TEMP", 11X, &
               &"DISSOLVED:   OXYGEN      CARBON DIOXIDE")
         WRITE(Printu, 99003)
         99003 FORMAT(36X, "SOTMP", 25X, "SODOX", 15X, "SOCO2")

         IF (Unitfg == 1) THEN
            !           english
            WRITE(Printu, 99004)
            99004 FORMAT(36X, "DEG F", 26X, "MG/L", 11X, "MG OF C/L")
         ELSE
            !           metric
            WRITE(Printu, 99005)
            99005 FORMAT(36X, "DEG C", 26X, "MG/L", 11X, "MG OF C/L")
         END IF

         WRITE(Printu, 99006) pstat, SOdox, SOco2
         99006 FORMAT(31X, g10.3, 10X, 2(10X, g10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
         !         compile values for direct access printout
         acnt = acnt + 1
         aprint(acnt) = pstat
         chead(acnt) = "SOTMP"
         clen(acnt) = 5
         acnt = acnt + 1
         aprint(acnt) = SOdox
         chead(acnt) = "SODOX"
         clen(acnt) = 5
         acnt = acnt + 1
         aprint(acnt) = SOco2
         chead(acnt) = "SOCO2"
         clen(acnt) = 5
      END IF
   ELSE
      !       no lateral inflow state variables
      IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT(/, "   STATE VARIABLES", 13X, "WATER TEMP", 11X, &
               &"DISSOLVED:   OXYGEN                CARBON DIOXIDE")
         WRITE(Printu, 99008)
         99008 FORMAT(31X, "    SLITMP     SOTMP", 10X, "    SLIDOX     SODOX", &
               "    SLICO2     SOCO2")

         IF (Unitfg == 1) THEN
            !           english
            WRITE(Printu, 99009)
            99009 FORMAT(31X, "     DEG F     DEG F", 10X, "      MG/L      MG/L", &
                  &" MG OF C/L MG OF C/L")
         ELSE
            !           metric
            WRITE(Printu, 99010)
            99010 FORMAT(31X, "     DEG C     DEG C", 10X, "      MG/L      MG/L", &
                  &" MG OF C/L MG OF C/L")
         END IF

         WRITE(Printu, 99011) plitmp, pstat, SLidox, SOdox, SLico2, SOco2
         99011 FORMAT(31X, 2G10.3, 10X, 4G10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = plitmp
         chead(acnt) = "SLITMP"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = pstat
         chead(acnt) = "SOTMP"
         clen(acnt) = 5
         acnt = acnt + 1
         aprint(acnt) = SLidox
         chead(acnt) = "SLIDOX"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = SOdox
         chead(acnt) = "SODOX"
         clen(acnt) = 5
         acnt = acnt + 1
         aprint(acnt) = SLico2
         chead(acnt) = "SLICO2"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = SOco2
         chead(acnt) = "SOCO2"
         clen(acnt) = 5
      END IF
   END IF

   IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
      WRITE(Printu, 99012)
      99012 FORMAT("   FLUXES", 28X, "HEAT           DISSOLVED:   OXYGEN", 6X, "CARBON DIOXIDE")

      !       outflows
      WRITE(Printu, 99013)
      99013 FORMAT("     OUTFLOWS IN WATER", 15X, "SOHT", 24X, "SODOXM", 14X, "SOCO2M")

      IF (Unitfg == 1) THEN
         !         english
         WRITE(Printu, 99014)
         99014 FORMAT(34X, " BTU/AC", 10X, 2(15X, "LB/AC"))
      ELSE
         !         metric
         WRITE(Printu, 99015)
         99015 FORMAT(34X, "KCAL/HA", 10X, 2(15X, "KG/HA"))
      END IF

      WRITE(Printu, 99016) pcflx1, pcflx2, pcflx3
      99016 FORMAT(31X, g10.3, 10X, 2(10X, g10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pcflx1
      chead(acnt) = "SOHT"
      clen(acnt) = 4
      acnt = acnt + 1
      aprint(acnt) = pcflx2
      chead(acnt) = "SODOXM"
      clen(acnt) = 6
      acnt = acnt + 1
      aprint(acnt) = pcflx3
      chead(acnt) = "SOCO2M"
      clen(acnt) = 6
   END IF

   IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(5) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'IMPLND  ',LSNO,'IWTGAS  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "IMPLND  ", LSno, "IWTGAS  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(5) = -BFlag(5)
      END IF
      !       WRITE (BINU) I1,'IMPLND  ',LSNO,'IWTGAS  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "IMPLND  ", LSno, "IWTGAS  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE iwgprt


SUBROUTINE iwgrst(Lev)
   USE hspf_scratch_cilig, ONLY: &
         igcf1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section iwtgas

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i3

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   CALL setvec(i3, 0.0, IGcf1(1, Lev))

END SUBROUTINE iwgrst


SUBROUTINE iwgsib
   USE hspf_scratch_cilig, ONLY: &
         ivl1, &
         socdmx, &
         soco2m, &
         sodomx, &
         sodoxm, &
         soht, &
         sohtfp
   USE hspf_scratch_state, ONLY: pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section iwtgas

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SOhtfp >= 1) PAd(SOhtfp + IVl1) = SOht

   IF (SOdomx >= 1) PAd(SOdomx + IVl1) = SOdoxm

   IF (SOcdmx >= 1) PAd(SOcdmx + IVl1) = SOco2m

END SUBROUTINE iwgsib


SUBROUTINE iwgsip
   USE hspf_scratch_cilig, ONLY: &
         ivl1, &
         socdfp, &
         soco2, &
         sodofp, &
         sodox, &
         sotfp, &
         sotmp
   USE hspf_scratch_state, ONLY: pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section iwtgas

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SOtfp >= 1) PAd(SOtfp + IVl1) = SOtmp

   IF (SOdofp >= 1) PAd(SOdofp + IVl1) = SOdox

   IF (SOcdfp >= 1) PAd(SOcdfp + IVl1) = SOco2

END SUBROUTINE iwgsip
