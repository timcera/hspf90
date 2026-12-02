SUBROUTINE ppwtgs
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cplps, ONLY: &
         aco2p, &
         aco2pm, &
         adoxp, &
         adoxpm, &
         csnofg, &
         elevgc, &
         gcvfg, &
         gdvfg, &
         ico2p, &
         ico2pm, &
         icvfg, &
         idoxp, &
         idoxpm, &
         idvfg, &
         lifac, &
         messu, &
         pgpm1, &
         pgst1, &
         pgst2, &
         pwatfg, &
         sedfg, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section pwtgas

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: elev
   INTEGER :: i1, i2, i4
   REAL, DIMENSION(5) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PWTGAS")
   END IF

   !     process values in table-type pwt-parm1
   i2 = 58
   i4 = 4
   CALL itable(i2, i1, i4, UUnits, PGpm1)

   !     process values in table-type pwt-parm2
   i2 = 59
   i4 = 5
   CALL rtable(i2, i1, i4, UUnits, rval)
   elev = rval(1)

   !     compute factor for correcting dissolved gas
   !     saturated concentrations for altitude
   ELevgc = ((288.0 - 0.00198 * elev) / 288.0)**5.256

   !     dissolved gas concentrations in interflow
   !     and groundwater
   IDoxp = rval(2)
   ICo2p = rval(3)
   ADoxp = rval(4)
   ACo2p = rval(5)

   !     process values in table-type lat-factor
   i2 = 60
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, LIfac)

   !       need to set csnofg
   !        I2= 26
   !        I4= 1
   !        CALL ITABLE(I2,I1,I4,UUNITS,
   !     M              CSNOFG)
   IF (PWatfg == 0 .AND. SEdfg == 0) CSnofg = 0

   IF (IDvfg == 1) THEN
      !       check for monthly values of interflow do concentration -
      !       table-type mon-ifwdox
      i2 = 61
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, IDoxpm)
   END IF

   IF (ICvfg == 1) THEN
      !       check for monthly values of interflow co2 concentration -
      !       table-type mon-ifwco2
      i2 = 62
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ICo2pm)
   END IF

   IF (GDvfg == 1) THEN
      !       check for monthly values of groundwater do concentration -
      !       table-type mon-grnddox
      i2 = 63
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ADoxpm)
   END IF

   IF (GCvfg == 1) THEN
      !       check for monthly values of groundwater co2 concentration -
      !       table-type mon-grndco2
      i2 = 64
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ACo2pm)
   END IF

   !     initial temperatures - table-type pwt-temps
   i2 = 65
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, PGst1)

   !     initial do and co2 concentrations - table-type pwt-gases
   i2 = 66
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, PGst2)

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PWTGAS")
   END IF

END SUBROUTINE ppwtgs


!     4.2(1).6

SUBROUTINE pwtgas
   USE hspf_scratch_cplps, ONLY: &
         aco2p, &
         aco2pm, &
         adoxp, &
         adoxpm, &
         agwli, &
         agwo, &
         alcofp, &
         aldofp, &
         alico2, &
         alidox, &
         alifp, &
         alitfp, &
         alitmp, &
         aoco2, &
         aoco2m, &
         aodox, &
         aodoxm, &
         aofp, &
         aoht, &
         aotmp, &
         csnofg, &
         datim, &
         day, &
         dayfg, &
         elevgc, &
         gcvfg, &
         gdvfg, &
         ico2p, &
         ico2pm, &
         icvfg, &
         idoxp, &
         idoxpm, &
         idvfg, &
         ifwli, &
         ifwo, &
         ilcofp, &
         ildofp, &
         ilico2, &
         ilidox, &
         ilifp, &
         ilitfp, &
         ilitmp, &
         ioco2, &
         ioco2m, &
         iodox, &
         iodoxm, &
         iofp, &
         ioht, &
         iotmp, &
         ivl1, &
         lgtfp, &
         lgtmp, &
         lifac, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nxtmon, &
         poco2m, &
         podoxm, &
         poht, &
         pstfg, &
         pwatfg, &
         slcofp, &
         sldofp, &
         slico2, &
         slidox, &
         slifp, &
         slitfp, &
         slitmp, &
         sltfp, &
         sltmp, &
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
         ultfp, &
         ultmp, &
         wyfp, &
         wyield
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate water temperature, dissolved oxygen, and carbon
   !     dioxide in the outflows from a pervious land
   !     segment. calculate associated fluxes through exit gates

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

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
   DATA optyp, secnam/"PERLND", "PWTGAS"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get hydrological time series
   IF (PWatfg == 0) THEN
      !       get time series from inpad
      !THJ        SURO= PAD(SOFP+IVL1)
      reqfg = 3
      msecnm = "PWATER"
      tsnam = "SURO  "
      CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUro)
      !THJ        IFWO= PAD(IOFP+IVL1)
      tsnam = "SURO  "
      CALL hreqts(IOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, IFwo)
      !THJ        AGWO= PAD(AOFP+IVL1)
      CALL hreqts(AOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AGwo)
      IF (SLifp >= 1) THEN
         !         surface lateral inflow present
         SUrli = PAd(SLifp + IVl1)
      ELSE
         !         no surface lateral inflow
         SUrli = 0.0
      END IF
      IF (ILifp >= 1) THEN
         !         interflow lateral inflow present
         IFwli = PAd(ILifp + IVl1)
      ELSE
         !         no interflow lateral inflow
         IFwli = 0.0
      END IF
      IF (ALifp >= 1) THEN
         !         baseflow lateral inflow present
         AGwli = PAd(ALifp + IVl1)
      ELSE
         !         no baseflow lateral inflow
         AGwli = 0.0
      END IF
      !       outflows and lat inflows are available from pwater
   END IF

   !     outflow temperatures are based on soil temperatures - units
   !     are deg. c
   IF (PStfg == 0) THEN
      !       get soil temperatures from the inpad
      !THJ        SLTMP= PAD(SLTFP+IVL1)
      reqfg = 3
      msecnm = "PSTEMP"
      tsnam = "SLTMP "
      CALL hreqts(SLtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SLtmp)
      !THJ        ULTMP= PAD(ULTFP+IVL1)
      tsnam = "ULTMP "
      CALL hreqts(ULtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, ULtmp)
      !THJ        LGTMP= PAD(LGTFP+IVL1)
      tsnam = "LGTMP "
      CALL hreqts(LGtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, LGtmp)
      !       soil temperatures have been calculated in pstemp
   END IF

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

   IF (SUro > 0.0) THEN
      !       there is surface outflow

      !       local surface outflow temp equals surface soil temp
      SOtmp = SLtmp
      !         min water temp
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

   !     get interflow lateral inflow temp and concentrations
   IF (IFwli > 0.0) THEN
      !       there is lateral inflow
      IF (ILitfp >= 1) THEN
         !         there is temperature of interflow lateral inflow
         ILitmp = PAd(ILitfp + IVl1)
      ELSE
         !         no defined temp for interflow lateral inflow
         ILitmp = -1.0E30
      END IF
      IF (ILdofp >= 1) THEN
         !         there is do conc of interflow lateral inflow
         ILidox = PAd(ILdofp + IVl1)
      ELSE
         !         no defined do conc for interflow lateral inflow
         ILidox = -1.0E30
      END IF
      IF (ILcofp >= 1) THEN
         !         there is co2 conc of interflow lateral inflow
         ILico2 = PAd(ILcofp + IVl1)
      ELSE
         !         no defined temp for interflow lateral inflow
         ILico2 = -1.0E30
      END IF
   ELSE
      !       no interflow lateral inflow
      ILitmp = -1.0E30
      ILidox = -1.0E30
      ILico2 = -1.0E30
   END IF

   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      !         interflow dox parameter is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate idoxp between two values from the
      !         monthly array idoxpm(12)
      !         interflow dox parameter does not vary throughout the
      !         year. idoxp value has been supplied by the run interpreter
      IF (IDvfg == 1) IDoxp = dayval(IDoxpm(MOn), IDoxpm(NXtmon), DAy, NDays)

      !         interflow co2 parameter is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate ico2p between two values from the
      !         monthly array ico2pm(12)
      !         interflow co2 parameter does not vary throughout the year.
      !         ico2p value has been supplied by the run interpreter
      IF (ICvfg == 1) ICo2p = dayval(ICo2pm(MOn), ICo2pm(NXtmon), DAy, NDays)
   END IF

   IF (IFwo > 0.0) THEN
      !       there is interflow outflow

      !       local interflow outflow temp equals upper soil temp
      IOtmp = ULtmp
      !         min water temp
      IF (IOtmp < 0.5) IOtmp = 0.5
      IOdox = IDoxp
      IOco2 = ICo2p

      IF ((IFwli > 0.0) .AND. (LIfac(3) > 0.0)) THEN
         !         check for effects of lateral inflow

         !           there is temperature of interflow lateral inflow
         IF (ILitmp >= -1.0E10) IOtmp = ILitmp * LIfac(3) + IOtmp * (1.0 - LIfac(3))
         !           there is do conc of interflow lateral inflow
         IF (ILidox >= 0.0) IOdox = ILidox * LIfac(3) + IOdox * (1.0 - LIfac(3))
         !           there is co2 conc of interflow lateral inflow
         IF (ILico2 >= 0.0) IOco2 = ILico2 * LIfac(3) + IOco2 * (1.0 - LIfac(3))
      END IF
   ELSE
      !       for zero outflow, report outflow temps and concentrations as "undefined"
      IOtmp = -1.0E30
      IOdox = -1.0E30
      IOco2 = -1.0E30
   END IF

   !     get baseflow lateral inflow temp and concentrations
   IF (AGwli > 0.0) THEN
      !       there is lateral inflow
      IF (ALitfp >= 1) THEN
         !         there is temperature of baseflow lateral inflow
         ALitmp = PAd(ALitfp + IVl1)
      ELSE
         !         no defined temp for baseflow lateral inflow
         ALitmp = -1.0E30
      END IF
      IF (ALdofp >= 1) THEN
         !         there is do conc of baseflow lateral inflow
         ALidox = PAd(ALdofp + IVl1)
      ELSE
         !         no defined do conc for baseflow lateral inflow
         ALidox = -1.0E30
      END IF
      IF (ALcofp >= 1) THEN
         !         there is co2 conc of baseflow lateral inflow
         ALico2 = PAd(ALcofp + IVl1)
      ELSE
         !         no defined temp for baseflow lateral inflow
         ALico2 = -1.0E30
      END IF
   ELSE
      !       no baseflow lateral inflow
      ALitmp = -1.0E30
      ALidox = -1.0E30
      ALico2 = -1.0E30
   END IF

   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      !         groundwater flow dox parameter is allowed to vary
      !         throughout the year
      !         interpolate for the daily value
      !         linearly interpolate adoxp between two values from the
      !         monthly array adoxpm(12)
      !         groundwater flow dox parameter does not vary throughout the
      !         year. adoxp value has been supplied by the run interpreter
      IF (GDvfg == 1) ADoxp = dayval(ADoxpm(MOn), ADoxpm(NXtmon), DAy, NDays)

      !         groundwater flow co2 parameter is allowed to vary
      !         throughout the year
      !         interpolate for the daily value
      !         linearly interpolate aco2p between two values from the
      !         monthly array aco2pm(12)
      !         groundwater flow co2 parameter does not vary throughout the
      !         year.  aco2p value has been supplied by the run interpreter
      IF (GCvfg == 1) ACo2p = dayval(ACo2pm(MOn), ACo2pm(NXtmon), DAy, NDays)
   END IF

   IF (AGwo > 0.0) THEN
      !       there is baseflow

      !       local baseflow temp equals lower/gw soil temp
      AOtmp = LGtmp
      !         min water temp
      IF (AOtmp < 0.5) AOtmp = 0.5
      AOdox = ADoxp
      AOco2 = ACo2p

      IF ((AGwli > 0.0) .AND. (LIfac(4) > 0.0)) THEN
         !         check for effects of lateral inflow

         !           there is temperature of baseflow lateral inflow
         IF (ALitmp >= -1.0E10) AOtmp = ALitmp * LIfac(4) + AOtmp * (1.0 - LIfac(4))
         !           there is do conc of baseflow lateral inflow
         IF (ALidox >= 0.0) AOdox = ALidox * LIfac(4) + AOdox * (1.0 - LIfac(4))
         !           there is co2 conc of baseflow lateral inflow
         IF (ALico2 >= 0.0) AOco2 = ALico2 * LIfac(4) + AOco2 * (1.0 - LIfac(4))
      END IF
   ELSE
      !       for zero outflow, report outflow temps and concentrations as "undefined"
      AOtmp = -1.0E30
      AOdox = -1.0E30
      AOco2 = -1.0E30
   END IF

   !     compute the outflow of heat energy in water - units are
   !     deg. c-in./ivl
   SOht = SOtmp * SUro
   IOht = IOtmp * IFwo
   AOht = AOtmp * AGwo
   POht = SOht + IOht + AOht

   !     calculate outflow mass of dox - units are mg-in./l-ivl
   SOdoxm = SOdox * SUro
   IOdoxm = IOdox * IFwo
   AOdoxm = AOdox * AGwo
   POdoxm = SOdoxm + IOdoxm + AOdoxm

   !     calculate outflow mass of co2 - units are mg-in./l-ivl
   SOco2m = SOco2 * SUro
   IOco2m = IOco2 * IFwo
   AOco2m = AOco2 * AGwo
   POco2m = SOco2m + IOco2m + AOco2m

END SUBROUTINE pwtgas


!     4.2(1).15.1.4

SUBROUTINE pwgacc(Frmrow, Torow)
   USE hspf_scratch_cplps, ONLY: &
         pgcf1, &
         pgcf2
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section pwtgas

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i3, i6

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i6 = 6

   CALL accvec(i3, PGcf1(1, Frmrow), PGcf1(1, Torow))

   CALL accvec(i6, PGcf2(1, Frmrow), PGcf2(1, Torow))

END SUBROUTINE pwgacc


!     4.2(1).15.2.6

SUBROUTINE pwgprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplps, ONLY: &
         alcofp, &
         aldofp, &
         alico2, &
         alidox, &
         alitfp, &
         alitmp, &
         bflag, &
         datim, &
         ilcofp, &
         ildofp, &
         ilico2, &
         ilidox, &
         ilitfp, &
         ilitmp, &
         lsno, &
         pflag, &
         pgcf1, &
         pgcf2, &
         pgst1, &
         pgst2, &
         slcofp, &
         sldofp, &
         slico2, &
         slidox, &
         slitfp, &
         slitmp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units.
   !     Note: local arrays have
   !     identical sizes and structures to the corresponding arrays in
   !     the osv apart from dropping the dimension lev for fluxes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i3, i6, latgas, lattmp
   REAL, DIMENSION(30) :: aprint
   CHARACTER(8), DIMENSION(3) :: ccflx1, clitmp, cstat1
   CHARACTER(8), DIMENSION(6) :: ccflx2, cgst2
   CHARACTER(256), DIMENSION(30) :: chead
   INTEGER, DIMENSION(30) :: clen
   REAL :: efacta, efactb, mfacta, mfactb, ppoco2, ppodox, ppoht, tfacta, tfactb
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(3) :: pcflx1, plitmp, pstat1
   REAL, DIMENSION(6) :: pcflx2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i6 = 6

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "SOTMP"
   cstat1(2) = "IOTMP"
   cstat1(3) = "AOTMP"
   clitmp(1) = "SLITMP"
   clitmp(2) = "ILITMP"
   clitmp(3) = "ALITMP"
   cgst2(1) = "SODOX"
   cgst2(2) = "SOCO2"
   cgst2(3) = "IODOX"
   cgst2(4) = "IOCO2"
   cgst2(5) = "AODOX"
   cgst2(6) = "AOCO2"
   ccflx2(1) = "SODOXM"
   ccflx2(2) = "SOCO2M"
   ccflx2(3) = "IODOXM"
   ccflx2(4) = "IOCO2M"
   ccflx2(5) = "AODOXM"
   ccflx2(6) = "AOCO2M"
   ccflx1(1) = "SOHT"
   ccflx1(2) = "IOHT"
   ccflx1(3) = "AOHT"

   !     assign values to parameters used for conversion from internal
   !     to external units

   IF (Unitfg == 1) THEN
      !       english system
      !       parameters for variables with energy units
      efacta = 407960.0
      efactb = 0.0

      !       parameters for variables with temperature units
      tfacta = 1.8
      tfactb = 32.0

      !       parameters for variables for dissolved gases with mass units
      mfacta = 0.2266
      mfactb = 0.0
   ELSE
      !       metric system
      !       parameters for variables with energy units
      efacta = 253900.0
      efactb = 0.0

      !       parameters for variables with temperature units
      tfacta = 1.0
      tfactb = 0.0

      !       parameters for variables for dissolved gases with mass units
      mfacta = 0.2540
      mfactb = 0.0
   END IF

   lattmp = 0
   latgas = 0
   !       there is temperature of lateral inflow
   IF ((SLitfp >= 1) .OR. (ILitfp >= 1) .OR. (ALitfp >= 1)) lattmp = 1
   !       there is gas conc of lateral inflow
   IF ((SLdofp >= 1) .OR. (ILdofp >= 1) .OR. (ALdofp >= 1) .OR. (SLcofp >= 1) .OR. (ILcofp >= 1) &
         .OR. &
         & (ALcofp >= 1)) latgas = 1

   !     state variables with temperature units
   CALL trnvec(i3, PGst1, tfacta, tfactb, pstat1)
   IF (lattmp == 1) THEN
      !       convert lat inflow temps
      plitmp(1) = SLitmp * tfacta + tfactb
      plitmp(2) = ILitmp * tfacta + tfactb
      plitmp(3) = ALitmp * tfacta + tfactb
   END IF

   !     state variables with concentration units do not have to be
   !     converted
   !     fluxes - energy units
   CALL trnvec(i3, PGcf1(1, Lev), efacta, efactb, pcflx1)

   !     fluxes of dissolved gases in mass units
   CALL trnvec(i6, PGcf2(1, Lev), mfacta, mfactb, pcflx2)

   !     do printout on unit printu

   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PWTGAS ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")
      WRITE(Printu, 99003)
      99003 FORMAT(/, 31X, "<---SURFACE FLOW---><----INTERFLOW----->", "<-GROUNDWATER FLOW->")
   END IF

   IF (lattmp == 0) THEN
      !       no lateral inflows
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99004)
         99004 FORMAT("     WATER TEMPERATURES", 23X, "SOTMP", 15X, "IOTMP", 15X, "AOTMP")
         IF (Unitfg == 1) THEN
            !           english
            WRITE(Printu, 99005) pstat1
            99005 FORMAT(7X, "(DEG F)", 17X, 3(10X, g10.3))
         ELSE
            !           metric
            WRITE(Printu, 99006) pstat1
            99006 FORMAT(7X, "(DEG C)", 17X, 3(10X, g10.3))
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      !       lateral inflows
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT("     WATER TEMPERATURES", 12X, "SLITMP     SOTMP", &
               &"    ILITMP     IOTMP    ALITMP     AOTMP")
         IF (Unitfg == 1) THEN
            !           english
            WRITE(Printu, 99008) plitmp(1), pstat1(1), plitmp(2), pstat1(2), plitmp(3), pstat1(3)
            99008 FORMAT(7X, "(DEG F)", 17X, 6G10.3)
         ELSE
            !           metric
            WRITE(Printu, 99009) plitmp(1), pstat1(1), plitmp(2), pstat1(2), plitmp(3), pstat1(3)
            99009 FORMAT(7X, "(DEG C)", 17X, 6G10.3)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = plitmp(i)
            chead(acnt) = clitmp(i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (latgas == 0) THEN
      !       no lat inflow conc for gases
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99010)
         99010 FORMAT(/, "     DISSOLVED GASES", 16X, &
               &"SODOX     SOCO2     IODOX     IOCO2     AODOX     AOCO2")
         WRITE(Printu, 99011) PGst2
         99011 FORMAT(7X, "(MG/L)", 18X, 6G10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         DO i = 1, 6
            acnt = acnt + 1
            aprint(acnt) = PGst2(i)
            chead(acnt) = cgst2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      !       lateral inflow conc for gases
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99012)
         99012 FORMAT(/, "     DISSOLVED GAS CONC (MG/L)")
         WRITE(Printu, 99013)
         99013 FORMAT(7X, "LATERAL INFLOW", 10X, "    SLIDOX    SLICO2", &
               &"    ILIDOX    ILICO2    ALIDOX    ALICO2")
         WRITE(Printu, 99015) SLidox, SLico2, ILidox, ILico2, ALidox, ALico2
         WRITE(Printu, 99014)
         99014 FORMAT(7X, "OUTFLOW", 17X, "     SODOX     SOCO2     IODOX", &
               &"     IOCO2     AODOX     AOCO2")
         WRITE(Printu, 99015) PGst2
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = SLidox
         chead(acnt) = "SLIDOX"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = SLico2
         chead(acnt) = "SLICO2"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = ILidox
         chead(acnt) = "ILIDOX"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = ILico2
         chead(acnt) = "ILICO2"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = ALidox
         chead(acnt) = "ALIDOX"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = ALico2
         chead(acnt) = "ALICO2"
         clen(acnt) = 6
         DO i = 1, 6
            acnt = acnt + 1
            aprint(acnt) = PGst2(i)
            chead(acnt) = cgst2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      WRITE(Printu, 99016)
      99016 FORMAT(/, "   FLUXES")
      WRITE(Printu, 99017)
      99017 FORMAT(/, "     OUTFLOWS IN WATER", 82X, "(TOTAL)")
   END IF
   ppoht = pcflx1(1) + pcflx1(2) + pcflx1(3)
   ppodox = pcflx2(1) + pcflx2(3) + pcflx2(5)
   ppoco2 = pcflx2(2) + pcflx2(4) + pcflx2(6)

   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      IF (Unitfg/=1) THEN
         WRITE(Printu, 99019)
         99019 FORMAT(7X, "HEAT ENERGY (KCAL/HA)", 19X, "SOHT", 16X, "IOHT", 16X, "AOHT", 16X, &
               "POHT")
      ELSE
         WRITE(Printu, 99018)
         99018 FORMAT(7X, "HEAT ENERGY (BTU/AC)", 20X, "SOHT", 16X, "IOHT", 16X, "AOHT", 16X, &
               "POHT")
      END IF

      WRITE(Printu, 99020) pcflx1, ppoht
      99020 FORMAT(9X, "(RELATIVE TO FREEZING)", 4(10X, g10.4))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = ppoht
      chead(acnt) = "POHT"
      clen(acnt) = 4
   END IF

   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      IF (Unitfg/=1) THEN
         WRITE(Printu, 99022)
         99022 FORMAT(7X, "DISSOLVED GASES (KG/HA)", 5X, &
               &"SODOXM    SOCO2M    IODOXM    IOCO2M    AODOXM    AOCO2M", &
               &"    PODOXM    POCO2M")
      ELSE
         WRITE(Printu, 99021)
         99021 FORMAT(7X, "DISSOLVED GASES (LB/AC)", 5X, &
               &"SODOXM    SOCO2M    IODOXM    IOCO2M    AODOXM    AOCO2M", &
               &"    PODOXM    POCO2M")
      END IF

      WRITE(Printu, 99023) pcflx2, ppodox, ppoco2
      99023 FORMAT(31X, 1P, 8G10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
      DO i = 1, 6
         acnt = acnt + 1
         aprint(acnt) = pcflx2(i)
         chead(acnt) = ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = ppodox
      chead(acnt) = "PODOXM"
      clen(acnt) = 6
      acnt = acnt + 1
      aprint(acnt) = ppoco2
      chead(acnt) = "POCO2M"
      clen(acnt) = 6
   END IF

   IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(6) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'PWTGAS  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "PWTGAS  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(6) = -BFlag(6)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'PWTGAS  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "PWTGAS  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99015 FORMAT(31X, 6G10.3)

END SUBROUTINE pwgprt


!     4.2(1).15.3.4

SUBROUTINE pwgrst(Lev)
   USE hspf_scratch_cplps, ONLY: &
         pgcf1, &
         pgcf2
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section pwtgas

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i3, i6

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i6 = 6

   CALL setvec(i3, 0.0, PGcf1(1, Lev))

   CALL setvec(i6, 0.0, PGcf2(1, Lev))

END SUBROUTINE pwgrst


!     4.2(1).14.4

SUBROUTINE pwgspb
   USE hspf_scratch_cplps, ONLY: &
         aocdmx, &
         aoco2m, &
         aodomx, &
         aodoxm, &
         aoht, &
         aohtfp, &
         iocdmx, &
         ioco2m, &
         iodomx, &
         iodoxm, &
         ioht, &
         iohtfp, &
         ivl1, &
         pocdmx, &
         poco2m, &
         podomx, &
         podoxm, &
         poht, &
         pohtfp, &
         socdmx, &
         soco2m, &
         sodomx, &
         sodoxm, &
         soht, &
         sohtfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PWTGAS.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pwtgas
   IF (SOhtfp >= 1) PAd(SOhtfp + IVl1) = SOht

   IF (IOhtfp >= 1) PAd(IOhtfp + IVl1) = IOht

   IF (AOhtfp >= 1) PAd(AOhtfp + IVl1) = AOht

   IF (POhtfp >= 1) PAd(POhtfp + IVl1) = POht

   IF (SOdomx >= 1) PAd(SOdomx + IVl1) = SOdoxm

   IF (SOcdmx >= 1) PAd(SOcdmx + IVl1) = SOco2m

   IF (IOdomx >= 1) PAd(IOdomx + IVl1) = IOdoxm

   IF (IOcdmx >= 1) PAd(IOcdmx + IVl1) = IOco2m

   IF (AOdomx >= 1) PAd(AOdomx + IVl1) = AOdoxm

   IF (AOcdmx >= 1) PAd(AOcdmx + IVl1) = AOco2m

   IF (POdomx >= 1) PAd(POdomx + IVl1) = POdoxm

   IF (POcdmx >= 1) PAd(POcdmx + IVl1) = POco2m

END SUBROUTINE pwgspb


!     4.2(1).13.6

SUBROUTINE pwgspt
   USE hspf_scratch_cplps, ONLY: &
         aocdfp, &
         aoco2, &
         aodofp, &
         aodox, &
         aotfp, &
         aotmp, &
         iocdfp, &
         ioco2, &
         iodofp, &
         iodox, &
         iotfp, &
         iotmp, &
         ivl1, &
         socdfp, &
         soco2, &
         sodofp, &
         sodox, &
         sotfp, &
         sotmp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PWTGAS.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PWTGAS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pwtgas
   IF (SOtfp >= 1) PAd(SOtfp + IVl1) = SOtmp

   IF (IOtfp >= 1) PAd(IOtfp + IVl1) = IOtmp

   IF (AOtfp >= 1) PAd(AOtfp + IVl1) = AOtmp

   IF (SOdofp >= 1) PAd(SOdofp + IVl1) = SOdox

   IF (SOcdfp >= 1) PAd(SOcdfp + IVl1) = SOco2

   IF (IOdofp >= 1) PAd(IOdofp + IVl1) = IOdox

   IF (IOcdfp >= 1) PAd(IOcdfp + IVl1) = IOco2

   IF (AOdofp >= 1) PAd(AOdofp + IVl1) = AOdox

   IF (AOcdfp >= 1) PAd(AOcdfp + IVl1) = AOco2

END SUBROUTINE pwgspt
