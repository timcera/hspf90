SUBROUTINE pplank
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhpl, ONLY: &
         adnhfg, &
         adpofg, &
         baco2, &
         balbod, &
         balcla, &
         baldox, &
         balfg, &
         balno3, &
         balorc, &
         balorn, &
         balorp, &
         balpo4, &
         balr20, &
         baltam, &
         benal, &
         bfixfg, &
         binvfg, &
         binvm, &
         bod, &
         bpcntc, &
         cfsaex, &
         cmmd1, &
         cmmd2, &
         cmmnb, &
         cmmpb, &
         cremvl, &
         cslit, &
         cslof1, &
         cslof2, &
         cvbc, &
         cvbcl, &
         cvbn, &
         cvbo, &
         cvbp, &
         cvnrbo, &
         cvpb, &
         delt60, &
         dthphy, &
         dthzoo, &
         flxbal, &
         grophy, &
         grores, &
         grozoo, &
         htfg, &
         malgr, &
         mbal, &
         mbalgr, &
         messu, &
         minbal, &
         msgfl, &
         nexits, &
         no2, &
         no2fg, &
         no3, &
         nonref, &
         nsfg, &
         numbal, &
         ophyt, &
         orc, &
         orn, &
         orp, &
         ozoo, &
         phfxfg, &
         phybod, &
         phycla, &
         phydox, &
         phyfg, &
         phyno3, &
         phyorc, &
         phyorn, &
         phyorp, &
         phypo4, &
         physet, &
         phytam, &
         phyto, &
         pkcf3, &
         pkcf4, &
         pkecnt, &
         pkfg, &
         pkpm1, &
         pkpm10, &
         pkpm11, &
         pkpm12, &
         pkpm2, &
         pkpm3, &
         pkpm4, &
         pkpm5, &
         pkpm6, &
         pkpm7, &
         pkpm8, &
         pkpm9, &
         placnm, &
         pladfg, &
         plafxm, &
         po4, &
         po4fg, &
         potbod, &
         pyco2, &
         ratclp, &
         rchno, &
         refset, &
         rophyt, &
         rozoo, &
         rsnh4, &
         rspo4, &
         sdltfg, &
         tam, &
         tamfg, &
         tcbalg, &
         tcbalr, &
         tn, &
         torc, &
         torn, &
         torp, &
         totphy, &
         totzoo, &
         tp, &
         uunits, &
         vol, &
         zoco2, &
         zomass, &
         zoo, &
         zoobod, &
         zoodox, &
         zoofg, &
         zoono3, &
         zooorc, &
         zooorn, &
         zooorp, &
         zoophy, &
         zoopo4, &
         zootam
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   REAL, PARAMETER :: HRPYR = 8760.0

   !  + + + PURPOSE + + +
   !     Process input for the plank section of the rchres application
   !     module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4, j, n, retcod, sclu, sgrp
   INTEGER, DIMENSION(9) :: ival
   REAL, DIMENSION(3) :: lsnh4, lspo4
   REAL :: r0
   REAL, DIMENSION(7) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, mdatbl, omsg, omsti, pksums, rtable, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PLANK")
   END IF

   sclu = 349
   i1 = 1
   r0 = 0.0

   !     initialize month-data input
   i = 36
   CALL zipr(i, r0, PLafxm)
   CALL zipr(i, r0, PLacnm)

   !     initialize atmospheric deposition fluxes
   i = 15
   CALL zipr(i, r0, PKcf3)
   CALL zipr(i, r0, PKcf4)

   i = 4
   j = 0
   CALL zipi(i, j, PKecnt)

   !     flags - table-type plnk-flgs
   i2 = 95
   i4 = 10
   CALL itable(i2, i1, i4, UUnits, PKfg)

   IF (ZOofg == 1 .AND. PHyfg == 0) THEN
      !       error - zooplankton cannot be simulated without phytoplankton
      sgrp = 1
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (NSfg > 0 .AND. TAmfg == 0) THEN
      !       error - ammonia cannot be included in n supply if it is not
      !       being simulated
      sgrp = 2
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (PO4fg == 0) THEN
      !       error - phosphate must be simulated if plankton are being
      !       simulated
      sgrp = 3
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (PHfxfg == 1 .AND. PHyfg == 0) THEN
      !       error - N Fixation cannot be simulated without phytoplankton
      sgrp = 4
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (BAlfg == 2) THEN
      !       user has selected multiple species with more complex kinetics

      !       additional benthic algae flags - table-type BENAL-FLAG
      i2 = 96
      i4 = 6
      CALL itable(i2, i1, i4, UUnits, ival)
      NUmbal = ival(1)
      BInvfg = ival(2)
      DO i = 1, 4
         BFixfg(i) = ival(i + 2)
      END DO
   ELSE
      !       single species or none
      NUmbal = BAlfg
   END IF

   !     atmospheric deposition flags - table-type plnk-ad-flgs
   i2 = 97
   i4 = 6
   CALL itable(i2, i1, i4, UUnits, PLadfg)

   !     read in month-data tables where necessary
   DO j = 1, 3
      n = 2 * (j - 1) + 1
      IF (PLadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(PLadfg(n), PLafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from lb/ac.day to mg.ft3/l.ft2.ivl
            DO i = 1, 12
               PLafxm(i, j) = PLafxm(i, j) * 0.3677 * DElt60 / 24.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from kg/ha.day to mg.m3/l.m2.ivl
            DO i = 1, 12
               PLafxm(i, j) = PLafxm(i, j) * 0.1 * DElt60 / 24.0
            END DO
         END IF
      END IF
      !         monthly ppn conc must be read
      IF (PLadfg(n + 1) > 0) CALL mdatbl(PLadfg(n + 1), PLacnm(1, j), retcod)
   END DO

   IF (HTfg == 0) THEN
      !       fraction of surface exposed - table-type surf-exposed
      i2 = 98
      i4 = 1
      CALL rtable(i2, i1, i4, UUnits, rval)
      CFsaex = rval(1)
   END IF

   !     general parameters - group 1.  table-type plnk-parm1
   i2 = 99
   i4 = 7
   CALL rtable(i2, i1, i4, UUnits, PKpm1)

   !     convert max growth rate to units 1/ivl
   MAlgr = MAlgr * DElt60

   !     compute derived conversion factors
   CVbc = BPcntc / 100.0
   CVnrbo = NOnref * CVbo
   CVpb = 31.0 / (1000.0 * CVbp)
   CVbcl = 31.0 * RAtclp / CVpb

   !     general parameters - group 2.  table-type plnk-parm2
   i2 = 100
   i4 = 7
   CALL rtable(i2, i1, i4, UUnits, PKpm2)

   !     general parameters - group 3.  table-type plnk-parm3
   i2 = 101
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, PKpm3)

   !     convert rates from 1/hr to 1/ivl
   DO i = 1, 4
      PKpm3(i) = PKpm3(i) * DElt60
   END DO

   !     general parameters - group 4.  table-type plnk-parm4
   i2 = 102
   i4 = 7
   CALL rtable(i2, i1, i4, UUnits, PKpm12)

   !     phytoplankton-specific parms - table-type phyto-parm

   !     this table must always be input so that REFSET is read

   i2 = 103
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, PKpm4)

   !     change settling rates to units of 1/ivl
   PHyset = PHyset * DElt60
   REfset = REfset * DElt60

   IF (PHyfg == 1) THEN
      !       phytoplankton on - zooplankton may be simulated
      IF (ZOofg == 1) THEN
         !         zooplankton-specific parameters.  table-type zoo-parm1
         i2 = 104
         i4 = 5
         CALL rtable(i2, i1, i4, UUnits, PKpm5)

         !         convert rates from 1/hr to 1/ivl
         DO j = 1, 5
            PKpm5(j) = PKpm5(j) * DElt60
         END DO

         !         second group of zoo parameters.  table-type zoo-parm2
         i2 = 105
         i4 = 4
         CALL rtable(i2, i1, i4, UUnits, PKpm6)

      END IF
   END IF

   IF (BAlfg >= 1) THEN
      !       benthic algae-specific parms

      !       table-type benal-parm
      i2 = 106
      i4 = 7
      CALL rtable(i2, i1, i4, UUnits, PKpm7)
      !       convert maximum benthic algae to micromoles of phosphorus
      MBal = MBal / CVpb
      MInbal = MInbal / CVpb

      IF (BAlfg == 2) THEN
         !         user has selected multiple species with more complex kinetics

         DO i = 1, NUmbal

            !           species-specific growth parms - table type benal-grow
            i2 = 107
            i4 = 7
            CALL rtable(i2, i, i4, UUnits, rval)
            MBalgr(i) = rval(1) * DElt60
            TCbalg(i) = rval(2)
            CMmnb(i) = rval(3)
            CMmpb(i) = rval(4)
            CMmd1(i) = rval(5)
            CMmd2(i) = rval(6)
            CSlit(i) = rval(7)

            !           species-specific resp and scour parms - table type benal-resscr
            i2 = 108
            i4 = 5
            CALL rtable(i2, i, i4, UUnits, rval)
            BAlr20(i) = rval(1) * DElt60
            TCbalr(i) = rval(2)
            CSlof1(i) = rval(3) * DElt60
            CSlof2(i) = rval(4)
            GRores(i) = rval(5)
         END DO

         !         grazing and disturbance parms - table-type benal-graze
         i2 = 109
         i4 = 4
         CALL rtable(i2, i1, i4, UUnits, PKpm8)
         CRemvl = (CRemvl / CVpb) / HRPYR * DElt60

         IF (SDltfg == 2) THEN
            !           turbidity regression parms - table-type benal-light
            i2 = 110
            i4 = 4
            CALL rtable(i2, i1, i4, UUnits, PKpm9)
         END IF

         IF (BInvfg == 3) THEN
            !           monthly benthic invertebrate density - table-type mon-binv
            i2 = 115
            i4 = 12
            CALL rtable(i2, i1, i4, UUnits, BInvm(1))
         END IF
      END IF

      !       first set of riffle parms - table-type benal-riff1
      i2 = 111
      i4 = 5
      CALL rtable(i2, i1, i4, UUnits, PKpm10)

      !       second set of riffle parms - table-type benal-riff2
      i2 = 112
      i4 = 8
      CALL rtable(i2, i1, i4, UUnits, PKpm11)
   END IF

   !     initial conditions.  table-type plnk-init
   i2 = 113
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, rval)

   PHyto = rval(1)

   IF (PHyfg == 0) THEN
      !       initialize fluxes of inactive constituent
      ROphyt = 0.0
      DO i = 1, NExits
         OPhyt(i) = 0.0
      END DO
      PHydox = 0.0
      PHybod = 0.0
      PHytam = 0.0
      PHyno3 = 0.0
      PHypo4 = 0.0
      PHyorn = 0.0
      PHyorp = 0.0
      PHyorc = 0.0
      PYco2 = 0.0
      DThphy = 0.0
      GRophy = 0.0
      TOtphy = 0.0
   END IF

   IF (ZOofg == 1) THEN
      !       convert zoo to mg/l
      ZOo = rval(2) * ZOmass
   ELSE
      !       zooplankton not simulated, but use default values of
      !THJC       zomass and zoo to convert/compute zoo in case of bugs in later code
      !THJ        ZOO= .03*.0003
      !       initialize fluxes of inactive constituent
      ROzoo = 0.0
      DO i = 1, NExits
         OZoo(i) = 0.0
      END DO
      ZOodox = 0.0
      ZOobod = 0.0
      ZOotam = 0.0
      ZOono3 = 0.0
      ZOopo4 = 0.0
      ZOoorn = 0.0
      ZOoorp = 0.0
      ZOoorc = 0.0
      ZOophy = 0.0
      ZOco2 = 0.0
      GRozoo = 0.0
      DThzoo = 0.0
      TOtzoo = 0.0
   END IF
   ORn = rval(4)
   ORp = rval(5)
   ORc = rval(6)

   IF (NUmbal == 1) THEN
      !       single species
      BEnal(1) = rval(3)
   ELSE IF (NUmbal >= 2) THEN
      !       multiple species - table-type benal-init
      i2 = 114
      i4 = NUmbal
      CALL rtable(i2, i1, i4, UUnits, BEnal)
   ELSE
      !       no benthic algae simulated
      BAldox = 0.0
      BAlbod = 0.0
      BAltam = 0.0
      BAlno3 = 0.0
      BAlpo4 = 0.0
      BAlorn = 0.0
      BAlorp = 0.0
      BAlorc = 0.0
      BAco2 = 0.0
      DO i = 1, 3
         DO j = 1, 4
            FLxbal(i, j) = 0.0
         END DO
      END DO
   END IF

   !     compute derived quantities
   PHycla = PHyto * CVbcl
   DO i = 1, NUmbal
      BAlcla(i) = BEnal(i) * CVbcl
   END DO
   IF (VOl > 0.0) THEN
      !       compute initial summary concentrations
      DO i = 1, 3
         lsnh4(i) = REAL(RSnh4(i) / VOl, KIND=KIND(lsnh4(i)))
         lspo4(i) = REAL(RSpo4(i) / VOl, KIND=KIND(lspo4(i)))
      END DO
      CALL pksums(PHyfg, ZOofg, TAmfg, NO2fg, PO4fg, ADnhfg, ADpofg, CVbn, CVbp, CVbc, CVbo, &
            & CVnrbo, PHyto, ZOo, ORn, ORp, ORc, NO3, TAm, NO2, lsnh4(1), lsnh4(2), lsnh4(3), &
            & PO4, lspo4(1), lspo4(2), lspo4(3), BOd, TOrn, TOrp, TOrc, POtbod, TN, TP)
   ELSE
      !       undefined summary concentrations
      TOrn = -1.0E30
      TOrp = -1.0E30
      TOrc = -1.0E30
      POtbod = -1.0E30
      TN = -1.0E30
      TP = -1.0E30
   END IF

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PLANK")
   END IF

END SUBROUTINE pplank


SUBROUTINE plank
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhpl, ONLY: &
         adnhfg, &
         adpofg, &
         aldh, &
         aldl, &
         alnpr, &
         alr20, &
         amrfg, &
         anaer, &
         avdepe, &
         avvele, &
         baco2, &
         balbod, &
         balcla, &
         baldep, &
         baldox, &
         balfg, &
         balno3, &
         balorc, &
         balorn, &
         balorp, &
         balpo4, &
         balr20, &
         baltam, &
         balvel, &
         benal, &
         bendox, &
         bfixfg, &
         binv, &
         binvfg, &
         binvfp, &
         binvm, &
         bnpfg, &
         bnrbod, &
         bnrpo4, &
         bnrtam, &
         bod, &
         boddox, &
         bodno3, &
         bodpo4, &
         bodtam, &
         campr, &
         cfbalg, &
         cfbalr, &
         cfsaex, &
         cktrb1, &
         cktrb2, &
         claldh, &
         cmingr, &
         cmmbi, &
         cmmd1, &
         cmmd2, &
         cmmlt, &
         cmmn, &
         cmmnb, &
         cmmnp, &
         cmmp, &
         cmmpb, &
         cmmv, &
         co2, &
         cremvl, &
         cslit, &
         cslof1, &
         cslof2, &
         ctrbq1, &
         ctrbq2, &
         cvbc, &
         cvbcl, &
         cvbn, &
         cvbo, &
         cvbp, &
         cvbpc, &
         cvbpn, &
         cvnrbo, &
         cvpb, &
         datim, &
         day, &
         dayfg, &
         decbod, &
         decfg, &
         delt, &
         delt60, &
         delts, &
         denbod, &
         denno3, &
         depcor, &
         dox, &
         dthphy, &
         dthtba, &
         dthzoo, &
         eovol, &
         erovol, &
         extb, &
         flxbal, &
         fravl, &
         frrif, &
         grophy, &
         grores, &
         grotba, &
         grozoo, &
         hydrfg, &
         ibod, &
         ino2, &
         ino3, &
         iocfp, &
         ionfp, &
         iopfp, &
         iorc, &
         iorn, &
         iorp, &
         iphyto, &
         ipo4, &
         ipyfp, &
         isnh4, &
         ispo4, &
         itam, &
         itorc, &
         itorn, &
         itorp, &
         itotn, &
         itotp, &
         ivl1, &
         izfp, &
         izoo, &
         limbal, &
         limphy, &
         litsed, &
         lmingr, &
         malgr, &
         mbal, &
         mbalgr, &
         messu, &
         minbal, &
         mon, &
         msgfl, &
         mxstay, &
         mzoeat, &
         naldh, &
         ndays, &
         nexits, &
         nh3, &
         nh4, &
         nitdox, &
         nitno3, &
         nittam, &
         nmaxfx, &
         nminc, &
         nmingr, &
         no2, &
         no2fg, &
         no3, &
         nonref, &
         nsfg, &
         nuadep, &
         numbal, &
         nxtmon, &
         obod, &
         ono2, &
         ono3, &
         oorc, &
         oorn, &
         oorp, &
         ophyt, &
         opo4, &
         orc, &
         oref, &
         orn, &
         orp, &
         osnh4, &
         ospo4, &
         otam, &
         otorc, &
         otorn, &
         otorp, &
         ototn, &
         ototp, &
         oxald, &
         oxzd, &
         ozoo, &
         paldh, &
         paradf, &
         phfg, &
         phfxad, &
         phfxfg, &
         phmxfx, &
         phval, &
         phybod, &
         phycla, &
         phydox, &
         phyfg, &
         phyno3, &
         phyorc, &
         phyorn, &
         phyorp, &
         phypo4, &
         physet, &
         phytam, &
         phyto, &
         placfp, &
         placnm, &
         pladdr, &
         pladep, &
         pladfg, &
         pladwt, &
         plaffp, &
         plafxm, &
         plkfg, &
         pmingr, &
         po4, &
         po4fg, &
         potbod, &
         prec, &
         precfp, &
         pyco2, &
         rchno, &
         readox, &
         refset, &
         rifcq1, &
         rifcq2, &
         rifcq3, &
         rifdep, &
         rifvel, &
         ro, &
         robod, &
         rono2, &
         rono3, &
         roorc, &
         roorn, &
         roorp, &
         rophyt, &
         ropo4, &
         rosnh4, &
         rospo4, &
         rotam, &
         rotorc, &
         rotorn, &
         rotorp, &
         rototn, &
         rototp, &
         rozoo, &
         rsnh4, &
         rspo4, &
         safp, &
         sarea, &
         sdltfg, &
         sedfg, &
         seed, &
         snkbod, &
         snkorc, &
         snkorn, &
         snkorp, &
         snkphy, &
         solfp, &
         solrad, &
         sovol, &
         srovol, &
         ssed, &
         ssedfp, &
         stcor, &
         talgrh, &
         talgrl, &
         talgrm, &
         tam, &
         tamfg, &
         tbenal, &
         tcbalg, &
         tcbalr, &
         tcgraz, &
         tczfil, &
         tczres, &
         tn, &
         torc, &
         torn, &
         torp, &
         totbod, &
         totdox, &
         totno3, &
         totorc, &
         totorn, &
         totorp, &
         totphy, &
         totpo4, &
         tottam, &
         tottba, &
         totzoo, &
         tp, &
         tw, &
         vol, &
         volnh3, &
         vols, &
         zd, &
         zexdel, &
         zfil20, &
         zfood, &
         zoco2, &
         zomass, &
         zoo, &
         zoobod, &
         zoodox, &
         zoofg, &
         zoono3, &
         zooorc, &
         zooorn, &
         zooorp, &
         zoophy, &
         zoopo4, &
         zootam, &
         zres20
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of plankton populations and associated
   !     reactions

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: ballit, bodbal, bodphy, bodzoo, cflit, dobalg, dophy, dozoo, dumval, extcla, extsed, &
         inlit, inno3, inorc, inorn, inorp, inpo4, intam, nitzoo, no3bal, no3phy, orcbal, &
         orcphy, ornbal, ornphy, orpbal, orpphy, phdth, phgro, phylit, pladcn, pladfx, po4bal, &
         po4phy, po4zoo, refr, tambal, tamphy, tmpcla, tmporc, tmporn, tmporp, tmpphy, tmppot, &
         tmptn, tmptorc, tmptorn, tmptorp, tmptp, tmpzoo, turb, volsp, zdth, zeat, zgro, zorc, &
         zorn, zorp
   REAL, DIMENSION(4) :: bdth, bgro, dthbal, grobal
   REAL(KIND=REAL64) :: dorc, dorn, dorp, dphyto
   INTEGER :: flgval, i, n, reqfg
   REAL, DIMENSION(3) :: lsnh4, lspo4
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "PLANK "/

   !  + + + EXTERNALS + + +
   EXTERNAL advect, advplk, ammion, balrx, balrx2, hreqts, litrch, phyrx, pksums, sink, zorx

   !     + + + HISTORY + + +
   !     12/11/2003   BRB  added call to ammion to redistribute TAM after algal influence

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     single precision version of vol
   volsp = REAL(VOl, KIND=KIND(volsp))

   !     define fraction of biomass which is refractory material
   refr = 1.0 - NOnref

   !     get time series
   IF (PRecfp >= 1) THEN
      !       precipitation is input
      PRec = PAd(PRecfp + IVl1)
   ELSE
      !       no precipitation
      PRec = 0.0
   END IF
   IF (HYdrfg == 0) THEN
      !       section hydr is inactive, so sarea must be on the pad if needed
      !THJ        SAREA= PAD(SAFP+IVL1)
      reqfg = 3
      tsnam = "SAREA "
      msecnm = "HYDR  "
      CALL hreqts(SAfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SArea)
   END IF

   !     compute atmospheric deposition influx
   DO i = 1, 3
      n = 2 * (i - 1) + 1
      !       dry deposition
      IF (PLadfg(n) <= -1) THEN
         !THJ          PLADDR(I)= SAREA*PAD(PLAFFP(I)+IVL1)
         reqfg = 4
         tsnam = "PLADFX"
         opfgnm = "PLADFG"
         CALL hreqts(PLaffp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, PLadfg(n), pladfx)
         PLaddr(i) = SArea * pladfx
      ELSE IF (PLadfg(n) >= 1) THEN
         PLaddr(i) = SArea * dayval(PLafxm(MOn, i), PLafxm(NXtmon, i), DAy, NDays)
      ELSE
         PLaddr(i) = 0.0
      END IF
      !       wet deposition
      IF (PLadfg(n + 1) <= -1) THEN
         !THJ          PLADWT(I)= PREC*SAREA*PAD(PLACFP(I)+IVL1)
         reqfg = 4
         tsnam = "PLADCN"
         opfgnm = "PLADFG"
         CALL hreqts(PLacfp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, PLadfg(n + 1), pladcn)
         PLadwt(i) = PRec * SArea * pladcn
      ELSE IF (PLadfg(n + 1) >= 1) THEN
         PLadwt(i) = PRec * SArea * dayval(PLacnm(MOn, i), PLacnm(NXtmon, i), DAy, NDays)
      ELSE
         PLadwt(i) = 0.0
      END IF
      PLadep(i) = PLaddr(i) + PLadwt(i)
   END DO

   IF (PLkfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option, save conc for later
      tmpphy = PHyto
      tmpzoo = ZOo
      tmpcla = PHycla
      tmporn = ORn
      tmporp = ORp
      tmporc = ORc
      tmptorn = TOrn
      tmptorp = TOrp
      tmptorc = TOrc
      tmppot = POtbod
      tmptn = TN
      tmptp = TP
   END IF

   !     get inflowing material from pad; advect
   IF (PHyfg == 1) THEN
      !       phytoplankton simulated
      IF (IPyfp > 0) THEN
         IPhyto = PAd(IPyfp + IVl1)
      ELSE
         IPhyto = 0.0
      END IF
      !       advect phytoplankton
      CALL advplk(IPhyto, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, ORef, MXstay, SEed, &
            & DElts, PHyto, ROphyt, OPhyt)

      dphyto = PHyto
      CALL sink(VOl, AVdepe, PHyset, dphyto, SNkphy)
      PHyto = REAL(dphyto, KIND=KIND(PHyto))
      SNkphy = -SNkphy

      IF (ZOofg == 1) THEN
         !         zooplankton on
         IF (IZfp > 0) THEN
            IZoo = PAd(IZfp + IVl1)
         ELSE
            IZoo = 0.0
         END IF
         !         advect zooplankton
         CALL advplk(IZoo, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, ORef, MXstay, SEed, &
               & DElts, ZOo, ROzoo, OZoo)
      END IF
   END IF

   IF (IOnfp > 0) THEN
      !       input organic nitrogen
      IOrn = PAd(IOnfp + IVl1)
   ELSE
      !       no input organic nitrogen
      IOrn = 0.0
   END IF

   inorn = IOrn + PLadep(1)

   !     advect organic nitrogen
   dorn = ORn
   CALL advect(inorn, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dorn, ROorn, OOrn)
   CALL sink(VOl, AVdepe, REfset, dorn, SNkorn)
   ORn = REAL(dorn, KIND=KIND(ORn))
   SNkorn = -SNkorn

   IF (IOpfp > 0) THEN
      !       input organic phosphorus
      IOrp = PAd(IOpfp + IVl1)
   ELSE
      !       no input organic phosphorus
      IOrp = 0.0
   END IF

   inorp = IOrp + PLadep(2)

   !     advect organic phosphorus
   dorp = ORp
   CALL advect(inorp, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dorp, ROorp, OOrp)

   CALL sink(VOl, AVdepe, REfset, dorp, SNkorp)
   ORp = REAL(dorp, KIND=KIND(ORp))
   SNkorp = -SNkorp

   IF (IOcfp > 0) THEN
      !       input total organic carbon
      IOrc = PAd(IOcfp + IVl1)
   ELSE
      !       no input total organic carbon
      IOrc = 0.0
   END IF

   inorc = IOrc + PLadep(3)

   !     advect total organic carbon
   dorc = ORc
   CALL advect(inorc, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dorc, ROorc, OOrc)
   CALL sink(VOl, AVdepe, REfset, dorc, SNkorc)
   ORc = REAL(dorc, KIND=KIND(ORc))
   SNkorc = -SNkorc

   IF (AVdepe > 0.17) THEN
      !       enough water to warrant computation of water quality reactions

      IF (FRrif < 1.0) THEN
         !         make adjustments to average water velocity and depth for the
         !         portion of the reach that consists of riffle areas.
         IF (RO < RIfcq1) THEN
            !           below first cutoff flow
            i = 1
         ELSE IF (RO < RIfcq2) THEN
            !           below second cutoff flow
            i = 2
         ELSE IF (RO < RIfcq3) THEN
            !           below third cutoff flow
            i = 3
         ELSE
            !           above third cutoff flow
            i = 4
         END IF
         !         calculate the adjusted velocity and depth for riffle sections
         BAlvel = RIfvel(i) * AVvele
         BAldep = RIfdep(i) * AVdepe
      ELSE
         !         use full depth and velocity
         BAlvel = AVvele
         BAldep = AVdepe
      END IF

      !       calculate solar radiation absorbed; solrad is the solar
      !       radiation at gage, corrected for location of reach; 0.97
      !       accounts for surface reflection (assumed 3 per cent); cfsaex
      !       is the ratio of radiation incident to water surface to gage
      !       radiation values (accounts for regional differences, shading
      !       of water surface, etc); inlit is a measure of light intensity
      !       immediately below surface of reach/res and is expressed as
      !       ly/min, adjusted for fraction that is photosynthetically
      !       active.
      !THJ        SOLRAD= PAD(SOLFP + IVL1)
      reqfg = 2
      tsnam = "SOLRAD"
      CALL hreqts(SOlfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SOlrad)
      inlit = 0.97 * CFsaex * SOlrad / DElt * PAradf

      IF (SDltfg == 1) THEN
         !         influence of sediment on light extinction is considered
         IF (SEdfg == 0) THEN
            !           read total sediment conc. from pad; units are mg/l
            !THJ            SSED(4)= PAD(SSEDFP(4) + IVL1)
            reqfg = 5
            tsnam = "SSED  "
            tssub(1) = 4
            msecnm = "SEDTRN"
            opfgnm = "SDLTFG"
            CALL hreqts(SSedfp(4), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, SDltfg, SSed(4))
            tssub(1) = 1
            !           data are available from module section sedtrn
         END IF

         !         estimate contribution of sediment to light extinction
         extsed = LItsed * SSed(4)

      ELSE IF (SDltfg == 2) THEN
         !         equations from DSSAMt for estimating the extinction coefficient
         !         based on discharge and turbidity

         !         estimate turbidity based on linear regression on flow
         turb = CTrbq1 * RO**CTrbq2

         !         estimate the portion of the extinction coefficient due to
         !         sediment based upon a system-wide regression of total
         !         extinction to turbidity, and then subtracting the
         !         base extinction coefficient
         extsed = (CKtrb1 * turb**CKtrb2) - EXtb
         !           no effective sediment shading
         IF (extsed < 0.0) extsed = 0.0
      ELSE
         !         sediment light extinction not considered
         extsed = 0.0
      END IF

      !       calculate contribution of phytoplankton to light extinction
      !       (self-shading)
      extcla = 0.00452 * PHyto * CVbcl

      !       calculate light available for algal growth
      CALL litrch(inlit, EXtb, extcla, extsed, AVdepe, BAldep, PHyfg, BAlfg, phylit, ballit, &
            & cflit)

      IF (PHyfg == 1) THEN
         !         simulate phytoplankton
         CALL phyrx(phylit, TW, TAlgrl, TAlgrh, TAlgrm, MAlgr, CMmp, CMmnp, TAmfg, AMrfg, NSfg, &
               & CMmn, CMmlt, DElt60, cflit, ALr20, CVbpn, PHfg, DEcfg, CVbpc, PAldh, NAldh, &
               & CLaldh, ALdl, ALdh, ANaer, OXald, ALnpr, CVbo, refr, CVnrbo, CVpb, CVbcl, CO2, &
               & NMingr, PMingr, CMingr, LMingr, NMinc, PHfxfg, PHmxfx, PHfxad, PO4, NO3, TAm, &
               & DOx, ORn, ORp, ORc, BOd, PHyto, LImphy, PYco2, PHycla, dophy, bodphy, tamphy, &
               & no3phy, po4phy, phdth, phgro, ornphy, orpphy, orcphy)

         !         compute associated fluxes
         PHydox = dophy * volsp
         PHybod = bodphy * volsp
         PHytam = tamphy * volsp
         PHyno3 = no3phy * volsp
         PHypo4 = po4phy * volsp
         DThphy = -phdth * volsp
         GRophy = phgro * volsp
         PHyorn = ornphy * volsp
         PHyorp = orpphy * volsp
         PHyorc = orcphy * volsp

         IF (ZOofg == 1) THEN
            !           simulate zooplankton
            CALL zorx(ZFil20, TCzfil, TW, PHyto, MZoeat, ZExdel, CVpb, ZRes20, TCzres, ANaer, &
                  & ZOmass, TAmfg, refr, ZFood, ZD, OXzd, CVbn, CVbp, CVbc, CVnrbo, CVbo, DOx, &
                  & BOd, ZOo, ORn, ORp, ORc, TAm, NO3, PO4, zeat, ZOco2, dozoo, bodzoo, nitzoo, &
                  & po4zoo, zgro, zdth, zorn, zorp, zorc)

            !           compute associated fluxes
            ZOodox = -dozoo * volsp
            ZOobod = bodzoo * volsp
            IF (TAmfg/=0) THEN
               !             ammonia on, so nitrogen excretion goes to ammonia
               ZOotam = nitzoo * volsp
            ELSE
               !             ammonia off, so nitrogen excretion goes to nitrate
               ZOono3 = nitzoo * volsp
            END IF
            ZOopo4 = po4zoo * volsp
            ZOophy = -zeat * volsp
            ZOoorn = zorn * volsp
            ZOoorp = zorp * volsp
            ZOoorc = zorc * volsp
            GRozoo = zgro * volsp
            DThzoo = -zdth * volsp
            TOtzoo = GRozoo + DThzoo

            !           update phytoplankton state variable to account for
            !           zooplankton predation
            PHyto = PHyto - zeat

            !           convert phytoplankton expressed as mg biomass/l to
            !           chlorophyll a expressed as ug/l
            PHycla = PHyto * CVbcl
         END IF
         TOtphy = SNkphy + ZOophy + DThphy + GRophy
      END IF

      IF (BAlfg == 1) THEN
         !         simulate benthic algae
         CALL balrx(ballit, TW, TAlgrl, TAlgrh, TAlgrm, MAlgr, CMmp, CMmnp, TAmfg, AMrfg, NSfg, &
               & CMmn, CMmlt, DElt60, cflit, ALr20, CVbpn, PHfg, DEcfg, CVbpc, PAldh, NAldh, &
               & ALdl, ALdh, ANaer, OXald, CFbalg, CFbalr, ALnpr, CVbo, refr, CVnrbo, CVpb, &
               & MBal, DEpcor, CVbcl, CO2, NMingr, PMingr, CMingr, LMingr, NMinc, PO4, NO3, &
               & TAm, DOx, ORn, ORp, ORc, BOd, BEnal(1), LImbal(1), BAco2, BAlcla(1), dobalg, &
               & bodbal, tambal, no3bal, po4bal, bgro(1), bdth(1), ornbal, orpbal, orcbal)

         !         compute associated fluxes
         BAldox = dobalg * volsp
         BAlbod = bodbal * volsp
         BAltam = tambal * volsp
         BAlno3 = no3bal * volsp
         BAlpo4 = po4bal * volsp
         BAlorn = ornbal * volsp
         BAlorp = orpbal * volsp
         BAlorc = orcbal * volsp
         grobal(1) = bgro(1)
         dthbal(1) = -bdth(1)
      ELSE IF (BAlfg == 2) THEN
         !         simulate enhanced benthic algae equations from DSSAMt

         !         first check for required input timeseries
         IF (BInvfg == 1) THEN
            !           require input of BINV as a timeseries
            reqfg = 4
            tsnam = "BINV"
            opfgnm = "BINVFG"
            CALL hreqts(BInvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, BInvfg, BInv)
            !         ELSE IF (BINVFG .EQ. 3) THEN
            !           varies monthly
            !             interpolate a new value
            IF (DAyfg == 1) BInv = dayval(BInvm(MOn), BInvm(NXtmon), DAy, NDays)
         END IF

         !         then perform reactions
         CALL balrx2(ballit, TW, TAmfg, NSfg, DElt60, CVbpn, PHfg, DEcfg, CVbpc, ALnpr, CVbo, &
               & refr, CVnrbo, CVpb, DEpcor, CVbcl, CO2, NUmbal, MBalgr, CMmpb, CMmnb, BAlr20, &
               & TCbalg, BAlvel, CMmv, BFixfg, CSlit, CMmd1, CMmd2, TCbalr, FRrif, CRemvl, &
               & CMmbi, BInv, TCgraz, CSlof1, CSlof2, MInbal, FRavl, BNpfg, CAmpr, NMingr, &
               & PMingr, CMingr, LMingr, NMinc, NMaxfx, GRores, PO4, NO3, TAm, DOx, ORn, ORp, &
               & ORc, BOd, BEnal, LImbal, BAco2, BAlcla, dobalg, bodbal, tambal, no3bal, &
               & po4bal, bgro, bdth, ornbal, orpbal, orcbal)

         !         compute associated fluxes
         BAldox = dobalg * volsp
         BAlbod = bodbal * volsp
         BAltam = tambal * volsp
         BAlno3 = no3bal * volsp
         BAlpo4 = po4bal * volsp
         BAlorn = ornbal * volsp
         BAlorp = orpbal * volsp
         BAlorc = orcbal * volsp
         DO i = 1, NUmbal
            grobal(i) = bgro(i)
            dthbal(i) = -bdth(i)
         END DO
      END IF
   ELSE
      !       not enough water in reach/res to warrant simulation of
      !       quality processes
      PHyorn = 0.0
      BAlorn = 0.0
      ZOoorn = 0.0
      PHyorp = 0.0
      BAlorp = 0.0
      ZOoorp = 0.0
      PHyorc = 0.0
      BAlorc = 0.0
      ZOoorc = 0.0
      PYco2 = 0.0
      BAco2 = 0.0
      ZOco2 = 0.0
      PHydox = 0.0
      ZOodox = 0.0
      BAldox = 0.0
      PHybod = 0.0
      ZOobod = 0.0
      BAlbod = 0.0
      PHytam = 0.0
      ZOotam = 0.0
      BAltam = 0.0
      PHyno3 = 0.0
      ZOono3 = 0.0
      BAlno3 = 0.0
      PHypo4 = 0.0
      ZOopo4 = 0.0
      BAlpo4 = 0.0

      IF (PHyfg == 1) THEN
         !         water scarcity limits phytoplankton growth
         LImphy = 1.0
         PHycla = PHyto * CVbcl
         GRophy = 0.0
         DThphy = 0.0
         ZOophy = 0.0
         TOtphy = SNkphy
      END IF

      IF (BAlfg == 1) THEN
         !         water scarcity limits benthic algae growth
         LImbal(1) = 1.0
         BAlcla(1) = BEnal(1) * CVbcl
         grobal(1) = 0.0
         dthbal(1) = 0.0
      ELSE IF (BAlfg == 2) THEN
         !         water scarcity limits benthic algae growth
         DO i = 1, NUmbal
            LImbal(i) = 1.0
            BAlcla(i) = BEnal(i) * CVbcl
            grobal(i) = 0.0
            dthbal(i) = 0.0
         END DO
      END IF

      IF (ZOofg == 1) THEN
         !         water scarcity limits zooplankton growth
         GRozoo = 0.0
         DThzoo = 0.0
         TOtzoo = 0.0
      END IF
   END IF

   IF (BAlfg >= 1) THEN
      !       store final benthic sums and fluxes in common block
      TBenal(1) = 0.0
      GRotba = 0.0
      DThtba = 0.0
      DO i = 1, NUmbal
         FLxbal(1, i) = grobal(i)
         FLxbal(2, i) = dthbal(i)
         FLxbal(3, i) = grobal(i) + dthbal(i)
         TBenal(1) = TBenal(1) + BEnal(i)
         GRotba = GRotba + grobal(i)
         DThtba = DThtba + dthbal(i)
      END DO
      TBenal(2) = TBenal(1) * CVbcl
      TOttba = GRotba + DThtba
   END IF

   !     compute final process fluxes for oxygen, nutrients and organics
   TOtdox = REadox + BOddox + BEndox + NItdox + PHydox + ZOodox + BAldox
   TOtbod = DEcbod + BNrbod + SNkbod + DEnbod + PHybod + ZOobod + BAlbod
   TOtno3 = NItno3 + DEnno3 + BOdno3 + PHyno3 + ZOono3 + BAlno3
   TOttam = NIttam + VOlnh3 + BNrtam + BOdtam + PHytam + ZOotam + BAltam
   TOtpo4 = BNrpo4 + BOdpo4 + PHypo4 + ZOopo4 + BAlpo4

   TOtorn = SNkorn + PHyorn + ZOoorn + BAlorn
   TOtorp = SNkorp + PHyorp + ZOoorp + BAlorp
   TOtorc = SNkorc + PHyorc + ZOoorc + BAlorc

   !     compute summaries of total organics, total n and p, and potbod

   !     concentrations
   IF (VOl > 0.0) THEN
      !       compute summary concentrations
      DO i = 1, 3
         lsnh4(i) = REAL(RSnh4(i) / VOl, KIND=KIND(lsnh4(i)))
         lspo4(i) = REAL(RSpo4(i) / VOl, KIND=KIND(lspo4(i)))
      END DO
      CALL pksums(PHyfg, ZOofg, TAmfg, NO2fg, PO4fg, ADnhfg, ADpofg, CVbn, CVbp, CVbc, CVbo, &
            & CVnrbo, PHyto, ZOo, ORn, ORp, ORc, NO3, TAm, NO2, lsnh4(1), lsnh4(2), lsnh4(3), &
            & PO4, lspo4(1), lspo4(2), lspo4(3), BOd, TOrn, TOrp, TOrc, POtbod, TN, TP)
   ELSE
      !       undefined summary concentrations
      TOrn = -1.0E30
      TOrp = -1.0E30
      TOrc = -1.0E30
      POtbod = -1.0E30
      TN = -1.0E30
      TP = -1.0E30
   END IF

   IF (PLkfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option
      !       don't recalc concentration
      PHyto = tmpphy
      ZOo = tmpzoo
      PHycla = tmpcla
      ORn = tmporn
      ORp = tmporp
      ORc = tmporc
      TOrn = tmptorn
      TOrp = tmptorp
      TOrc = tmptorc
      POtbod = tmppot
      TN = tmptn
      TP = tmptp
   END IF

   !     total inflows
   inno3 = INo3 + NUadep(1)
   intam = ITam + NUadep(2)
   inpo4 = IPo4 + NUadep(3)
   CALL pksums(PHyfg, ZOofg, TAmfg, NO2fg, PO4fg, ADnhfg, ADpofg, CVbn, CVbp, CVbc, CVbo, CVnrbo, &
         & IPhyto, IZoo, inorn, inorp, inorc, inno3, intam, INo2, ISnh4(1), ISnh4(2), ISnh4(3) &
         & , inpo4, ISpo4(1), ISpo4(2), ISpo4(3), IBod, ITorn, ITorp, ITorc, dumval, ITotn, &
         & ITotp)

   !     total outflows
   CALL pksums(PHyfg, ZOofg, TAmfg, NO2fg, PO4fg, ADnhfg, ADpofg, CVbn, CVbp, CVbc, CVbo, CVnrbo, &
         & ROphyt, ROzoo, ROorn, ROorp, ROorc, ROno3, ROtam, ROno2, ROsnh4(1), ROsnh4(2), &
         & ROsnh4(3), ROpo4, ROspo4(1), ROspo4(2), ROspo4(3), RObod, ROtorn, ROtorp, ROtorc, &
         & dumval, ROtotn, ROtotp)

   IF (NExits > 1) THEN
      !       outflows by exit
      DO i = 1, NExits
         CALL pksums(PHyfg, ZOofg, TAmfg, NO2fg, PO4fg, ADnhfg, ADpofg, CVbn, CVbp, CVbc, CVbo, &
               & CVnrbo, OPhyt(i), OZoo(i), OOrn(i), OOrp(i), OOrc(i), ONo3(i), OTam(i), &
               & ONo2(i), OSnh4(i, 1), OSnh4(i, 2), OSnh4(i, 3), OPo4(i), OSpo4(i, 1), OSpo4(i, 2),&
               & OSpo4(i, 3), OBod(i), OTorn(i), OTorp(i), OTorc(i), dumval, OTotn(i), OTotp(i) &
               & )
      END DO
   END IF

   !     recompute ammonia ionization
   !BRB  added call to ammion to redistribute TAM after algal influence
   CALL ammion(TW, PHval, TAm, NH3, NH4)

END SUBROUTINE plank


SUBROUTINE advplk(Iplank, Vols, Srovol, Vol, Erovol, Sovol, Eovol, Nexits, Oref, Mxstay, Seed, &
      & Delts, Plank, Roplk, Oplk)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Advect plankton

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Iplank
   REAL(KIND=REAL64), INTENT(IN) :: Vols
   REAL, INTENT(IN) :: Srovol
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Erovol
   REAL, INTENT(IN) :: Sovol
   REAL, INTENT(IN) :: Eovol
   INTEGER, INTENT(IN) :: Nexits
   REAL, INTENT(IN) :: Oref
   REAL, INTENT(IN) :: Mxstay
   REAL, INTENT(IN) :: Seed
   REAL, INTENT(IN) :: Delts
   REAL, INTENT(INOUT) :: Plank
   REAL, INTENT(INOUT) :: Roplk
   REAL, INTENT(OUT), DIMENSION(Nexits) :: Oplk
   DIMENSION Sovol(Nexits), Eovol(Nexits)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IPLANK - ???
   !     VOLS   - ???
   !     SROVOL - ???
   !     VOL    - volume of water in reach above bed
   !     EROVOL - ???
   !     SOVOL  - ???
   !     EOVOL  - ???
   !     NEXITS - number of exits from the operation
   !     OREF   - ???
   !     MXSTAY - ???
   !     SEED   - ???
   !     DELTS  - ???
   !     PLANK  - ???
   !     ROPLK  - ???
   !     OPLK   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: dplkad
   REAL :: mstay, oflo, plnkad, stay
   INTEGER :: n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL advect

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate concentration of plankton not subject to advection
   !     during interval
   oflo = (Srovol + Erovol) / Delts

   IF (Oref > 0.0 .AND. oflo / Oref <= 100.0) THEN
      stay = (Mxstay - Seed) * (2.0**(-oflo / Oref)) + Seed
   ELSE
      stay = Seed
   END IF

   IF (Plank > stay) THEN
      !       convert stay to units of mass; this mass will be converted
      !       back to units of concentration based on the volume of the
      !       reach/res at the end of the interval
      mstay = REAL(stay * Vols, KIND=KIND(mstay))

      !       determine concentration of plankton subject to advection;
      !       this value is passed into subroutine advect
      plnkad = Plank - stay

      !       advect plankton
      dplkad = plnkad
      CALL advect(Iplank, Vols, Srovol, Vol, Erovol, Sovol, Eovol, Nexits, dplkad, Roplk, Oplk)
      plnkad = REAL(dplkad, KIND=KIND(plnkad))

      !       determine final concentration of plankton in reach/res after
      !       advection
      IF (Vol > 0.0) THEN
         Plank = REAL(plnkad + mstay / Vol, KIND=KIND(Plank))
      ELSE
         Plank = plnkad
      END IF
   ELSE
      !       no plankton leaves the reach/res
      Roplk = 0.0
      DO n = 1, Nexits
         Oplk(n) = 0.0
      END DO
      mstay = REAL(Plank * Vols, KIND=KIND(mstay))

      IF (Vol > 0.0) THEN
         Plank = REAL((mstay + Iplank) / Vol, KIND=KIND(Plank))
      ELSE
         Plank = -1.0E30
      END IF
   END IF

END SUBROUTINE advplk


SUBROUTINE algro(Light, Po4, No3, Tw, Talgrl, Talgrh, Talgrm, Malgr, Cmmp, Cmmnp, Tamfg, Amrfg, &
      & Tam, Nsfg, Cmmn, Cmmlt, Alr20, Cflit, Delt60, Nmingr, Pmingr, Lmingr, Phfxfg, &
      & Phmxfx, Phfxad, Lim, Gro, Res)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate unit growth and respiration rates for algae
   !     population; both are expressed in units of per interval

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Light
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Talgrl
   REAL, INTENT(IN) :: Talgrh
   REAL, INTENT(IN) :: Talgrm
   REAL, INTENT(IN) :: Malgr
   REAL, INTENT(IN) :: Cmmp
   REAL, INTENT(IN) :: Cmmnp
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: Amrfg
   REAL, INTENT(IN) :: Tam
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cmmn
   REAL, INTENT(IN) :: Cmmlt
   REAL, INTENT(IN) :: Alr20
   REAL, INTENT(IN) :: Cflit
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Lmingr
   INTEGER, INTENT(IN) :: Phfxfg
   REAL, INTENT(IN) :: Phmxfx
   REAL, INTENT(IN) :: Phfxad
   REAL, INTENT(OUT) :: Lim
   REAL, INTENT(OUT) :: Gro
   REAL, INTENT(OUT) :: Res

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LIGHT  - ???
   !     PO4    - ???
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TW     - water temperature in degrees C
   !     TALGRL - ???
   !     TALGRH - ???
   !     TALGRM - ???
   !     MALGR  - ???
   !     CMMP   - ???
   !     CMMNP  - ???
   !     TAMFG  - ???
   !     AMRFG  - ???
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NSFG   - ???
   !     CMMN   - ???
   !     CMMLT  - ???
   !     ALR20  - ???
   !     CFLIT  - ???
   !     DELT60 - simulation time interval in hours
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     LMINGR - minimum light intensity for algal growth
   !     PHFXFG - N Fixation simulation flag (0-No, 1-Yes)
   !     PHMXFX - conc of inorganic N above which fixation does not occur
   !     PHFXAD - adjustment factor for algal growth when N fixation active
   !     LIM    - code for limiting factor in growth
   !     GRO    - growth rate
   !     RES    - respiration rate

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: grol, gron, grop, lolim, malgn, malgrt, mmn, tcmalg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Light <= Lmingr) THEN
      !       no algal growth occurs; necessary light is not available
      Gro = 0.0
      Lim = 4.0
      !       sufficient light to support growth
   ELSE IF (Po4 <= Pmingr .OR. No3 <= Nmingr) THEN
      !         no algal growth occurs; necessary nutrients are not
      !         available
      Gro = 0.0
      Lim = 2.0
      !         sufficient nutrients to support growth
   ELSE IF (Tw > Talgrl .AND. Tw < Talgrh) THEN
      !           water temperature allows growth

      !           calculate temperature correction fraction
      IF (Tw < Talgrm) THEN
         tcmalg = (Tw - Talgrl) / (Talgrm - Talgrl)
      ELSE
         !             no temperature correction to maximum unit growth rate
         !             is necessary; water temperature is in the optimum
         !             range for phytoplankton growth
         tcmalg = 1.0
      END IF

      !           perform temperature correction to maximum unit growth
      !           rate; units of malgrt are per interval
      malgrt = Malgr * tcmalg

      !           calculate maximum phosphorus limited unit growth rate
      grop = malgrt * Po4 * No3 / ((Po4 + Cmmp) * (No3 + Cmmnp))

      !           calculate the maximum nitrogen limited unit growth rate
      IF (Tamfg/=0) THEN
         !             consider influence of tam on growth rate
         IF (Amrfg/=0) THEN
            !               calculate tam retardation to nitrogen limited
            !               growth rate
            malgn = malgrt - 0.757 * Tam + 0.051 * No3

            !               check that calculated unit growth rate does not
            !               exceed maximum allowable growth rate
            IF (malgn > malgrt) THEN
               malgn = malgrt
            ELSE
               !                 check that calculated unit growth rate is not
               !                 less than .001 of the maximum unit growth rate;
               !                 if it is, set the unit growth rate equal to .001
               !                 of the maximum unit growth rate
               lolim = 0.001 * malgrt
               IF (malgn < lolim) malgn = lolim
            END IF
         ELSE
            !               ammonia retardation is not considered
            malgn = malgrt
         END IF

         IF (Nsfg == 1) THEN
            !               include tam in nitrogen pool for calculation of
            !               nitrogen limited growth rate
            mmn = No3 + Tam
         ELSE IF (Nsfg == 2) THEN
            !               include only tam in nitrogen pool for calculation of
            !               nitrogen limited growth rate
            mmn = Tam
         ELSE
            !               tam is not included in nitrogen pool for calculation
            !               of nitrogen limited growth
            mmn = No3
         END IF
      ELSE
         !             tam is not simulated
         malgn = malgrt
         mmn = No3
      END IF

      IF (Phfxfg/=1) THEN
         !             calculate the maximum nitrogen limited unit growth rate
         gron = (malgn * mmn) / (Cmmn + mmn)
         !             N-fixing blue-green algae.
         !             determine if available nitrogen concentrations are high
         !             enough to suppress nitrogen fixation
      ELSE IF (mmn >= Phmxfx) THEN
         gron = (malgn * mmn) / (Cmmn + mmn)
      ELSE
         !               available nitrogen concentrations do not suppress n-fixation
         !               apply algal growth adjustment
         gron = (mmn * Phfxad) / (Cmmn + mmn * Phfxad)
      END IF

      !           calculate the maximum light limited unit growth rate
      grol = (malgrt * Light) / (Cmmlt + Light)

      !           find the actual algal unit growth rate (gro); gro is
      !           the smallest of the three computed unit growth rates
      !           (grop,gron,grol) and is expressed in units of per
      !           interval; assign a numeric code to lim which will
      !           be printed in the output to indicate the growth limiting
      !           factor for the interval: lim= 1 : 'wat'  i.e. water limited - small depth
      !                                    lim= 2 : 'non'  i.e. extreme low nutrients
      !                                    lim= 3 : 'tem'  i.e. temperature limited
      !                                    lim= 4 : 'lit'  i.e. light-limited
      !                                    lim= 5 : 'nit'  i.e. nitrogen limited
      !                                    lim= 6 : 'po4'  i.e. phosphate limited
      !                                    lim= 7 : 'none' i.e. no limitation - max growth

      IF (grop < gron .AND. grop < grol) THEN
         Gro = grop
         Lim = 6.0
      ELSE IF (gron < grol) THEN
         Gro = gron
         Lim = 5.0
      ELSE
         Gro = grol
         Lim = 4.0
      END IF

      IF (Gro < (0.000001 * Delt60)) Gro = 0.0

      !             there is no limiting factor to cause less than maximum
      !             growth rate
      IF (Gro > (0.95 * malgrt)) Lim = 7.0

      !           adjust growth rate if control volume is not entirely
      !           contained within the euphotic zone; e.g. if only one
      !           half of the control volume is in the euphotic zone, gro
      !           would be reduced to one half of its specified value
      Gro = Gro * Cflit
   ELSE
      !           water temperature does not allow algal growth
      Gro = 0.0
      Lim = 3.0
   END IF

   !     calculate unit algal respiration rate; res is expressed in
   !     units of per interval; alr20 is the respiration rate at 20
   !     degrees c
   Res = Alr20 * Tw / 20.0

END SUBROUTINE algro


SUBROUTINE baldth(Nsfg, No3, Tam, Po4, Paldh, Naldh, Aldl, Aldh, Mbal, Dox, Anaer, Oxald, Bal, &
      & Depcor, Dthbal)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate benthic algae death

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tam
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: Paldh
   REAL, INTENT(IN) :: Naldh
   REAL, INTENT(IN) :: Aldl
   REAL, INTENT(IN) :: Aldh
   REAL, INTENT(IN) :: Mbal
   REAL, INTENT(IN) :: Dox
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN) :: Oxald
   REAL, INTENT(INOUT) :: Bal
   REAL, INTENT(IN) :: Depcor
   REAL, INTENT(OUT) :: Dthbal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     PO4    - ???
   !     PALDH  - ???
   !     NALDH  - ???
   !     ALDL   - ???
   !     ALDH   - ???
   !     MBAL   - ???
   !     DOX    - dissolved oxygen concentration in mg/l
   !     ANAER  - ???
   !     OXALD  - ???
   !     BAL    - ???
   !     DEPCOR - ???
   !     DTHBAL - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ald, balmax, nit, slof

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine whether to use high or low unit death rate; all
   !     unit death rates are expressed in units of per interval

   !     determine available inorganic nitrogen pool for test of
   !     nutrient scarcity
   IF (Nsfg == 1) THEN
      nit = No3 + Tam
   ELSE IF (Nsfg == 2) THEN
      nit = Tam
   ELSE
      nit = No3
   END IF

   IF (Po4 > Paldh .AND. nit > Naldh) THEN
      !       unit death rate is not incremented by nutrient scarcity
      !       check for benthic algae overcrowding
      balmax = Mbal * Depcor

      IF (Bal < balmax) THEN
         !         unit death rate is not incremented by benthic algae
         !         overcrowding
         ald = Aldl
         slof = 0.0
      ELSE
         !         augment unit death rate to account for benthic algae
         !         overcrowding; set bal value equal to maximum; calculate
         !         amount of benthic algae in excess of mbal; these benthic
         !         algae are added to aldth
         ald = Aldh
         slof = Bal - balmax
         Bal = balmax
      END IF
   ELSE
      !       augment unit death rate to account for nutrient scarcity
      ald = Aldh
      !       check for overcrowding
      balmax = Mbal * Depcor
      IF (Bal < balmax) THEN
         slof = 0.0
      ELSE
         slof = Bal - balmax
         Bal = balmax
      END IF
   END IF

   !       conditions are anaerobic, augment unit death rate
   IF (Dox < Anaer) ald = ald + Oxald

   !     use unit death rate to compute death rate; dthbal is expressed
   !     as umoles of phosphorus per liter per interval
   Dthbal = (ald * Bal) + slof

END SUBROUTINE baldth


SUBROUTINE balrx(Ballit, Tw, Talgrl, Talgrh, Talgrm, Malgr, Cmmp, Cmmnp, Tamfg, Amrfg, Nsfg, Cmmn, &
      & Cmmlt, Delt60, Cflit, Alr20, Cvbpn, Phfg, Decfg, Cvbpc, Paldh, Naldh, Aldl, Aldh, &
      & Anaer, Oxald, Cfbalg, Cfbalr, Alnpr, Cvbo, Refr, Cvnrbo, Cvpb, Mbal, Depcor, &
      & Cvbcl, Co2, Nmingr, Pmingr, Cmingr, Lmingr, Nminc, Po4, No3, Tam, Dox, Orn, Orp, &
      & Orc, Bod, Benal, Limbal, Baco2, Balcla, Dobalg, Bodbal, Tambal, No3bal, Po4bal, &
      & Balgro, Bdth, Balorn, Balorp, Balorc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of benthic algae in units of umoles P per
   !     liter; these units are used internally within BALRX so that
   !     algal subroutines may be shared by PHYTO and BALRX; externally,
   !     the benthic algae population is expressed in terms of areal
   !     mass, since the population is resident entirely on the
   !     bottom surface

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ballit
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Talgrl
   REAL, INTENT(IN) :: Talgrh
   REAL, INTENT(IN) :: Talgrm
   REAL, INTENT(IN) :: Malgr
   REAL, INTENT(IN) :: Cmmp
   REAL, INTENT(IN) :: Cmmnp
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: Amrfg
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cmmn
   REAL, INTENT(IN) :: Cmmlt
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Cflit
   REAL, INTENT(IN) :: Alr20
   REAL, INTENT(IN) :: Cvbpn
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   REAL, INTENT(IN) :: Cvbpc
   REAL, INTENT(IN) :: Paldh
   REAL, INTENT(IN) :: Naldh
   REAL, INTENT(IN) :: Aldl
   REAL, INTENT(IN) :: Aldh
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN) :: Oxald
   REAL, INTENT(IN) :: Cfbalg
   REAL, INTENT(IN) :: Cfbalr
   REAL, INTENT(IN) :: Alnpr
   REAL, INTENT(IN) :: Cvbo
   REAL, INTENT(IN) :: Refr
   REAL, INTENT(IN) :: Cvnrbo
   REAL, INTENT(IN) :: Cvpb
   REAL, INTENT(IN) :: Mbal
   REAL, INTENT(IN) :: Depcor
   REAL, INTENT(IN) :: Cvbcl
   REAL, INTENT(IN) :: Co2
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Cmingr
   REAL, INTENT(IN) :: Lmingr
   REAL, INTENT(IN) :: Nminc
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Orn
   REAL, INTENT(INOUT) :: Orp
   REAL, INTENT(INOUT) :: Orc
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(INOUT) :: Benal
   REAL, INTENT(OUT) :: Limbal
   REAL, INTENT(INOUT) :: Baco2
   REAL, INTENT(OUT) :: Balcla
   REAL, INTENT(INOUT) :: Dobalg
   REAL, INTENT(INOUT) :: Bodbal
   REAL, INTENT(OUT) :: Tambal
   REAL, INTENT(OUT) :: No3bal
   REAL, INTENT(OUT) :: Po4bal
   REAL, INTENT(OUT) :: Balgro
   REAL, INTENT(OUT) :: Bdth
   REAL, INTENT(INOUT) :: Balorn
   REAL, INTENT(INOUT) :: Balorp
   REAL, INTENT(INOUT) :: Balorc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BALLIT - ???
   !     TW     - water temperature in degrees C
   !     TALGRL - ???
   !     TALGRH - ???
   !     TALGRM - ???
   !     MALGR  - ???
   !     CMMP   - ???
   !     CMMNP  - ???
   !     TAMFG  - ???
   !     AMRFG  - ???
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     CMMN   - ???
   !     CMMLT  - ???
   !     DELT60 - simulation time interval in hours
   !     CFLIT  - ???
   !     ALR20  - ???
   !     CVBPN  - ???
   !     PHFG   - ???
   !     DECFG  - ???
   !     CVBPC  - ???
   !     PALDH  - ???
   !     NALDH  - ???
   !     ALDL   - ???
   !     ALDH   - ???
   !     ANAER  - ???
   !     OXALD  - ???
   !     CFBALG - ???
   !     CFBALR - ???
   !     ALNPR  - ???
   !     CVBO   - ???
   !     REFR   - ???
   !     CVNRBO - ???
   !     CVPB   - ???
   !     MBAL   - ???
   !     DEPCOR - ???
   !     CVBCL  - ???
   !     CO2    - ???
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     CMINGR - minimum CO2-carbon concentration for algal growth
   !     LMINGR - minimum light intensity for algal growth
   !     PO4    - ???
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     DOX    - dissolved oxygen concentration in mg/l
   !     ORN    - ???
   !     ORP    - ???
   !     ORC    - ???
   !     BOD    - ???
   !     BENAL  - ???
   !     LIMBAL - ???
   !     BACO2  - ???
   !     BALCLA - ???
   !     DOBALG - ???
   !     BODBAL - ???
   !     TAMBAL - ???
   !     NO3BAL - ???
   !     PO4BAL - ???
   !     BALGRO - ???
   !     BDTH   - ???
   !     BALORN - ???
   !     BALORP - ???
   !     BALORC - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: bal, dthbal, gro, grobal, grtotn, minbal, r0, res
   INTEGER :: i0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL algro, baldth, grochk, nutrup, orgbal

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   r0 = 0.0

   !     convert benal to units of umoles phosphorus/l (bal) for
   !     internal calculations
   bal = (Benal / Cvpb) * Depcor

   !     compute unit growth and respiration rates for benthic algae;
   !     determine growth limiting factor
   CALL algro(Ballit, Po4, No3, Tw, Talgrl, Talgrh, Talgrm, Malgr, Cmmp, Cmmnp, Tamfg, Amrfg, Tam, &
         & Nsfg, Cmmn, Cmmlt, Alr20, Cflit, Delt60, Nmingr, Pmingr, Lmingr, i0, r0, r0, Limbal, &
         & gro, res)

   !     calculate net growth rate of algae; grobal is expressed as
   !     umoles phosphorus per liter per interval; benthic algae growth
   !     will be expressed in terms of volume rather than area for the
   !     duration of the subroutines subordinate to balrx; the output
   !     values for benthic algae are converted to either mg biomass per
   !     sq meter or mg chla per sq meter, whichever the user
   !     specifies; cfbalg and cfbalr are the specified ratio of benthic
   !     algae growth rate to phytoplankton growth rate and ratio of
   !     benthic algae respiration rate to phytoplankton respiration
   !     rate, respectively

   grobal = (gro * Cfbalg - res * Cfbalr) * bal

   IF (grobal > 0.0) THEN
      !       adjust growth rate to account for limitations imposed by
      !       availability of required nutrients
      grtotn = grobal
      CALL grochk(Po4, No3, Tam, Phfg, Decfg, Co2, Cvbpc, Cvbpn, Nsfg, Nmingr, Pmingr, Cmingr, i0, &
            & grtotn, grobal)
   END IF

   !     calculate benthic algae death
   CALL baldth(Nsfg, No3, Tam, Po4, Paldh, Naldh, Aldl, Aldh, Mbal, Dox, Anaer, Oxald, bal, &
         & Depcor, dthbal)

   !     determine the new benthic algae population
   bal = bal + grobal

   !     adjust net growth rate, if necessary, so that population
   !     does not fall below minimum level
   minbal = 0.0001 * Depcor
   IF (bal < minbal) THEN
      grobal = grobal + (minbal - bal)
      bal = minbal
   END IF
   bal = bal - dthbal

   !     adjust death rate, if necessary, so that population does not
   !     drop below minimum level
   IF (bal < minbal) THEN
      dthbal = dthbal - (minbal - bal)
      bal = minbal
   END IF

   !     update do state variable to account for net effect of benthic
   !     algae photosynthesis and respiration
   Dobalg = Cvpb * Cvbo * grobal
   !     dox   = dox + (cvpb*cvbo*grobal)
   IF (Dox > -Dobalg) THEN
      Dox = Dox + Dobalg
   ELSE
      Dobalg = -Dox
      Dox = 0.0
   END IF

   !     calculate amount of refractory organic constituents which result
   !     from benthic algae death
   Balorn = Refr * dthbal * Cvbpn * 0.014
   Balorp = Refr * dthbal * 0.031
   Balorc = Refr * dthbal * Cvbpc * 0.012

   !     calculate amount of nonrefractory organics (bod) which result
   !     from benthic algae death
   Bodbal = Cvnrbo * Cvpb * dthbal

   !     perform materials balance resulting from benthic algae death
   CALL orgbal(Balorn, Balorp, Balorc, Bodbal, Orn, Orp, Orc, Bod)

   !     perform materials balance resulting from uptake of nutrients
   !     by benthic algae
   CALL nutrup(grobal, Nsfg, Cvbpn, Alnpr, Cvbpc, Phfg, Decfg, Nminc, Po4, Tam, No3, Baco2, &
         & Tambal, No3bal, Po4bal)
   Baco2 = -Baco2

   !     convert bal back to external units; benal is expressed as
   !     mg biomass/m2 and balcla is expressed as ug chlorophyll a/m2
   Benal = (bal * Cvpb) / Depcor
   Balgro = (grobal * Cvpb) / Depcor
   Bdth = (dthbal * Cvpb) / Depcor
   Balcla = Benal * Cvbcl

END SUBROUTINE balrx


SUBROUTINE grochk(Po4, No3, Tam, Phfg, Decfg, Co2, Cvbpc, Cvbpn, Nsfg, Nmingr, Pmingr, Cmingr, &
      & Nfixfg, Grtotn, Grow)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check whether computed growth rate demands too much of any
   !     nutrient; adjust growth rate, if necessary, so that at least
   !     minimum allowed level of each nutrient remains after growth

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tam
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   REAL, INTENT(IN) :: Co2
   REAL, INTENT(IN) :: Cvbpc
   REAL, INTENT(IN) :: Cvbpn
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Cmingr
   INTEGER, INTENT(IN) :: Nfixfg
   REAL, INTENT(IN) :: Grtotn
   REAL, INTENT(INOUT) :: Grow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PO4    - ???
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     PHFG   - ???
   !     DECFG  - ???
   !     CO2    - ???
   !     CVBPC  - ???
   !     CVBPN  - ???
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     CMINGR - minimum CO2-carbon concentration for algal growth
   !     NFIXFG - flag indicating if N-fixation occurs
   !     GRTOTN - cumulative algal growth that affects available N
   !     GROW   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: uplim, uplimc, uplimn, uplimp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate growth rate which results in minimum free po4
   !     remaining after growth; uplimp is expressed as umoles
   !     phosphorus per liter per interval
   uplimp = (Po4 - Pmingr) * 32.29

   !     calculate growth rate which results in minimum free
   !     inorganic nitrogen remaining after growth; uplimn is expressed
   !     as umoles phosphorus per interval
   IF (Nsfg == 0) THEN
      !       tam is not considered as a possible nutrient
      uplimn = (No3 - Nmingr) * 71.43 / Cvbpn
   ELSE IF (Nsfg == 2) THEN
      !       no3 is not considered as a possible nutrient
      uplimn = (Tam - Nmingr) * 71.43 / Cvbpn
   ELSE
      uplimn = (No3 + Tam - Nmingr) * 71.43 / Cvbpn
   END IF

   uplimc = 1.0E30
   IF (Phfg/=0 .AND. Phfg/=2 .AND. Decfg == 0) THEN
      !       phcarb is on, and co2 is being considered as a possible
      !       limiting nutrient to algal growth
      !         calculate growth rate which results in minimum free
      !         carbon dioxide remaining after growth; uplimc is expressed
      !         as umoles phosphorus per liter per interval
      IF (Co2 >= 0.0) uplimc = (Co2 - Cmingr) * 83.33 / Cvbpc
   END IF

   !     calculate difference between available nutrient concentrations and
   !     nutrients needed for modeled growth; amount needed for growth may differ
   !     for N if nitrogen-fixation occurs in any of the algal types
   uplimp = uplimp - Grow
   uplimn = uplimn - Grtotn
   uplimc = uplimc - Grow

   !     check that calculated growth does not result in less than
   !     minimum allowed concentrations of orthophosphate, inorganic
   !     nitrogen, or carbon dioxide; if it does, adjust growth

   IF (Nfixfg/=1) THEN
      !       n-fixation is not occurring for this algal type
      uplim = min(uplimp, uplimn, uplimc)
   ELSE
      !       n-fixation is occurring, nitrogen does not limit growth
      uplim = min(uplimp, uplimc)
   END IF
   !       reduce growth rate to limit
   IF (uplim < 0.0) Grow = Grow + uplim

END SUBROUTINE grochk


SUBROUTINE litrch(Inlit, Extb, Extcla, Extsed, Avdepe, Baldep, Phyfg, Balfg, Phylit, Ballit, &
      & Cflit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   REAL, PARAMETER :: LN01 = 4.60517

   !  + + + PURPOSE + + +
   !     Calculate light correction factor to algal growth (cflit);
   !     determine amount of light available to phytoplankton and benthic
   !     algae

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Inlit
   REAL, INTENT(IN) :: Extb
   REAL, INTENT(IN) :: Extcla
   REAL, INTENT(IN) :: Extsed
   REAL, INTENT(IN) :: Avdepe
   REAL, INTENT(IN) :: Baldep
   INTEGER, INTENT(IN) :: Phyfg
   INTEGER, INTENT(IN) :: Balfg
   REAL, INTENT(INOUT) :: Phylit
   REAL, INTENT(INOUT) :: Ballit
   REAL, INTENT(INOUT) :: Cflit

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INLIT  - light in langleys per minute
   !     EXTB   - base extinction coefficient for light in per foot
   !     EXTCLA - phytoplankton self-shading ext. coeff. in per foot
   !     EXTSED - suspended sediment extinction coefficient in per foot
   !     AVDEPE - depth in feet
   !     BALDEP - adjusted depth for benthic algae in feet
   !     PHYFG  - phytoplankton simulated?
   !     BALFG  - benthic algae simulated?
   !     PHYLIT - light avail. to phytoplankton in langleys per minute
   !     BALLIT - light avail. to benthic algae in langleys per minute
   !     CFLIT  - light correction factor to algal growth

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     4.60517 = minus natural log 0.01

   REAL :: eudep, extco

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Inlit > 0.0) THEN
      !       calculate extinction of light based on the base extinction
      !       coefficient of the water incremented by self-shading effects
      !       of phytoplankton and light extinction due to total sediment
      !       suspension
      extco = Extb + Extcla + Extsed

      !       calculate euphotic depth; euphotic depth is the distance,
      !       in feet, below the surface of the water body at which one
      !       percent of incident light is present
      eudep = LN01 / extco

      IF (eudep < Avdepe) THEN
         !         calculate fraction of layer which is contained in the
         !         euphotic zone; this fraction, cflit, will be multiplied
         !         by calculated growth in algro to assure that growth only
         !         occurs in the euphotic zone
         Cflit = eudep / Avdepe
         IF (Cflit < 0.0001) Cflit = 0.0
      ELSE
         Cflit = 1.0
      END IF

      IF (Phyfg/=0) THEN
         !         calculate amount of light available to phytoplankton; all
         !         phytoplankton are assumed to be at mid-depth of the reach;
         !         light is expressed as langleys per minute
         Phylit = Inlit * exp(-extco * (0.5 * min(eudep, Avdepe)))
         IF (Phylit < 0.0001) Phylit = 0.0
      END IF

      IF (Balfg/=0) THEN
         !         calculate amount of light available to benthic algae; all
         !         benthic algae are assumed to be at the bottom depth of the
         !         reach;light is expressed as langleys per minute
         Ballit = Inlit * exp(-extco * Baldep)
         IF (Ballit < 0.0001) Ballit = 0.0
      END IF
   ELSE
      !       there is no incident solar radiation; algal growth cannot
      !       occur
      Cflit = 0.0
      Phylit = 0.0
      Ballit = 0.0
   END IF

END SUBROUTINE litrch


SUBROUTINE nutrup(Grow, Nsfg, Cvbpn, Alnpr, Cvbpc, Phfg, Decfg, Nminc, Po4, Tam, No3, Alco2, &
      & Tamalg, No3alg, Po4alg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform materials balance for transformation from inorganic to
   !     organic material; uptake of PO4, NO3, TAM, and CO2 are considered

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Grow
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cvbpn
   REAL, INTENT(IN) :: Alnpr
   REAL, INTENT(IN) :: Cvbpc
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   REAL, INTENT(IN) :: Nminc
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(OUT) :: Alco2
   REAL, INTENT(OUT) :: Tamalg
   REAL, INTENT(OUT) :: No3alg
   REAL, INTENT(OUT) :: Po4alg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     GROW   - ???
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     CVBPN  - ???
   !     ALNPR  - ???
   !     CVBPC  - ???
   !     PHFG   - ???
   !     DECFG  - ???
   !     NMINC  - minimum concentration of inorganic N species in mg N/L
   !     PO4    - ???
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NO3    - dissolved nitrate concentration in mg/l
   !     ALCO2  - ???
   !     TAMALG - ???
   !     NO3ALG - ???
   !     PO4ALG - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: alno3, altam, grown, no3lim, no3s, tamlim, tams

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate po4 balance subsequent to algal uptake or release;
   !     .031 is the conversion from umoles p per liter to mg of p per
   !     liter
   Po4 = Po4 - 0.031 * Grow
   Po4alg = -0.031 * Grow

   Tamalg = 0.0
   IF (Nsfg/=0) THEN
      !       calculate tam balance subsequent to algal uptake or release
      !       express calculated growth rate in terms of equivalent
      !       nitrogen; grown is expressed as umoles nitrogen per interval
      grown = Grow * Cvbpn

      IF (Grow < 0.0) THEN
         !         algal respiration exceeds growth; nitrogen released by
         !         respiration is released in the form of tam; no uptake or
         !         release of no3 occurs
         altam = grown
         alno3 = 0.0
      ELSE
         !         calculate amount of n uptake which is no3 and amount which
         !         is tam
         alno3 = Alnpr * grown
         altam = grown - alno3
         !         check that computed uptake of no3 does not consume more
         !         than 99 percent of available free no3; if it does, satisfy
         !         excess demand with free tam; no3lim is expressed as umoles
         !         n per liter per interval
         no3lim = 70.72 * No3

         IF (alno3 > no3lim) THEN
            altam = altam + alno3 - no3lim
            alno3 = no3lim
         ELSE
            !           check that calculated uptake of tam does not consume
            !           more than 99 percent of available free tam; if it does,
            !           satisfy excess demand with free no3; tamlim is expressed
            !           as umoles n per liter per interval
            tamlim = 70.72 * Tam

            IF (altam > tamlim) THEN
               alno3 = alno3 + altam - tamlim
               altam = tamlim
               !             calculated uptake of inorganic nitrogen is acceptable
            END IF
         END IF
      END IF

      !       calculate net uptake or release of tam by algae; .014 is
      !       the conversion from umoles of n per liter per interval to
      !       mg n per liter per interval
      tams = Tam
      Tamalg = -0.014 * altam
      Tam = Tam - 0.014 * altam
      IF (Tam < Nminc) Tamalg = -tams
      IF (Tam < Nminc) Tam = 0.0
   ELSE
      !       all inorganic n is in the form of no3
      alno3 = Grow * Cvbpn
   END IF

   !     calculate no3 balance subsequent to algal uptake or release;
   !     eliminate insignificant values of no3
   no3s = No3
   No3alg = -0.014 * alno3
   No3 = No3 - 0.014 * alno3
   IF (No3 < Nminc) No3alg = -no3s

   IF (No3 < Nminc) No3 = 0.0

   IF (Phfg/=0 .AND. Decfg == 0) THEN
      !       calculate amount of algal uptake of co2; alco2 is expressed
      !       as mg co2-c/liter
      Alco2 = Grow * Cvbpc * 0.012
   ELSE
      Alco2 = 0.0
   END IF

END SUBROUTINE nutrup


SUBROUTINE orgbal(Dthorn, Dthorp, Dthorc, Dthbod, Orn, Orp, Orc, Bod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform materials balance for transformation from living to
   !     dead organic material

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Dthorn
   REAL, INTENT(IN) :: Dthorp
   REAL, INTENT(IN) :: Dthorc
   REAL, INTENT(IN) :: Dthbod
   REAL, INTENT(INOUT) :: Orn
   REAL, INTENT(INOUT) :: Orp
   REAL, INTENT(INOUT) :: Orc
   REAL, INTENT(INOUT) :: Bod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DTHORN - ???
   !     DTHORP - ???
   !     DTHORC - ???
   !     DTHBOD - ???
   !     ORN    - ???
   !     ORP    - ???
   !     ORC    - ???
   !     BOD    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate dead refractory organic nitrogen balance
   !     subsequent to plankton death; plankton death may be
   !     either algal death, zooplankton death, or phytoplankton
   !     filtered by zooplankton but not assimilated
   Orn = Orn + Dthorn

   !     calculate dead refractory organic phosphorus balance
   !     subsequent to plankton death
   Orp = Orp + Dthorp

   !     calculate dead refractory organic carbon balance
   !     subsequent to plankton death
   Orc = Orc + Dthorc

   !     calculate bod balance subsequent to plankton death
   Bod = Bod + Dthbod

END SUBROUTINE orgbal


SUBROUTINE phydth(Nsfg, No3, Tam, Po4, Paldh, Naldh, Phycla, Claldh, Aldl, Aldh, Dox, Anaer, &
      & Oxald, Stc, Dthphy)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate phytoplankton death

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tam
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: Paldh
   REAL, INTENT(IN) :: Naldh
   REAL, INTENT(IN) :: Phycla
   REAL, INTENT(IN) :: Claldh
   REAL, INTENT(IN) :: Aldl
   REAL, INTENT(IN) :: Aldh
   REAL, INTENT(IN) :: Dox
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN) :: Oxald
   REAL, INTENT(IN) :: Stc
   REAL, INTENT(OUT) :: Dthphy

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     PO4    - ???
   !     PALDH  - ???
   !     NALDH  - ???
   !     PHYCLA - ???
   !     CLALDH - ???
   !     ALDL   - ???
   !     ALDH   - ???
   !     DOX    - dissolved oxygen concentration in mg/l
   !     ANAER  - ???
   !     OXALD  - ???
   !     STC    - ???
   !     DTHPHY - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: ald, nit

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine whether to use high or low unit death rate; all unit
   !     death rates are expressed in units of per interval
   !     determine available inorganic nitrogen pool for test of nutrient
   !     scarcity
   IF (Nsfg == 1) THEN
      nit = No3 + Tam
   ELSE IF (Nsfg == 2) THEN
      nit = Tam
   ELSE
      nit = No3
   END IF

   IF (Po4 <= Paldh .OR. nit <= Naldh) THEN
      !       augment unit death rate to account for nutrient scarcity
      ald = Aldh
      !       unit death rate is not incremented by nutrient scarcity
      !       check for phytoplankton overcrowding

   ELSE IF (Phycla < Claldh) THEN
      !         unit death rate is not incremented by phytoplankton
      !         overcrowding
      ald = Aldl
   ELSE
      !         augment unit death rate to account for overcrowding
      ald = Aldh

   END IF

   !     augment unit death rate if conditions are anaerobic

   IF (Dox < Anaer) ald = ald + Oxald

   !     use unit death rate to compute death rate; aldth is expressed
   !     as umoles of phosphorus per liter per interval
   Dthphy = ald * Stc

END SUBROUTINE phydth


SUBROUTINE phyrx(Phylit, Tw, Talgrl, Talgrh, Talgrm, Malgr, Cmmp, Cmmnp, Tamfg, Amrfg, Nsfg, Cmmn, &
      & Cmmlt, Delt60, Cflit, Alr20, Cvbpn, Phfg, Decfg, Cvbpc, Paldh, Naldh, Claldh, &
      & Aldl, Aldh, Anaer, Oxald, Alnpr, Cvbo, Refr, Cvnrbo, Cvpb, Cvbcl, Co2, Nmingr, &
      & Pmingr, Cmingr, Lmingr, Nminc, Phfxfg, Phmxfx, Phfxad, Po4, No3, Tam, Dox, Orn, &
      & Orp, Orc, Bod, Phyto, Limphy, Pyco2, Phycla, Dophy, Bodphy, Tamphy, No3phy, &
      & Po4phy, Phdth, Phgro, Phyorn, Phyorp, Phyorc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of phytoplankton, as standing crop, in units
   !     of umoles P per liter

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Phylit
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Talgrl
   REAL, INTENT(IN) :: Talgrh
   REAL, INTENT(IN) :: Talgrm
   REAL, INTENT(IN) :: Malgr
   REAL, INTENT(IN) :: Cmmp
   REAL, INTENT(IN) :: Cmmnp
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: Amrfg
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cmmn
   REAL, INTENT(IN) :: Cmmlt
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Cflit
   REAL, INTENT(IN) :: Alr20
   REAL, INTENT(IN) :: Cvbpn
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   REAL, INTENT(IN) :: Cvbpc
   REAL, INTENT(IN) :: Paldh
   REAL, INTENT(IN) :: Naldh
   REAL, INTENT(IN) :: Claldh
   REAL, INTENT(IN) :: Aldl
   REAL, INTENT(IN) :: Aldh
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN) :: Oxald
   REAL, INTENT(IN) :: Alnpr
   REAL, INTENT(IN) :: Cvbo
   REAL, INTENT(IN) :: Refr
   REAL, INTENT(IN) :: Cvnrbo
   REAL, INTENT(IN) :: Cvpb
   REAL, INTENT(IN) :: Cvbcl
   REAL, INTENT(IN) :: Co2
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Cmingr
   REAL, INTENT(IN) :: Lmingr
   REAL, INTENT(IN) :: Nminc
   INTEGER, INTENT(IN) :: Phfxfg
   REAL, INTENT(IN) :: Phmxfx
   REAL, INTENT(IN) :: Phfxad
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Orn
   REAL, INTENT(INOUT) :: Orp
   REAL, INTENT(INOUT) :: Orc
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(INOUT) :: Phyto
   REAL, INTENT(OUT) :: Limphy
   REAL, INTENT(INOUT) :: Pyco2
   REAL, INTENT(INOUT) :: Phycla
   REAL, INTENT(INOUT) :: Dophy
   REAL, INTENT(OUT) :: Bodphy
   REAL, INTENT(OUT) :: Tamphy
   REAL, INTENT(OUT) :: No3phy
   REAL, INTENT(OUT) :: Po4phy
   REAL, INTENT(OUT) :: Phdth
   REAL, INTENT(OUT) :: Phgro
   REAL, INTENT(INOUT) :: Phyorn
   REAL, INTENT(INOUT) :: Phyorp
   REAL, INTENT(INOUT) :: Phyorc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PHYLIT - ???
   !     TW     - water temperature in degrees C
   !     TALGRL - ???
   !     TALGRH - ???
   !     TALGRM - ???
   !     MALGR  - ???
   !     CMMP   - ???
   !     CMMNP  - ???
   !     TAMFG  - ???
   !     AMRFG  - ???
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     CMMN   - ???
   !     CMMLT  - ???
   !     DELT60 - simulation time interval in hours
   !     CFLIT  - ???
   !     ALR20  - ???
   !     CVBPN  - ???
   !     PHFG   - ???
   !     DECFG  - ???
   !     CVBPC  - ???
   !     PALDH  - ???
   !     NALDH  - ???
   !     CLALDH - ???
   !     ALDL   - ???
   !     ALDH   - ???
   !     ANAER  - ???
   !     OXALD  - ???
   !     ALNPR  - ???
   !     CVBO   - ???
   !     REFR   - ???
   !     CVNRBO - ???
   !     CVPB   - ???
   !     CVBCL  - ???
   !     CO2    - ???
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     CMINGR - minimum CO2-carbon concentration for algal growth
   !     LMINGR - minimum light intensity for algal growth
   !     NMINC  - minimum concentration of inorganic N species in mg N/L
   !     PHFXFG - N Fixation simulation flag (0-No, 1-Yes)
   !     PHMXFX - conc of inorganic N above which fixation does not occur
   !     PHFXAD - adjustment factor for algal growth when N fixation active
   !     PO4    - ???
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     DOX    - dissolved oxygen concentration in mg/l
   !     ORN    - ???
   !     ORP    - ???
   !     ORC    - ???
   !     BOD    - ???
   !     PHYTO  - ???
   !     LIMPHY - ???
   !     PYCO2  - ???
   !     PHYCLA - ???
   !     DOPHY  - ???
   !     BODPHY - ???
   !     TAMPHY - ???
   !     NO3PHY - ???
   !     PO4PHY - ???
   !     PHDTH  - ???
   !     PHGRO  - ???
   !     PHYORN - ???
   !     PHYORP - ???
   !     PHYORC - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dthphy, gro, grophy, grtotn, phybd, res, stc
   INTEGER :: i0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL algro, grochk, nutrup, orgbal, phydth

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0

   !     convert phyto to units of umoles phosphorus (stc) and
   !     ug chlorophyll a/l (phycla) for internal calculations
   stc = Phyto / Cvpb
   Phycla = Phyto * Cvbcl

   !     compute unit growth and respiration rates for phytoplankton;
   !     determine growth limiting factor
   CALL algro(Phylit, Po4, No3, Tw, Talgrl, Talgrh, Talgrm, Malgr, Cmmp, Cmmnp, Tamfg, Amrfg, Tam, &
         & Nsfg, Cmmn, Cmmlt, Alr20, Cflit, Delt60, Nmingr, Pmingr, Lmingr, Phfxfg, Phmxfx, &
         & Phfxad, Limphy, gro, res)

   !     calculate net growth rate of phytoplankton; grophy is
   !     expressed as umol phosphorus per liter per interval
   grophy = (gro - res) * stc

   IF (grophy > 0.0) THEN
      !       adjust growth rate to account for limitations imposed by
      !       availability of required nutrients
      grtotn = grophy
      CALL grochk(Po4, No3, Tam, Phfg, Decfg, Co2, Cvbpc, Cvbpn, Nsfg, Nmingr, Pmingr, Cmingr, &
            & Phfxfg, grtotn, grophy)

   END IF

   !     calculate phytoplankton death
   CALL phydth(Nsfg, No3, Tam, Po4, Paldh, Naldh, Phycla, Claldh, Aldl, Aldh, Dox, Anaer, Oxald, &
         & stc, dthphy)

   !     determine the new phytoplankton population
   stc = stc + grophy

   !     adjust net growth rate, if necessary, so population does not
   !     fall below minimum level
   IF (stc < 0.0025) THEN
      grophy = grophy - (0.0025 - stc)
      stc = 0.0025
   END IF
   stc = stc - dthphy

   !     adjust death rate, if necessary, so that population does
   !     not drop below minimum level
   IF (stc < 0.0025) THEN
      dthphy = dthphy - (0.0025 - stc)
      stc = 0.0025
   END IF

   !     update do state variable to account for net effect of
   !     phytoplankton photosynthesis and respiration
   Dophy = (Cvpb * Cvbo * grophy)
   !     dox  = dox + (cvpb*cvbo*grophy)
   IF (Dox > -Dophy) THEN
      Dox = Dox + Dophy
   ELSE
      Dophy = -Dox
      Dox = 0.0
   END IF

   !     calculate amount of refractory organic constituents which
   !     result from phytoplankton death
   Phyorn = Refr * dthphy * Cvbpn * 0.014
   Phyorp = Refr * dthphy * 0.031
   Phyorc = Refr * dthphy * Cvbpc * 0.012

   !     calculate amount of nonrefractory organics (bod) which result
   !     from phytoplankton death
   phybd = Cvnrbo * Cvpb * dthphy
   Bodphy = phybd

   !     perform materials balance resulting from phytoplankton death
   CALL orgbal(Phyorn, Phyorp, Phyorc, phybd, Orn, Orp, Orc, Bod)

   !     perform materials balance resulting from uptake of nutrients
   !     by phytoplankton
   CALL nutrup(grophy, Nsfg, Cvbpn, Alnpr, Cvbpc, Phfg, Decfg, Nminc, Po4, Tam, No3, Pyco2, &
         & Tamphy, No3phy, Po4phy)
   Pyco2 = -Pyco2

   !     convert stc to units of mg biomass/l (phyto) and
   !     ug chlorophyll a/l (phycla)
   Phyto = stc * Cvpb
   Phgro = grophy * Cvpb
   Phdth = dthphy * Cvpb
   Phycla = Phyto * Cvbcl

END SUBROUTINE phyrx


SUBROUTINE plkacc(Frmrow, Torow)
   USE hspf_scratch_crhpl, ONLY: &
         balfg, &
         nexits, &
         numbal, &
         phyfg, &
         pkcf1, &
         pkcf10, &
         pkcf2, &
         pkcf3, &
         pkcf4, &
         pkcf5, &
         pkcf6, &
         pkcf7, &
         pkcf8, &
         pkcf9, &
         pkif, &
         tpkcf1, &
         tpkcf2, &
         tpkcf7, &
         tpkif, &
         zoofg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in subroutine group plank for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i3, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i3, i5/3, 5/

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (PHyfg == 1) THEN
      !       handle flux groups dealing with reach-wide variables
      PKif(1, Torow) = PKif(1, Torow) + PKif(1, Frmrow)
      PKcf1(1, Torow) = PKcf1(1, Torow) + PKcf1(1, Frmrow)

      CALL accvec(i5, PKcf5(1, Frmrow), PKcf5(1, Torow))

      !         handle flux groups dealing with individual exit gates
      IF (NExits > 1) CALL accvec(NExits, PKcf2(1, 1, Frmrow), PKcf2(1, 1, Torow))

      IF (ZOofg == 1) THEN
         !         handle flux groups dealing with reach-wide variables
         PKif(2, Torow) = PKif(2, Torow) + PKif(2, Frmrow)
         PKcf1(2, Torow) = PKcf1(2, Torow) + PKcf1(2, Frmrow)

         CALL accvec(i3, PKcf6(1, Frmrow), PKcf6(1, Torow))

         !           handle flux groups dealing with individual exit gates
         IF (NExits > 1) CALL accvec(NExits, PKcf2(1, 2, Frmrow), PKcf2(1, 2, Torow))
      END IF
   END IF

   IF (BAlfg >= 1) THEN
      !       handle flux groups dealing with reach-wide variables

      DO i = 1, NUmbal
         CALL accvec(i3, PKcf7(1, i, Frmrow), PKcf7(1, i, Torow))
      END DO

      CALL accvec(i3, TPkcf7(1, Frmrow), TPkcf7(1, Torow))
   END IF

   !     accumulate fluxes of orn, orp, orc, and summaries
   CALL accvec(i3, PKif(3, Frmrow), PKif(3, Torow))
   CALL accvec(i3, PKcf1(3, Frmrow), PKcf1(3, Torow))
   CALL accvec(i5, TPkif(1, Frmrow), TPkif(1, Torow))
   CALL accvec(i5, TPkcf1(1, Frmrow), TPkcf1(1, Torow))
   CALL accvec(i3, PKcf3(1, Frmrow), PKcf3(1, Torow))
   CALL accvec(i3, PKcf4(1, Frmrow), PKcf4(1, Torow))

   CALL accvec(i5, PKcf8(1, Frmrow), PKcf8(1, Torow))
   CALL accvec(i5, PKcf9(1, Frmrow), PKcf9(1, Torow))
   CALL accvec(i5, PKcf10(1, Frmrow), PKcf10(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 3, 5
         CALL accvec(NExits, PKcf2(1, i, Frmrow), PKcf2(1, i, Torow))
      END DO
      DO i = 1, 5
         CALL accvec(NExits, TPkcf2(1, i, Frmrow), TPkcf2(1, i, Torow))
      END DO

   END IF

END SUBROUTINE plkacc


SUBROUTINE plkprt(Lev, Printu, Facta, Factb, Fluxid, Unitfg, Binu)
   USE hspf_scratch_crhpl, ONLY: &
         balfg, &
         bflag, &
         datim, &
         nexits, &
         numbal, &
         pflag, &
         phyfg, &
         pkcf1, &
         pkcf10, &
         pkcf2, &
         pkcf3, &
         pkcf4, &
         pkcf5, &
         pkcf6, &
         pkcf7, &
         pkcf8, &
         pkcf9, &
         pkif, &
         pkst1, &
         pkst2, &
         pkst3, &
         pkst4, &
         pladfg, &
         rchno, &
         tpkcf1, &
         tpkcf2, &
         tpkcf7, &
         tpkif, &
         zomass, &
         zoo, &
         zoofg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, and print
   !     Out results
   !     Note: local arrays have same dimensions as corresponding arrays
   !       in osv, except for dropping of dimension lev, where applicable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   REAL, INTENT(IN) :: Facta
   REAL, INTENT(IN) :: Factb
   CHARACTER(4), INTENT(IN) :: Fluxid
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     FACTA  - ???
   !     FACTB  - ???
   !     FLUXID - ???
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(7), SAVE :: limit

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i3, i4, i5, ix, j, jlen, padfg
   REAL, DIMENSION(70 + NExits * 8 + NUmbal * 6) :: aprint
   CHARACTER(32), DIMENSION(4) :: ccflx, ccflx5
   CHARACTER(32), DIMENSION(2) :: ccflx6, ckst4
   CHARACTER(256), DIMENSION(70 + NExits * 8 + NUmbal * 6) :: chead
   CHARACTER(32), DIMENSION(3) :: ckst1, ckst2
   CHARACTER(32), DIMENSION(7) :: ckst3
   INTEGER, DIMENSION(70 + NExits * 8 + NUmbal * 6) :: clen
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   CHARACTER(4) :: limc
   REAL, DIMENSION(3) :: padtot, pcflx3, pcflx4, tcflx7
   REAL, DIMENSION(5) :: pcflx1, piflx, ptflx1, ptiflx
   REAL, DIMENSION(5, 5) :: pcflx2, ptflx2
   REAL, DIMENSION(4) :: pcflx5, pcflx8, pcflx9, pcfx10
   REAL, DIMENSION(2) :: pcflx6, tstat2
   REAL, DIMENSION(3, 4) :: pcflx7
   REAL :: pzoo, r0, r1, tcflx5, tcflx6, tcflx8, tcflx9, tcfx10

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA limit/"WAT ", "NON ", "TEM ", "LIT ", "NIT ", "PO4 ", "NONE"/

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   r1 = 1.0
   r0 = 0.0

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   ckst1(1) = "PHYTO"
   ckst1(2) = "PHYCLA"
   ckst1(3) = "LIMPHY"
   ckst2(1) = "BENAL"
   ckst2(2) = "BALCLA"
   ckst2(3) = "LIMBAL"
   ckst3(1) = "N-REFORG-"
   ckst3(2) = "P-REFORG-"
   ckst3(3) = "C-REFORG-"
   ckst3(4) = "N-TOTORG-"
   ckst3(5) = "P-TOTORG-"
   ckst3(6) = "C-TOTORG-"
   ckst3(7) = "POTBOD"
   ckst4(1) = "N-TOT-"
   ckst4(2) = "P-TOT-"
   ccflx5(1) = "PHYTO-SINK"
   ccflx5(2) = "PHYTO-ZOOPRED"
   ccflx5(3) = "PHYTO-DEATH"
   ccflx5(4) = "PHYTO-GROWTH"
   ccflx6(1) = "ZOO-GROWTH"
   ccflx6(2) = "ZOO-DEATH"
   ccflx(1) = "-SINK"
   ccflx(2) = "-PHYTODEATH"
   ccflx(3) = "-ZOODEATH"
   ccflx(4) = "-BENTHICDEATH"

   DO i = 1, 3
      padtot(i) = 0.0
   END DO

   padfg = 0
   DO i = 1, 3
      j = (i - 1) * 2 + 1
      IF ((PLadfg(j)/=0) .OR. (PLadfg(j + 1)/=0)) padfg = 1
   END DO

   !     convert variables to external units
   IF (PHyfg == 1) THEN
      !       phytoplankton inflow flux
      piflx(1) = PKif(1, Lev) * Facta

      !       phytoplankton computed fluxes
      pcflx1(1) = PKcf1(1, Lev) * Facta

      CALL trnvec(i4, PKcf5(1, Lev), Facta, Factb, pcflx5(1))
      tcflx5 = pcflx5(1) + pcflx5(2) + pcflx5(3) + pcflx5(4)

      IF (NExits > 1) CALL trnvec(NExits, PKcf2(1, 1, Lev), Facta, Factb, pcflx2(1, 1))

      IF (ZOofg == 1) THEN
         !         zooplankton concentration
         pzoo = ZOo / ZOmass

         !         zooplankton inflow flux
         piflx(2) = PKif(2, Lev) * Facta

         !         zooplankton computed fluxes
         pcflx1(2) = PKcf1(2, Lev) * Facta
         CALL trnvec(i2, PKcf6(1, Lev), Facta, Factb, pcflx6(1))
         tcflx6 = pcflx6(1) + pcflx6(2)

         IF (NExits > 1) CALL trnvec(NExits, PKcf2(1, 2, Lev), Facta, Factb, pcflx2(1, 2))
      END IF
   END IF
   IF (BAlfg >= 1) THEN
      !       benthic algae fluxes
      tstat2(1) = 0.0
      tstat2(2) = 0.0
      DO i = 1, NUmbal
         CALL trnvec(i3, PKcf7(1, i, Lev), r1, r0, pcflx7(1, i))
         tstat2(1) = tstat2(1) + PKst2(i, 1)
         tstat2(2) = tstat2(2) + PKst2(i, 2)
      END DO
      CALL trnvec(i3, TPkcf7(1, Lev), r1, r0, tcflx7(1))
   END IF

   !     fluxes for organics
   DO i = 3, 5
      !       inflow fluxes
      piflx(i) = PKif(i, Lev) * Facta

      !       computed fluxes for organics
      pcflx1(i) = PKcf1(i, Lev) * Facta
      IF (padfg == 1) THEN
         pcflx3(i - 2) = PKcf3(i - 2, Lev) * Facta
         pcflx4(i - 2) = PKcf4(i - 2, Lev) * Facta
         padtot(i - 2) = pcflx3(i - 2) + pcflx4(i - 2)
      END IF

      IF (NExits > 1) CALL trnvec(NExits, PKcf2(1, i, Lev), Facta, Factb, pcflx2(1, i))
   END DO

   !     summary fluxes
   CALL trnvec(i5, TPkif(1, Lev), Facta, Factb, ptiflx(1))
   CALL trnvec(i5, TPkcf1(1, Lev), Facta, Factb, ptflx1(1))
   IF (NExits > 1) THEN
      DO i = 1, 5
         CALL trnvec(NExits, TPkcf2(1, i, Lev), Facta, Factb, ptflx2(1, i))
      END DO
   END IF

   !     reaction fluxes
   CALL trnvec(i4, PKcf8(1, Lev), Facta, Factb, pcflx8(1))
   tcflx8 = pcflx8(1) + pcflx8(2) + pcflx8(3) + pcflx8(4)
   CALL trnvec(i4, PKcf9(1, Lev), Facta, Factb, pcflx9(1))
   tcflx9 = pcflx9(1) + pcflx9(2) + pcflx9(3) + pcflx9(4)
   CALL trnvec(i4, PKcf10(1, Lev), Facta, Factb, pcfx10(1))
   tcfx10 = pcfx10(1) + pcfx10(2) + pcfx10(3) + pcfx10(4)

   !     do printout on unit printu
   IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PLANK ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")

      IF (PHyfg == 1) THEN
         limc = limit(int(PKst1(3) + 0.01))
         IF (ZOofg == 1) THEN
            WRITE(Printu, 99003)
            99003 FORMAT("     PHYTOPLANKTON", 18X, "PHYTO    PHYCLA    LIMPHY", 7X, "ZOO")
            WRITE(Printu, 99004)
            99004 FORMAT(7X, "& ZOOPLANKTON", 17X, "MG/L      UG/L", 15X, "ORG/L")
            WRITE(Printu, 99005) PKst1(1), PKst1(2), limc, pzoo
         ELSE
            WRITE(Printu, 99006)
            99006 FORMAT("     PHYTOPLANKTON", 18X, "PHYTO    PHYCLA    LIMPHY")
            WRITE(Printu, 99007)
            99007 FORMAT(37X, "MG/L      UG/L")
            WRITE(Printu, 99005) PKst1(1), PKst1(2), limc
         END IF
      END IF

      IF (BAlfg >= 1) THEN
         WRITE(Printu, 99008)
         99008 FORMAT(/, "     BENTHIC ALGAE", 18X, "BENAL    BALCLA    LIMBAL")
         WRITE(Printu, 99009)
         99009 FORMAT(36X, "MG/M2     UG/M2")
         DO i = 1, NUmbal
            limc = limit(int(PKst2(i, 3) + 0.01))
            IF (NUmbal >= 2) THEN
               WRITE(Printu, 99010) i, (PKst2(i, j), j = 1, 2), limc
               99010 FORMAT(9X, "SPECIES", i3, 12X, 2(1PE10.3), 6X, a4)
            ELSE
               WRITE(Printu, 99005)(PKst2(i, j), j = 1, 2), limc
            END IF
         END DO
         IF (BAlfg > 1) THEN
            WRITE(Printu, 99011)(tstat2(j), j = 1, 2)
            99011 FORMAT(7X, "TOTAL", 19X, 2(1PE10.3))
         END IF
      END IF

      WRITE(Printu, 99012)
      99012 FORMAT(/, "     ORGANIC CONSTITUENTS", 13X, "ORN       ORP", 7X, &
            &"ORC      TORN      TORP      TORC    POTBOD")
      WRITE(Printu, 99013)
      99013 FORMAT(31X, 7(6X, "MG/L"))
      WRITE(Printu, 99014) PKst3

      WRITE(Printu, 99015)
      99015 FORMAT(/, "     OTHER TOTALS", 17X, "TOTAL N   TOTAL P")
      WRITE(Printu, 99016)
      99016 FORMAT(31X, 2(6X, "MG/L"))
      WRITE(Printu, 99014) PKst4

      !       fluxes

      !       inflows and outflows

      IF (NExits > 1) THEN
         IF (padfg == 0) THEN
            WRITE(Printu, 99017)
            99017 FORMAT(/, "   FLUXES", 27X, "TOTAL     TOTAL", "    INDIVIDUAL GATE OUTFLOWS")
            WRITE(Printu, 99018)(j, j = 1, NExits)

            IF (PHyfg == 1) THEN
               WRITE(Printu, 99019) Fluxid
               99019 FORMAT("     PHYTOPLANKTON (", a3, ")", 11X, "IPHYTO    ROPHYT", 15X, &
                     "OPHYT")
               WRITE(Printu, 99023) piflx(1), pcflx1(1), (pcflx2(j, 1), j = 1, NExits)

               IF (ZOofg == 1) THEN
                  WRITE(Printu, 99020) Fluxid
                  99020 FORMAT(/, "     ZOOPLANKTON (", a3, ")", 15X, "IZOO     ROZOO", 16X, &
                        "OZOO")
                  WRITE(Printu, 99023) piflx(2), pcflx1(2), (pcflx2(j, 2), j = 1, NExits)
               END IF
            END IF

            WRITE(Printu, 99021)
            WRITE(Printu, 99022) Fluxid
            99022 FORMAT(/, "     NITROGEN (", a3, ")", 18X, "IORN     ROORN", 16X, "OORN")
            WRITE(Printu, 99023) piflx(3), pcflx1(3), (pcflx2(j, 3), j = 1, NExits)

            WRITE(Printu, 99024) Fluxid
            99024 FORMAT(/, "     PHOSPHORUS (", a3, ")", 16X, "IORP     ROORP", 16X, "OORP")
            WRITE(Printu, 99023) piflx(4), pcflx1(4), (pcflx2(j, 4), j = 1, NExits)

            WRITE(Printu, 99025) Fluxid
            99025 FORMAT(/, "     CARBON (", a3, ")", 20X, "IORC     ROORC", 16X, "OORC")
            WRITE(Printu, 99023) piflx(5), pcflx1(5), (pcflx2(j, 5), j = 1, NExits)

         ELSE
            WRITE(Printu, 99026)
            99026 FORMAT(/, " ", "  FLUXES", 22X, "<---ATMOSPHERIC DEPOSITION--->", &
                  &"     OTHER     TOTAL    INDIVIDUAL GATE OUTFLOWS")
            WRITE(Printu, 99027)(j, j = 1, NExits)
            99027 FORMAT(" ", 37X, "DRY       WET     TOTAL    INFLOW   OUTFLOW", 5I10)

            IF (PHyfg == 1) THEN
               WRITE(Printu, 99028) Fluxid
               99028 FORMAT("     PHYTOPLANKTON (", a3, ")", 41X, "IPHYTO    ROPHYT", 15X, &
                     "OPHYT")
               WRITE(Printu, 99029) piflx(1), pcflx1(1), (pcflx2(j, 1), j = 1, NExits)

               IF (ZOofg == 1) THEN
                  WRITE(Printu, 99030) Fluxid
                  99030 FORMAT(/, "     ZOOPLANKTON (", a3, ")", 45X, "IZOO     ROZOO", 16X, &
                        "OZOO")
                  WRITE(Printu, 99029) piflx(2), pcflx1(2), (pcflx2(j, 2), j = 1, NExits)
               END IF
            END IF

            WRITE(Printu, 99021)
            WRITE(Printu, 99031) Fluxid
            99031 FORMAT(/, " ", "    NITROGEN (", a3, ")", 13X, "PLADDR(1)", &
                  &" PLADWT(1)   ATM DEP      IORN     ROORN", 16X, "OORN")
            WRITE(Printu, 99023) pcflx3(1), pcflx4(1), padtot(1), piflx(3), pcflx1(3), &
                  & (pcflx2(j, 3), j = 1, NExits)

            WRITE(Printu, 99032) Fluxid
            99032 FORMAT(/, "  ", "   PHOSPHORUS (", a3, ")", 11X, "PLADDR(2)", &
                  &" PLADWT(2)   ATM DEP      IORP     ROORP", 16X, "OORP")
            WRITE(Printu, 99023) pcflx3(2), pcflx4(2), padtot(2), piflx(4), pcflx1(4), &
                  & (pcflx2(j, 4), j = 1, NExits)

            WRITE(Printu, 99033) Fluxid
            99033 FORMAT(/, " ", "    CARBON (", a3, ")", 15X, "PLADDR(3)", &
                  &" PLADWT(3)   ATM DEP      IORC     ROORC", 16X, "OORC")
            WRITE(Printu, 99023) pcflx3(3), pcflx4(3), padtot(3), piflx(5), pcflx1(5), &
                  & (pcflx2(j, 5), j = 1, NExits)

         END IF
         !         single exit
      ELSE IF (padfg == 0) THEN
         WRITE(Printu, 99034)
         99034 FORMAT(/, "   FLUXES", 27X, "TOTAL     TOTAL")
         WRITE(Printu, 99018)

         IF (PHyfg == 1) THEN
            WRITE(Printu, 99035) Fluxid
            99035 FORMAT("     PHYTOPLANKTON (", a3, ")", 11X, "IPHYTO    ROPHYT")
            WRITE(Printu, 99023) piflx(1), pcflx1(1)

            IF (ZOofg == 1) THEN
               WRITE(Printu, 99036) Fluxid
               99036 FORMAT(/, "     ZOOPLANKTON (", a3, ")", 15X, "IZOO     ROZOO")
               WRITE(Printu, 99023) piflx(2), pcflx1(2)
            END IF
         END IF

         WRITE(Printu, 99021)
         WRITE(Printu, 99037) Fluxid
         99037 FORMAT(/, "     NITROGEN (", a3, ")", 18X, "IORN     ROORN")
         WRITE(Printu, 99023) piflx(3), pcflx1(3)

         WRITE(Printu, 99038) Fluxid
         99038 FORMAT(/, "     PHOSPHORUS (", a3, ")", 16X, "IORP     ROORP")
         WRITE(Printu, 99023) piflx(4), pcflx1(4)

         WRITE(Printu, 99039) Fluxid
         99039 FORMAT(/, "     CARBON (", a3, ")", 20X, "IORC     ROORC")
         WRITE(Printu, 99023) piflx(5), pcflx1(5)
      ELSE
         WRITE(Printu, 99040)
         99040 FORMAT(/, "   FLUXES", 22X, "<---ATMOSPHERIC DEPOSITION--->", &
               "     OTHER     TOTAL")
         WRITE(Printu, 99018)

         IF (PHyfg == 1) THEN
            WRITE(Printu, 99041) Fluxid
            99041 FORMAT("     PHYTOPLANKTON (", a3, ")", 41X, "IPHYTO    ROPHYT")
            WRITE(Printu, 99029) piflx(1), pcflx1(1)

            IF (ZOofg == 1) THEN
               WRITE(Printu, 99042) Fluxid
               99042 FORMAT(/, "     ZOOPLANKTON (", a3, ")", 45X, "IZOO     ROZOO")
               WRITE(Printu, 99029) piflx(2), pcflx1(2)
            END IF
         END IF

         WRITE(Printu, 99021)
         WRITE(Printu, 99043) Fluxid
         99043 FORMAT(/, "     NITROGEN (", a3, ")", 13X, "PLADDR(1)", &
               &" PLADWT(1)   ATM DEP      IORN     ROORN")
         WRITE(Printu, 99023) pcflx3(1), pcflx4(1), padtot(1), piflx(3), pcflx1(3)

         WRITE(Printu, 99044) Fluxid
         99044 FORMAT(/, "     PHOSPHORUS (", a3, ")", 11X, "PLADDR(2)", &
               &" PLADWT(2)   ATM DEP      IORP     ROORP")
         WRITE(Printu, 99023) pcflx3(2), pcflx4(2), padtot(2), piflx(4), pcflx1(4)

         WRITE(Printu, 99045) Fluxid
         99045 FORMAT(/, "     CARBON (", a3, ")", 15X, "PLADDR(3)", &
               &" PLADWT(3)   ATM DEP      IORC     ROORC")
         WRITE(Printu, 99023) pcflx3(3), pcflx4(3), padtot(3), piflx(5), pcflx1(5)
      END IF

      !       reaction fluxes

      WRITE(Printu, 99046)
      99046 FORMAT(/, "     OTHER GAINS/LOSSES (POS. INDICATES GAIN)")
      IF (PHyfg == 1) THEN
         WRITE(Printu, 99047) Fluxid
         99047 FORMAT(/, "     PHYTOPLANKTON (", a3, ")", 12X, "TOTAL        SINK", &
               &"   ZOO GRAZE       DEATH      GROWTH")
         WRITE(Printu, 99048) tcflx5, pcflx5
         IF (ZOofg == 1) THEN
            WRITE(Printu, 99049) Fluxid
            99049 FORMAT(/, "     ZOOPLANKTON (", a3, ")", 14X, "TOTAL      GROWTH", &
                  "       DEATH")
            WRITE(Printu, 99048) tcflx6, pcflx6
         END IF
      END IF

      IF (BAlfg >= 1) THEN
         WRITE(Printu, 99050)
         99050 FORMAT(/, "     BENTHIC ALGAE (MG/M2)", 10X, "TOTAL      GROWTH", "       DEATH")
         DO i = 1, NUmbal
            IF (NUmbal >= 2) THEN
               WRITE(Printu, 99051) i, pcflx7(3, i), pcflx7(1, i), pcflx7(2, i)
               99051 FORMAT(9X, "SPECIES", i3, 12X, 3(1PE10.3, 2X))
            ELSE
               WRITE(Printu, 99048) pcflx7(3, i), pcflx7(1, i), pcflx7(2, i)
            END IF
         END DO
         IF (NUmbal > 1) THEN
            WRITE(Printu, 99052) tcflx7(3), tcflx7(1), tcflx7(2)
            99052 FORMAT(7X, "TOTAL", 19X, 3(1PE10.3, 2X))
         END IF
      END IF

      WRITE(Printu, 99021)
      WRITE(Printu, 99053) Fluxid
      99053 FORMAT(/, "     NITROGEN (", a3, ")", 17X, "TOTAL", &
            &"        SINK PHYTO DEATH   ZOO DEATH BENAL DEATH")
      WRITE(Printu, 99048) tcflx8, pcflx8
      WRITE(Printu, 99054) Fluxid
      99054 FORMAT(/, "     PHOSPHORUS (", a3, ")", 15X, "TOTAL", &
            &"        SINK PHYTO DEATH   ZOO DEATH BENAL DEATH")
      WRITE(Printu, 99048) tcflx9, pcflx9
      WRITE(Printu, 99055) Fluxid
      99055 FORMAT(/, "     CARBON (", a3, ")", 19X, "TOTAL        SINK", &
            &" PHYTO DEATH   ZOO DEATH BENAL DEATH")
      WRITE(Printu, 99048) tcfx10, pcfx10

      !       summary fluxes

      IF (NExits > 1) THEN
         WRITE(Printu, 99056)
         99056 FORMAT(/, "    SUMMARY FLUXES", 28X, "TOTAL     TOTAL", &
               "    INDIVIDUAL GATE OUTFLOWS")
         WRITE(Printu, 99057)(j, j = 1, NExits)
         WRITE(Printu, 99058) Fluxid
         99058 FORMAT(/, "     TOTAL ORGANIC NITROGEN (", a3, ")", 13X, "ITORN", &
               & "    ROTORN     OTORN")
         WRITE(Printu, 99059) ptiflx(1), ptflx1(1), (ptflx2(j, 1), j = 1, NExits)

         WRITE(Printu, 99060) Fluxid
         99060 FORMAT(/, "     TOTAL ORGANIC PHOSPHORUS (", a3, ")", 11X, "ITORP", &
               &"    ROTORP     OTORP")
         WRITE(Printu, 99059) ptiflx(2), ptflx1(2), (ptflx2(j, 2), j = 1, NExits)

         WRITE(Printu, 99061) Fluxid
         99061 FORMAT(/, "     TOTAL ORGANIC CARBON (", a3, ")", 15X, "ITORC", &
               "    ROTORC     OTORC")
         WRITE(Printu, 99059) ptiflx(3), ptflx1(3), (ptflx2(j, 1), j = 1, NExits)

         WRITE(Printu, 99062) Fluxid
         99062 FORMAT(/, "     TOTAL NITROGEN (", a3, ")", 21X, "ITOTN", "    ROTOTN     OTOTN")
         WRITE(Printu, 99059) ptiflx(4), ptflx1(4), (ptflx2(j, 4), j = 1, NExits)

         WRITE(Printu, 99063) Fluxid
         99063 FORMAT(/, "     TOTAL PHOSPHORUS (", a3, ")", 19X, "ITOTP", &
               "    ROTOTP     OTOTP")
         WRITE(Printu, 99059) ptiflx(5), ptflx1(5), (ptflx2(j, 5), j = 1, NExits)
      ELSE
         WRITE(Printu, 99064)
         99064 FORMAT(/, "    SUMMARY FLUXES", 28X, "TOTAL     TOTAL")
         WRITE(Printu, 99057)
         WRITE(Printu, 99065) Fluxid
         99065 FORMAT(/, "     TOTAL ORGANIC NITROGEN (", a3, ")", 13X, "ITORN", "    ROTORN")
         WRITE(Printu, 99059) ptiflx(1), ptflx1(1)

         WRITE(Printu, 99066) Fluxid
         99066 FORMAT(/, "     TOTAL ORGANIC PHOSPHORUS (", a3, ")", 11X, "ITORP", "    ROTORP")
         WRITE(Printu, 99059) ptiflx(2), ptflx1(2)

         WRITE(Printu, 99067) Fluxid
         99067 FORMAT(/, "     TOTAL ORGANIC CARBON (", a3, ")", 15X, "ITORC", "    ROTORC")
         WRITE(Printu, 99059) ptiflx(3), ptflx1(3)

         WRITE(Printu, 99068) Fluxid
         99068 FORMAT(/, "     TOTAL NITROGEN (", a3, ")", 21X, "ITOTN", "    ROTOTN")
         WRITE(Printu, 99059) ptiflx(4), ptflx1(4)

         WRITE(Printu, 99069) Fluxid
         99069 FORMAT(/, "     TOTAL PHOSPHORUS (", a3, ")", 19X, "ITOTP", "    ROTOTP")
         WRITE(Printu, 99059) ptiflx(5), ptflx1(5)
      END IF
   END IF

   IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
      IF (PHyfg == 1) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = PKst1(i)
            chead(acnt) = ckst1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         IF (ZOofg == 1) THEN
            acnt = acnt + 1
            aprint(acnt) = pzoo
            chead(acnt) = "ZOO"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF

      IF (BAlfg >= 1) THEN
         DO i = 1, NUmbal
            CALL intchr(i, i2, i1, jlen, cstr)
            DO j = 1, 3
               acnt = acnt + 1
               aprint(acnt) = PKst2(i, j)
               chead(acnt) = ckst2(j)
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END DO
         IF (BAlfg > 1) THEN
            DO i = 1, 2
               acnt = acnt + 1
               aprint(acnt) = tstat2(i)
               chead(acnt) = ckst2(i)
               chead(acnt) = trim(ckst2(i)) // "-TOT"
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      DO i = 1, 7
         acnt = acnt + 1
         aprint(acnt) = PKst3(i)
         chead(acnt) = ckst3(i)
         IF (i < 7) chead(acnt) = trim(chead(acnt)) // "CONC"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 2
         acnt = acnt + 1
         aprint(acnt) = PKst4(i)
         chead(acnt) = ckst4(i)
         chead(acnt) = trim(chead(acnt)) // "CONC"
         clen(acnt) = len_trim(chead(acnt))
      END DO

      !       fluxes

      !       inflows and outflows

      IF (PHyfg == 1) THEN
         acnt = acnt + 1
         aprint(acnt) = piflx(1)
         chead(acnt) = "PHYTO-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(1)
         chead(acnt) = "PHYTO-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 1)
               chead(acnt) = "PHYTO-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         IF (ZOofg == 1) THEN
            acnt = acnt + 1
            aprint(acnt) = piflx(2)
            chead(acnt) = "ZOO-IN"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx1(2)
            chead(acnt) = "ZOO-OUT"
            clen(acnt) = len_trim(chead(acnt))
            IF (NExits > 1) THEN
               DO i = 1, NExits
                  CALL intchr(i, i2, i1, jlen, cstr)
                  acnt = acnt + 1
                  aprint(acnt) = pcflx2(i, 2)
                  chead(acnt) = "ZOO-OUT-EXIT"
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END IF
         END IF
      END IF

      IF (padfg == 0) THEN
         acnt = acnt + 1
         aprint(acnt) = piflx(3)
         chead(acnt) = "N-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(3)
         chead(acnt) = "N-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 3)
               chead(acnt) = "N-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

         acnt = acnt + 1
         aprint(acnt) = piflx(4)
         chead(acnt) = "P-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(4)
         chead(acnt) = "P-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 4)
               chead(acnt) = "P-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

         acnt = acnt + 1
         aprint(acnt) = piflx(5)
         chead(acnt) = "C-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(5)
         chead(acnt) = "C-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 5)
               chead(acnt) = "C-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

      ELSE
         acnt = acnt + 1
         aprint(acnt) = pcflx3(1)
         chead(acnt) = "N-ATMDEPDRY"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx4(1)
         chead(acnt) = "N-ATMDEPWET"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = padtot(1)
         chead(acnt) = "N-ATMDEPTOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = piflx(3)
         chead(acnt) = "N-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(3)
         chead(acnt) = "N-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 3)
               chead(acnt) = "N-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

         acnt = acnt + 1
         aprint(acnt) = pcflx3(2)
         chead(acnt) = "P-ATMDEPDRY"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx4(2)
         chead(acnt) = "P-ATMDEPWET"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = padtot(2)
         chead(acnt) = "P-ATMDEPTOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = piflx(4)
         chead(acnt) = "P-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(4)
         chead(acnt) = "P-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 4)
               chead(acnt) = "P-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

         acnt = acnt + 1
         aprint(acnt) = pcflx3(3)
         chead(acnt) = "C-ATMDEPDRY"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx4(3)
         chead(acnt) = "C-ATMDEPWET"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = padtot(3)
         chead(acnt) = "C-ATMDEPTOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = piflx(5)
         chead(acnt) = "C-REFORG-IN"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(5)
         chead(acnt) = "C-REFORG-OUT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 5)
               chead(acnt) = "C-REFORG-OUT-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF

      END IF

      !       reaction fluxes

      IF (PHyfg == 1) THEN
         acnt = acnt + 1
         aprint(acnt) = tcflx5
         chead(acnt) = "PHYTO-TOTPROCFLUX"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 4
            acnt = acnt + 1
            aprint(acnt) = pcflx5(i)
            chead(acnt) = ccflx5(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         IF (ZOofg == 1) THEN
            acnt = acnt + 1
            aprint(acnt) = tcflx6
            chead(acnt) = "ZOO-TOTPROCFLUX"
            clen(acnt) = len_trim(chead(acnt))
            DO i = 1, 2
               acnt = acnt + 1
               aprint(acnt) = pcflx6(i)
               chead(acnt) = ccflx6(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      IF (BAlfg >= 1) THEN
         DO i = 1, NUmbal
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx7(3, i)
            chead(acnt) = "BENAL-"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx7(1, i)
            chead(acnt) = "BENTHICGROWTH-"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx7(2, i)
            chead(acnt) = "BENTHICDEATH-"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
         IF (NUmbal > 1) THEN
            acnt = acnt + 1
            aprint(acnt) = tcflx7(3)
            chead(acnt) = "BENAL-TOT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = tcflx7(1)
            chead(acnt) = "BENTHICGROWTH-TOT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = tcflx7(2)
            chead(acnt) = "BENTHICDEATH-TOT"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF

      acnt = acnt + 1
      aprint(acnt) = tcflx8
      chead(acnt) = "N-REFORG-TOTPROCFLUX"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pcflx8(i)
         chead(acnt) = "N-REFORG" // ccflx(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = tcflx9
      chead(acnt) = "P-REFORG-TOTPROCFLUX"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pcflx9(i)
         chead(acnt) = "P-REFORG" // ccflx(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = tcfx10
      chead(acnt) = "C-REFORG-TOTPROCFLUX"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pcfx10(i)
         chead(acnt) = "C-REFORG" // ccflx(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO

      !       summary fluxes

      acnt = acnt + 1
      aprint(acnt) = ptiflx(1)
      chead(acnt) = "N-TOTORG-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ptflx1(1)
      chead(acnt) = "N-TOTORG-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = ptflx2(i, 1)
            chead(acnt) = "N-TOTORG-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

      acnt = acnt + 1
      aprint(acnt) = ptiflx(2)
      chead(acnt) = "P-TOTORG-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ptflx1(2)
      chead(acnt) = "P-TOTORG-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = ptflx2(i, 2)
            chead(acnt) = "P-TOTORG-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = ptiflx(3)
      chead(acnt) = "C-TOTORG-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ptflx1(3)
      chead(acnt) = "C-TOTORG-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = ptflx2(i, 3)
            chead(acnt) = "C-TOTORG-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = ptiflx(4)
      chead(acnt) = "N-TOT-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ptflx1(4)
      chead(acnt) = "N-TOT-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = ptflx2(i, 4)
            chead(acnt) = "N-TOT-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = ptiflx(5)
      chead(acnt) = "P-TOT-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ptflx1(5)
      chead(acnt) = "P-TOT-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = ptflx2(i, 5)
            chead(acnt) = "P-TOT-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

   END IF

   IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(9) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'PLANK   ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "PLANK   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(9) = -BFlag(9)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'PLANK   ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "PLANK   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99005 FORMAT(31X, 2(1PE10.3), 6X, a4, 1PE10.3)
   99014 FORMAT(31X, 7(1PE10.3))
   99018 FORMAT(35X, "INFLOW   OUTFLOW", 5I10)
   99021 FORMAT(/, "    DEAD REFRACTORY ORGANICS")
   99023 FORMAT(31X, 7(1PE10.3))
   99029 FORMAT(61X, 10(1PE10.3))
   99048 FORMAT(31X, 5(1PE10.3, 2X))
   99057 FORMAT(45X, "INFLOW   OUTFLOW", 5I10)
   99059 FORMAT(41X, 7(1PE10.3))

END SUBROUTINE plkprt


SUBROUTINE plkrb
   USE hspf_scratch_crhpl, ONLY: &
         ivl1, &
         nexits, &
         numbal, &
         pkc10x, &
         pkcf1, &
         pkcf10, &
         pkcf1x, &
         pkcf2, &
         pkcf2x, &
         pkcf3, &
         pkcf4, &
         pkcf5, &
         pkcf5x, &
         pkcf6, &
         pkcf6x, &
         pkcf7, &
         pkcf7x, &
         pkcf8, &
         pkcf8x, &
         pkcf9, &
         pkcf9x, &
         pkif, &
         pladdx, &
         pladep, &
         pladpx, &
         pladwx, &
         rcpkfp, &
         rctpkx, &
         tpkc1x, &
         tpkc2x, &
         tpkc7x, &
         tpkcf1, &
         tpkcf2, &
         tpkcf7, &
         tpkif
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group plank

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 5
      IF (RCpkfp(i) >= 1) PAd(RCpkfp(i) + IVl1) = PKif(i, 1)
      IF (RCtpkx(i) >= 1) PAd(RCtpkx(i) + IVl1) = TPkif(i, 1)
      IF (PKcf1x(i) >= 1) PAd(PKcf1x(i) + IVl1) = PKcf1(i, 1)
      IF (TPkc1x(i) >= 1) PAd(TPkc1x(i) + IVl1) = TPkcf1(i, 1)
      IF (PKcf5x(i) >= 1) PAd(PKcf5x(i) + IVl1) = PKcf5(i, 1)
      IF (PKcf8x(i) >= 1) PAd(PKcf8x(i) + IVl1) = PKcf8(i, 1)
      IF (PKcf9x(i) >= 1) PAd(PKcf9x(i) + IVl1) = PKcf9(i, 1)
      IF (PKc10x(i) >= 1) PAd(PKc10x(i) + IVl1) = PKcf10(i, 1)
   END DO

   DO i = 1, 10
   END DO

   IF (NExits > 1) THEN
      DO j = 1, 5
         DO i = 1, NExits
            IF (PKcf2x(i, j) >= 1) PAd(PKcf2x(i, j) + IVl1) = PKcf2(i, j, 1)
            IF (TPkc2x(i, j) >= 1) PAd(TPkc2x(i, j) + IVl1) = TPkcf2(i, j, 1)
         END DO
      END DO
   END IF

   DO i = 1, 3
      IF (PLaddx(i) >= 1) PAd(PLaddx(i) + IVl1) = PKcf3(i, 1)

      IF (PLadwx(i) >= 1) PAd(PLadwx(i) + IVl1) = PKcf4(i, 1)

      IF (PLadpx(i) >= 1) PAd(PLadpx(i) + IVl1) = PLadep(i)

      IF (PKcf6x(i) >= 1) PAd(PKcf6x(i) + IVl1) = PKcf6(i, 1)

      DO j = 1, NUmbal
         IF (PKcf7x(i, j) >= 1) PAd(PKcf7x(i, j) + IVl1) = PKcf7(i, j, 1)
      END DO

      IF (TPkc7x(i) >= 1) PAd(TPkc7x(i) + IVl1) = TPkcf7(i, 1)
   END DO

END SUBROUTINE plkrb


SUBROUTINE plkrp
   USE hspf_scratch_crhpl, ONLY: &
         baclfp, &
         bafp, &
         balcla, &
         benal, &
         ivl1, &
         numbal, &
         phycla, &
         phyto, &
         pkst3, &
         pkst3x, &
         pkst4, &
         pkst4x, &
         pyclfp, &
         pyfp, &
         tbalfp, &
         tbenal, &
         zfp, &
         zoo
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group plank

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 7
      IF (PKst3x(i) >= 1) PAd(PKst3x(i) + IVl1) = PKst3(i)
   END DO

   DO i = 1, 2
      IF (PKst4x(i) >= 1) PAd(PKst4x(i) + IVl1) = PKst4(i)
   END DO

   IF (PYfp >= 1) PAd(PYfp + IVl1) = PHyto

   IF (PYclfp >= 1) PAd(PYclfp + IVl1) = PHycla

   DO i = 1, NUmbal
      IF (BAfp(i) >= 1) PAd(BAfp(i) + IVl1) = BEnal(i)

      IF (BAclfp(i) >= 1) PAd(BAclfp(i) + IVl1) = BAlcla(i)
   END DO

   DO i = 1, 2
      IF (TBalfp(i) >= 1) PAd(TBalfp(i) + IVl1) = TBenal(i)
   END DO

   IF (ZFp >= 1) PAd(ZFp + IVl1) = ZOo

END SUBROUTINE plkrp


SUBROUTINE plkrst(Lev)
   USE hspf_scratch_crhpl, ONLY: &
         balfg, &
         nexits, &
         numbal, &
         phyfg, &
         pkcf1, &
         pkcf10, &
         pkcf2, &
         pkcf3, &
         pkcf4, &
         pkcf5, &
         pkcf6, &
         pkcf7, &
         pkcf8, &
         pkcf9, &
         pkif, &
         tpkcf1, &
         tpkcf2, &
         tpkcf7, &
         tpkif, &
         zoofg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for subroutine group plank

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLANK2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i3, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i3, i5/3, 5/

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (PHyfg == 1) THEN
      !       handle flux groups dealing with reach-wide variables
      PKif(1, Lev) = 0.0
      PKcf1(1, Lev) = 0.0
      CALL setvec(i5, 0.0, PKcf5(1, Lev))

      !         handle flux groups dealing with individual exit gates
      IF (NExits > 1) CALL setvec(NExits, 0.0, PKcf2(1, 1, Lev))

      IF (ZOofg == 1) THEN
         !         handle flux groups dealing with reach-wide variables
         PKif(2, Lev) = 0.0
         PKcf1(2, Lev) = 0.0
         CALL setvec(i3, 0.0, PKcf6(1, Lev))

         !           handle flux groups dealing with individual exit gates
         IF (NExits > 1) CALL setvec(NExits, 0.0, PKcf2(1, 2, Lev))
      END IF
   END IF

   IF (BAlfg >= 1) THEN
      !       handle flux groups dealing with reach-wide variables
      DO i = 1, NUmbal
         CALL setvec(i3, 0.0, PKcf7(1, i, Lev))
      END DO
      CALL setvec(i3, 0.0, TPkcf7(1, Lev))
   END IF

   !     handle fluxes of orp, orn, and orc
   CALL setvec(i3, 0.0, PKif(3, Lev))
   CALL setvec(i3, 0.0, PKcf1(3, Lev))
   CALL setvec(i5, 0.0, TPkif(1, Lev))
   CALL setvec(i5, 0.0, TPkcf1(1, Lev))
   CALL setvec(i3, 0.0, PKcf3(1, Lev))
   CALL setvec(i3, 0.0, PKcf4(1, Lev))
   CALL setvec(i5, 0.0, PKcf8(1, Lev))
   CALL setvec(i5, 0.0, PKcf9(1, Lev))
   CALL setvec(i5, 0.0, PKcf10(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 3, 5
         CALL setvec(NExits, 0.0, PKcf2(1, i, Lev))
      END DO
      DO i = 1, 5
         CALL setvec(NExits, 0.0, TPkcf2(1, i, Lev))
      END DO
   END IF

END SUBROUTINE plkrst


SUBROUTINE zorx(Zfil20, Tczfil, Tw, Phyto, Mzoeat, Zexdel, Cvpb, Zres20, Tczres, Anaer, Zomass, &
      & Tamfg, Refr, Zfood, Zd, Oxzd, Cvbn, Cvbp, Cvbc, Cvnrbo, Cvbo, Dox, Bod, Zoo, Orn, &
      & Orp, Orc, Tam, No3, Po4, Zeat, Zco2, Dozoo, Zbod, Znit, Zpo4, Zogr, Zdth, Zorn, &
      & Zorp, Zorc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate zooplankton population balance

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Zfil20
   REAL, INTENT(IN) :: Tczfil
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Phyto
   REAL, INTENT(IN) :: Mzoeat
   REAL, INTENT(IN) :: Zexdel
   REAL, INTENT(IN) :: Cvpb
   REAL, INTENT(IN) :: Zres20
   REAL, INTENT(IN) :: Tczres
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN) :: Zomass
   INTEGER, INTENT(IN) :: Tamfg
   REAL, INTENT(IN) :: Refr
   INTEGER, INTENT(IN) :: Zfood
   REAL, INTENT(IN) :: Zd
   REAL, INTENT(IN) :: Oxzd
   REAL, INTENT(IN) :: Cvbn
   REAL, INTENT(IN) :: Cvbp
   REAL, INTENT(IN) :: Cvbc
   REAL, INTENT(IN) :: Cvnrbo
   REAL, INTENT(IN) :: Cvbo
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(INOUT) :: Zoo
   REAL, INTENT(INOUT) :: Orn
   REAL, INTENT(INOUT) :: Orp
   REAL, INTENT(INOUT) :: Orc
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: Zeat
   REAL, INTENT(OUT) :: Zco2
   REAL, INTENT(INOUT) :: Dozoo
   REAL, INTENT(INOUT) :: Zbod
   REAL, INTENT(INOUT) :: Znit
   REAL, INTENT(INOUT) :: Zpo4
   REAL, INTENT(INOUT) :: Zogr
   REAL, INTENT(INOUT) :: Zdth
   REAL, INTENT(INOUT) :: Zorn
   REAL, INTENT(INOUT) :: Zorp
   REAL, INTENT(INOUT) :: Zorc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ZFIL20 - ???
   !     TCZFIL - ???
   !     TW     - water temperature in degrees C
   !     PHYTO  - ???
   !     MZOEAT - ???
   !     ZEXDEL - ???
   !     CVPB   - ???
   !     ZRES20 - ???
   !     TCZRES - ???
   !     ANAER  - ???
   !     ZOMASS - ???
   !     TAMFG  - ???
   !     REFR   - ???
   !     NONREF - ???
   !     ZFOOD  - ???
   !     ZD     - ???
   !     OXZD   - ???
   !     CVBN   - ???
   !     CVBP   - ???
   !     CVBC   - ???
   !     CVNRBO - ???
   !     CVBO   - ???
   !     DOX    - dissolved oxygen concentration in mg/l
   !     BOD    - ???
   !     ZOO    - ???
   !     ORN    - ???
   !     ORP    - ???
   !     ORC    - ???
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NO3    - dissolved nitrate concentration in mg/l
   !     PO4    - ???
   !     ZEAT   - ???
   !     ZCO2   - ???
   !     DOZOO  - ???
   !     ZBOD   - ???
   !     ZNIT   - ???
   !     ZPO4   - ???
   !     ZOGR   - ???
   !     ZDTH   - ???
   !     ZORN   - ???
   !     ZORP   - ???
   !     ZORC   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1
   REAL :: lolim, zeff, zexdec, zexmas, zfil, zingex, znrfex, zoeat, zrefex, zres

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL decbal, orgbal

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   !     calculate zooplankton unit grazing rate expressed as liters
   !     of water filtered per mg zooplankton per interval
   zfil = Zfil20 * (Tczfil**(Tw - 20.0))

   !     calculate mass of phytoplankton biomass ingested per mg
   !     zooplankton per interval
   zoeat = zfil * Phyto

   !     check that calculated unit ingestion rate does not exceed
   !     maximum allowable unit ingestion rate (mzoeat); if it does,
   !     set unit ingestion rate equal to mzoeat

   IF (zoeat >= Mzoeat) THEN
      zoeat = Mzoeat
      !       nonrefractory portion of excretion is only partially
      !       decomposed; zexdec is the fraction of nonrefractory
      !       material which is decomposed
      zexdec = Zexdel
   ELSE
      !       calculated unit ingestion rate is acceptable
      !       all nonrefractory excretion is decomposed
      zexdec = 1.0
   END IF

   !     calculate phytoplankton consumed by zooplankton; zeat is
   !     expressed as mg biomass per interval
   Zeat = zoeat * Zoo

   !     check that calculated ingestion does not reduce phytoplankton
   !     concentration to less than .0025 umoles p; if it does, adjust
   !     ingestion so that .0025 umoles of phytoplankton (expressed as
   !     p) remain

   IF ((Phyto - Zeat) < (0.0025 * Cvpb)) Zeat = Phyto - (0.0025 * Cvpb)

   !     calculate zooplankton assimilation efficiency
   IF (Zfood == 1) THEN
      !       calculate assimilation efficiency resulting from ingestion
      !       of high quality food; zeff is dimensionless
      zeff = -0.06 * Phyto + 1.03

      !       set upper limit on efficiency at 99 percent
      IF (zeff > 0.99) zeff = 0.99
   ELSE IF (Zfood == 2) THEN
      !       calculate assimilation efficiency resulting from ingestion
      !       of medium quality food
      zeff = -0.03 * Phyto + 0.47

      !       set lower limit on efficiency at 20 percent
      IF (zeff < 0.20) zeff = 0.20
   ELSE
      !       calculate assimilation efficiency resulting from ingestion
      !       of low quality food
      zeff = -0.013 * Phyto + 0.17

      !       set lower limit on efficiency at 3 percent
      IF (zeff < 0.03) zeff = 0.03
   END IF

   !     calculate zooplankton growth; zogr is expressed as mg biomass
   !     per liter per interval
   Zogr = zeff * Zeat

   !     calculate total zooplankton excretion (zexmas),excretion
   !     decomposed to inorganic constituents (zingex), excretion
   !     released as dead refractory constituents (zrefex), and
   !     excretion released as dead nonrefractory material (znrfex)
   zexmas = Zeat - Zogr
   zrefex = Refr * zexmas
   zingex = zexdec * (zexmas - zrefex)
   znrfex = zexmas - zrefex - zingex

   !     calculate zooplankton respiration; zres is expressed as mg
   !     biomass per liter per interval
   zres = Zres20 * (Tczres**(Tw - 20.0)) * Zoo

   !     calculate zooplankton death; zdth is expressed as mg biomass
   !     per liter per interval
   IF (Dox > Anaer) THEN
      !       calculate death using aerobic death rate
      Zdth = Zd * Zoo
   ELSE
      !       calculate death using sum of aerobic death rate and
      !       anaerobic increment
      Zdth = (Zd + Oxzd) * Zoo
   END IF

   !     calculate zooplankton population after growth, respiration,
   !     and death; adjust respiration and death, if necessary, to
   !     assure minimum population of zooplankton

   !     first, account for net growth (growth - respiration)
   Zoo = Zoo + Zogr - zres

   !     maintain minimum population of .03 organisms per liter; zomass
   !     is a user specified conversion factor from organisms/l to
   !     mg biomass/l
   lolim = 0.03 * Zomass

   IF (Zoo < lolim) THEN
      zres = zres + Zoo - lolim
      Zoo = lolim
      !       calculated respiration is acceptable
   END IF

   !     subtract oxygen required to satisfy zooplankton respiration
   !     from do state variable
   Dozoo = 1.1 * zres
   !     dox  = dox - 1.1*zres
   Dox = Dox - Dozoo

   Zbod = 0.0
   IF (Dox < 0.0) THEN
      !       include oxygen deficit in bod value
      Zbod = -Dox
      Dox = 0.0
   END IF

   !     subtract computed zooplankton death from zooplankton state
   !     variable
   Zoo = Zoo - Zdth

   IF (Zoo < lolim) THEN
      Zdth = Zdth + Zoo - lolim
      Zoo = lolim
      !       calculated death is acceptable
   END IF

   !     calculate amount of inorganic constituents which are released
   !     by zooplankton respiration and inorganic excretion
   Znit = (zingex + zres) * Cvbn
   Zpo4 = (zingex + zres) * Cvbp
   Zco2 = (zingex + zres) * Cvbc

   !     update state variables for inorganic constituents to account
   !     for additions from zooplankton respiration and inorganic
   !     excretion
   CALL decbal(Tamfg, i1, Znit, Zpo4, Tam, No3, Po4)

   !     calculate amount of refractory organic constituents which
   !     result from zooplankton death and excretion
   Zorn = ((Refr * Zdth) + zrefex) * Cvbn
   Zorp = ((Refr * Zdth) + zrefex) * Cvbp
   Zorc = ((Refr * Zdth) + zrefex) * Cvbc

   !     calculate amount of nonrefractory organics (bod) which result
   !     from zooplankton death and excretion
   Zbod = Zbod + (Zdth * Cvnrbo) + (znrfex * Cvbo)

   CALL orgbal(Zorn, Zorp, Zorc, Zbod, Orn, Orp, Orc, Bod)

END SUBROUTINE zorx


SUBROUTINE pksums(Phyfg, Zoofg, Tamfg, No2fg, Po4fg, Adnhfg, Adpofg, Cvbn, Cvbp, Cvbc, Cvbo, &
      & Cvnrbo, Phyto, Zoo, Orn, Orp, Orc, No3, Tam, No2, Snh41, Snh42, Snh43, Po4, &
      & Spo41, Spo42, Spo43, Bod, Torn, Torp, Torc, Potbod, Tn, Tp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Computes summaries of: total organic N, P, C; total N, P; POTBOD

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Phyfg
   INTEGER, INTENT(IN) :: Zoofg
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: No2fg
   INTEGER, INTENT(IN) :: Po4fg
   INTEGER, INTENT(IN) :: Adnhfg
   INTEGER, INTENT(IN) :: Adpofg
   REAL, INTENT(IN) :: Cvbn
   REAL, INTENT(IN) :: Cvbp
   REAL, INTENT(IN) :: Cvbc
   REAL, INTENT(IN) :: Cvbo
   REAL, INTENT(IN) :: Cvnrbo
   REAL, INTENT(IN) :: Phyto
   REAL, INTENT(IN) :: Zoo
   REAL, INTENT(IN) :: Orn
   REAL, INTENT(IN) :: Orp
   REAL, INTENT(IN) :: Orc
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tam
   REAL, INTENT(IN) :: No2
   REAL, INTENT(IN) :: Snh41
   REAL, INTENT(IN) :: Snh42
   REAL, INTENT(IN) :: Snh43
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: Spo41
   REAL, INTENT(IN) :: Spo42
   REAL, INTENT(IN) :: Spo43
   REAL, INTENT(IN) :: Bod
   REAL, INTENT(INOUT) :: Torn
   REAL, INTENT(INOUT) :: Torp
   REAL, INTENT(OUT) :: Torc
   REAL, INTENT(INOUT) :: Potbod
   REAL, INTENT(INOUT) :: Tn
   REAL, INTENT(INOUT) :: Tp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PHYFG  - ???
   !     ZOOFG  - ???
   !     TAMFG  - ???
   !     NO2FG  - ???
   !     PO4FG  - ???
   !     ADNHFG - ???
   !     ADPOFG - ???
   !     CVBN   - ???
   !     CVBP   - ???
   !     CVBC   - ???
   !     CVBO   - ???
   !     CVNRBO - ???
   !     PHYTO  - ???
   !     ZOO    - ???
   !     ORN    - ???
   !     ORP    - ???
   !     ORC    - ???
   !     NO3    - ???
   !     TAM    - ???
   !     NO2    - ???
   !     PO4    - ???
   !     SPO41  - ???
   !     SPO42  - ???
   !     SPO43  - ???
   !     BOD    - ???
   !     TORN   - ???
   !     TORP   - ???
   !     TORC   - ???
   !     POTBOD - ???
   !     TN     - ???
   !     TP     - ???

   !     + + + LOCAL VARIABLES

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: tval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tval = Bod / Cvbo
   IF (Phyfg == 1) THEN
      tval = tval + Phyto
      IF (Zoofg == 1) tval = tval + Zoo
   END IF

   Torn = Orn + Cvbn * tval
   Torp = Orp + Cvbp * tval
   Torc = Orc + Cvbc * tval
   Potbod = Bod

   Tn = Torn + No3
   IF (Tamfg == 1) Tn = Tn + Tam
   IF (No2fg == 1) Tn = Tn + No2
   IF (Adnhfg == 1) Tn = Tn + Snh41 + Snh42 + Snh43

   Tp = Torp
   IF (Po4fg == 1) Tp = Tp + Po4
   IF (Adpofg == 1) Tp = Tp + Spo41 + Spo42 + Spo43

   IF (Phyfg == 1) THEN
      Potbod = Potbod + (Cvnrbo * Phyto)
      IF (Zoofg == 1) Potbod = Potbod + (Cvnrbo * Zoo)
   END IF

END SUBROUTINE pksums


SUBROUTINE algro2(Ballit, Po4, No3, Tw, Mbalgr, Cmmp, Tamfg, Tam, Nsfg, Cmmn, Balr20, Delt60, &
      & Tcbalg, Balvel, Cmmv, Bfixfg, Cslit, Cmmd1, Cmmd2, Sumba, Tcbalr, Nmingr, &
      & Pmingr, Lmingr, Nmaxfx, Grores, Nfixfg, Lim, Groba, Resba)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate unit growth and respiration rates for benthic algae
   !     using more complex kinetics; both are expressed in units of per
   !     interval

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ballit
   REAL, INTENT(IN) :: Po4
   REAL, INTENT(IN) :: No3
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Mbalgr
   REAL, INTENT(IN) :: Cmmp
   INTEGER, INTENT(IN) :: Tamfg
   REAL, INTENT(IN) :: Tam
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cmmn
   REAL, INTENT(IN) :: Balr20
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Tcbalg
   REAL, INTENT(IN) :: Balvel
   REAL, INTENT(IN) :: Cmmv
   INTEGER, INTENT(IN) :: Bfixfg
   REAL, INTENT(IN) :: Cslit
   REAL, INTENT(IN) :: Cmmd1
   REAL, INTENT(IN) :: Cmmd2
   REAL, INTENT(IN) :: Sumba
   REAL, INTENT(IN) :: Tcbalr
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Lmingr
   REAL, INTENT(IN) :: Nmaxfx
   REAL, INTENT(IN) :: Grores
   INTEGER, INTENT(OUT) :: Nfixfg
   REAL, INTENT(OUT) :: Lim
   REAL, INTENT(INOUT) :: Groba
   REAL, INTENT(OUT) :: Resba

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BALLIT - amount of light available to benthic algae in lgly/min
   !     PO4    - dissolved inorganic phosphorus in mg P/L
   !     NO3    - dissolved nitrate concentration in mg/l
   !     TW     - water temperature in degrees C
   !     MBALGR - optimal benthic algal growth rate at 20C
   !     CMMP   - phosphorus half-saturation coefficient for algal growth
   !     TAMFG  - switch for simulation of ammonia nitrogen
   !     TAM    - total ammonia (nh3 + nh4) in mg N/L
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     CMMN   - nitrogen half-saturation coefficient for algal growth
   !     BALR20 - benthic algal respiration rate at 20C
   !     DELT60 - simulation time interval in hours
   !     TCBALG - temperature coefficient for benthic algal growth
   !     BALVEL - stream velocity for benthic algae
   !     CMMV   - velocity half-saturation coefficient for nutrient avail.
   !     BFIXFG - switch for whether algal type is N-fixing
   !     CSLIT  - saturation light level for current algal type
   !     CMMD1  - intercept for density function for current algal type
   !     CMMD2  - half-saturation coefficient for density function
   !     SUMBA  - total benthic algal biomass in mg OM/m2
   !     TCBALR - temperature coefficient for benthic algal respiration
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     LMINGR - minimum light intensity for algal growth
   !     NMAXFX - maximum available nitrogen concentration for n-fixation to occur
   !     GRORES - fraction of photorespiration required to support growth
   !     NFIXFG - flag indicating if n-fixation occurs
   !     LIM    - active label of growth-limiting factor
   !     GROBA  - growth rate of benthic algae in per interval
   !     RESBA  - respiration rate of benthic algae in per interval

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: grofd, grofl, grofn, grofp, grofv, gromin, mmn, tcmbag

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ballit <= Lmingr) THEN
      !       no algal growth occurs; necessary light is not available
      Groba = 0.0
      Lim = 4.0
      !       sufficient light to support growth
   ELSE IF (Po4 > Pmingr .AND. No3 > Nmingr) THEN
      !         sufficient nutrients to support growth

      !         calculate temperature correction fraction
      tcmbag = Tcbalg**(Tw - 20.0)

      !         calculate velocity limitation on nutrient availability
      grofv = Balvel / (Cmmv + Balvel)

      !         calculate phosphorus limited unit growth factor
      grofp = Po4 * grofv / (Cmmp + Po4 * grofv)

      !         calculate the nitrogen limited unit growth factor
      IF (Tamfg == 0) THEN
         !           tam is not simulated
         mmn = No3
         !           consider influence of tam on growth rate
      ELSE IF (Nsfg == 1) THEN
         !             include tam in nitrogen pool for calculation of
         !             nitrogen limited growth rate
         mmn = No3 + Tam
      ELSE IF (Nsfg == 2) THEN
         !             include only tam in nitrogen pool for calculation of
         !             nitrogen limited growth rate
         mmn = Tam
      ELSE
         !             tam is not included in nitrogen pool for calculation
         !             of nitrogen limited growth
         mmn = No3
      END IF

      IF (Bfixfg/=1) THEN
         !           calculate the maximum nitrogen limited unit growth rate
         Nfixfg = 0
         grofn = (mmn * grofv) / (Cmmn + mmn * grofv)
         !           N-fixing blue-green algae.
         !           determine if available nitrogen concentrations are high
         !           enough to suppress nitrogen fixation
      ELSE IF (mmn >= Nmaxfx) THEN
         Nfixfg = 0
         grofn = (mmn * grofv) / (Cmmn + mmn * grofv)
      ELSE
         !             available nitrogen concentrations do not suppress n-fixation
         Nfixfg = 1
         !             nitrogen does not limit growth rate
         grofn = 1.0
      END IF

      !         calculate the maximum light limited unit growth rate
      grofl = (Ballit / Cslit) * exp(1.0 - (Ballit / Cslit))

      !         calculate density limitation on growth rate
      grofd = (Cmmd1 * Sumba + Cmmd2) / (Sumba + Cmmd2)

      !         find the limiting algal growth factor; gromin is
      !         the smallest of the three computed growth factors
      !         (grofp,grofn,grofl);
      !         assign a numeric code to lim which will
      !         be printed in the output to indicate the growth limiting
      !         factor for the interval: lim= 1 : 'wat'  i.e. water limited - small depth
      !                                  lim= 2 : 'non'  i.e. extreme low nutrients
      !                                  lim= 3 : 'tem'  i.e. temperature limited
      !                                  lim= 4 : 'lit'  i.e. light-limited
      !                                  lim= 5 : 'nit'  i.e. nitrogen limited
      !                                  lim= 6 : 'po4'  i.e. phosphate limited
      !                                  lim= 7 : 'none' i.e. no limitation - max growth

      IF ((grofp < grofn) .AND. (grofp < grofl)) THEN
         !           phosphorus limited
         gromin = grofp
         Lim = 6.0
      ELSE IF (grofn < grofl) THEN
         !           nitrogen limited
         gromin = grofn
         Lim = 5.0
      ELSE
         !           light limited
         gromin = grofl
         Lim = 4.0
      END IF

      !           there is no limiting factor to cause less than maximum
      !           growth rate
      IF (gromin > 0.95) Lim = 7.0

      !         calculate overall growth rate; expressed in units of per interval
      Groba = Mbalgr * tcmbag * gromin * grofd

      IF (Groba < (1.0E-06 * Delt60)) Groba = 0.0

   ELSE
      !         no algal growth occurs; necessary nutrients are not
      !         available
      Groba = 0.0
      Lim = 2.0
   END IF

   !     calculate unit algal respiration rate; res is expressed in
   !     units of per interval; balr20 is the benthic algal respiration
   !     rate at 20 degrees c
   Resba = Balr20 * Tcbalr**(Tw - 20.0) + Grores * Groba

END SUBROUTINE algro2


SUBROUTINE balrem(Crem, Sumba, Sumbal, Cmmbi, Tcgraz, Tw, Binv, Bal, Cslof1, Cslof2, Balvel, &
      & Remba)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate benthic algae removal due to macroinvertebrates and
   !     scouring, based upon equations from DSSAMt.  This subroutine
   !     provides similar functionality for the enhanced periphyton
   !     kinetics (BALRX2) that BALDTH provides for the original
   !     HSPF benthic algae (BALRX).

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Crem
   REAL, INTENT(IN) :: Sumba
   REAL, INTENT(IN) :: Sumbal
   REAL, INTENT(IN) :: Cmmbi
   REAL, INTENT(IN) :: Tcgraz
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Binv
   REAL, INTENT(IN) :: Bal
   REAL, INTENT(IN) :: Cslof1
   REAL, INTENT(IN) :: Cslof2
   REAL, INTENT(IN) :: Balvel
   REAL, INTENT(INOUT) :: Remba

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CREM   - coeff. for invertebrate removal in umole P algae/mg invert./ivl
   !     SUMBA  - total benthic algal biomass all algal types in mg OM/m2
   !     SUMBAL - total benthic algal biomass all algal types in umole P/L
   !     CMMBI  - half-sat. constant for invertebrate removal in mg OM /m2
   !     TW     - water temperature in deg C
   !     TCGRAZ - temperature correction for grazing rate
   !     BINV   - benthic macroinvert. biomass in mg/m2
   !     BAL    - benthic algae biomass, selected algal type, in umole P/L
   !     CSLOF1 - scour regression coeff. for algal type in per interval
   !     CSLOF2 - scour regression exponent for selected algal type
   !     BALVEL - stream velocity for benthic algae
   !     REMBA  - biomass removed for algal type in umole P/L.ivl

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: maxvel, reminv, slof

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate the total benthic algae removed per interval
   !     due to grazing and disturbance of macroinvertebrates
   reminv = Crem * (Sumba / (Sumba + Cmmbi)) * Tcgraz**(Tw - 20) * Binv

   !     calculate portion of total algae removed represented by the
   !     present benthic algal group
   Remba = reminv * Bal / Sumbal

   !     calculate scour loss rate of benthic algae in per interval
   maxvel = (log(1.0 / Cslof1)) / Cslof2
   IF (Balvel < maxvel) THEN
      slof = Cslof1 * exp(Cslof2 * Balvel)
   ELSE
      slof = 1.0
   END IF

   !     calculate amount of present benthic algae group removed through
   !     grazing, disturbance, and scouring
   Remba = Remba + slof * Bal

END SUBROUTINE balrem


SUBROUTINE nutup2(Grow, Nsfg, Cvbpn, Alnpr, Cvbpc, Phfg, Decfg, Bnpfg, Campr, Sumgrn, Nminc, Po4, &
      & Tam, No3, Alco2, Tamalg, No3alg, Po4alg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   REAL, PARAMETER :: NMGPUM = 0.0140067, CMGPUM = 0.012011, PMGPUM = 0.0309738, PRCT99 = 0.99

   !  + + + PURPOSE + + +
   !     Perform materials balance for transformation from inorganic to
   !     organic material; uptake of PO4, NO3, TAM, and CO2 are considered.
   !     Used instead of NUTRUP by the BALRX2 subroutine; adds a
   !     calculated nitrogen preference function and adjustments for
   !     N-fixation to the NUTRUP code.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Grow
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Cvbpn
   REAL, INTENT(IN) :: Alnpr
   REAL, INTENT(IN) :: Cvbpc
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   INTEGER, INTENT(IN) :: Bnpfg
   REAL, INTENT(IN) :: Campr
   REAL, INTENT(IN) :: Sumgrn
   REAL, INTENT(IN) :: Nminc
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(OUT) :: Alco2
   REAL, INTENT(OUT) :: Tamalg
   REAL, INTENT(OUT) :: No3alg
   REAL, INTENT(OUT) :: Po4alg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     GROW   - net growth
   !     NSFG   - ammonia part of available N in nitrogen limited growth?
   !     CVBPN  - phosphorus to nitrogen equivalency
   !     ALNPR  - fraction of N requirement for growth satisfied by NO3
   !     CVBPC  - phosphorus to carbon equivalency
   !     PHFG   - switch
   !     DECFG  - carbon dioxide decoupled from growth
   !     BNPFG  - switch to use nitrogen preference function from DSSAmt
   !     CAMPR  - coefficient for calculating nitrogen preference factor
   !     SUMGRN - net growth that affects available N
   !     NMINC  - minimum concentration of inorganic N species in mg N/L
   !     PO4    - concentration of orthophosphorus as P in mg P/L
   !     TAM    - total ammonia (nh3 + nh4) in mg N/L
   !     NO3    - dissolved nitrate concentration in mg/L
   !     ALCO2  - algal uptake of CO2 due to growth
   !     TAMALG - algal uptake of TAM due to growth
   !     NO3ALG - algal uptake of NO3 due to growth
   !     PO4ALG - algal uptake of PO4 due to growth

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     conversions for elements in mg per umol

   REAL :: alno3, alnpr2, altam, grown, no3lim, no3s, tamlim, tams

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate po4 balance subsequent to algal uptake or release;
   !     0.031 is the conversion from umoles p per liter to mg of p per
   !     liter
   Po4 = Po4 - PMGPUM * Grow
   Po4alg = -PMGPUM * Grow

   Tamalg = 0.0
   IF (Nsfg/=0) THEN
      !       calculate tam balance subsequent to algal uptake or release
      !       express calculated growth rate in terms of equivalent
      !       nitrogen; grown is expressed as umoles nitrogen per interval;
      !       use accumulated growth that affects available N (SUMGRN)
      grown = Sumgrn * Cvbpn

      IF (Sumgrn < 0.0) THEN
         !         algal respiration exceeds growth; nitrogen released by
         !         respiration is released in the form of tam; no uptake or
         !         release of no3 occurs
         altam = grown
         alno3 = 0.0
      ELSE
         !         calculate amount of n uptake which is no3 and amount which
         !         is tam

         !         check nitrogen preference flag; if BNPFG.NE.1 use original
         !         approach of %NO3, if BNPFG.EQ.1 use preference function
         !         from DSSAMt/SSAMIV
         IF (Bnpfg == 1) THEN
            !           use DSSAMt ammonia preference function, equal to 1-ALNPR
            alnpr2 = 1.0 - (Campr * Tam) / (Campr * Tam + No3)
         ELSE
            alnpr2 = Alnpr
         END IF

         alno3 = alnpr2 * grown
         altam = grown - alno3
         !         check that computed uptake of no3 does not consume more
         !         than 99 percent of available free no3; if it does, satisfy
         !         excess demand with free tam; no3lim is expressed as umoles
         !         n per liter per interval
         no3lim = (PRCT99 / NMGPUM) * No3

         IF (alno3 > no3lim) THEN
            altam = altam + alno3 - no3lim
            alno3 = no3lim
         ELSE
            !           check that calculated uptake of tam does not consume
            !           more than 99 percent of available free tam; if it does,
            !           satisfy excess demand with free no3; tamlim is expressed
            !           as umoles n per liter per interval
            tamlim = (PRCT99 / NMGPUM) * Tam

            IF (altam > tamlim) THEN
               alno3 = alno3 + altam - tamlim
               altam = tamlim
               !             calculated uptake of inorganic nitrogen is acceptable
            END IF
         END IF
      END IF

      !       calculate net uptake or release of tam by algae; .014 is
      !       the conversion from umoles of n per liter per interval to
      !       mg n per liter per interval
      tams = Tam
      Tamalg = -NMGPUM * altam
      Tam = Tam - NMGPUM * altam
      IF (Tam < Nminc) Tamalg = -tams
      IF (Tam < Nminc) Tam = 0.0
   ELSE
      !       all inorganic n is in the form of no3
      alno3 = Sumgrn * Cvbpn
   END IF

   !     calculate no3 balance subsequent to algal uptake or release;
   !     eliminate insignificant values of no3
   no3s = No3
   No3alg = -NMGPUM * alno3
   No3 = No3 - NMGPUM * alno3
   IF (No3 < Nminc) No3alg = -no3s

   IF (No3 < Nminc) No3 = 0.0

   IF ((Phfg/=0) .AND. (Decfg == 0)) THEN
      !       calculate amount of algal uptake of co2; alco2 is expressed
      !       as mg co2-c/liter
      Alco2 = Grow * Cvbpc * CMGPUM
   ELSE
      Alco2 = 0.0
   END IF

END SUBROUTINE nutup2


SUBROUTINE balrx2(Ballit, Tw, Tamfg, Nsfg, Delt60, Cvbpn, Phfg, Decfg, Cvbpc, Alnpr, Cvbo, Refr, &
      & Cvnrbo, Cvpb, Depcor, Cvbcl, Co2, Numbal, Mbalgr, Cmmpb, Cmmnb, Balr20, Tcbalg, &
      & Balvel, Cmmv, Bfixfg, Cslit, Cmmd1, Cmmd2, Tcbalr, Frrif, Cremvl, Cmmbi, Binv, &
      & Tcgraz, Cslof1, Cslof2, Minbal, Fravl, Bnpfg, Campr, Nmingr, Pmingr, Cmingr, &
      & Lmingr, Nminc, Nmaxfx, Grores, Po4, No3, Tam, Dox, Orn, Orp, Orc, Bod, Benal, &
      & Limbal, Baco2, Balcla, Dobalg, Bodbal, Tambal, No3bal, Po4bal, Balgro, Bdth, &
      & Balorn, Balorp, Balorc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   REAL, PARAMETER :: NMGPUM = 0.0140067, CMGPUM = 0.012011, PMGPUM = 0.0309738

   !  + + + PURPOSE + + +
   !     Simulate behavior of up to four types of benthic algae using
   !     algorithms adapted from the DSSAMt model.  This subroutine was
   !     adapted from BALRX.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ballit
   REAL, INTENT(IN) :: Tw
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: Nsfg
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Cvbpn
   INTEGER, INTENT(IN) :: Phfg
   INTEGER, INTENT(IN) :: Decfg
   REAL, INTENT(IN) :: Cvbpc
   REAL, INTENT(IN) :: Alnpr
   REAL, INTENT(IN) :: Cvbo
   REAL, INTENT(IN) :: Refr
   REAL, INTENT(IN) :: Cvnrbo
   REAL, INTENT(IN) :: Cvpb
   REAL, INTENT(IN) :: Depcor
   REAL, INTENT(IN) :: Cvbcl
   REAL, INTENT(IN) :: Co2
   INTEGER, INTENT(IN) :: Numbal
   REAL, INTENT(IN), DIMENSION(Numbal) :: Mbalgr
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cmmpb
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cmmnb
   REAL, INTENT(IN), DIMENSION(Numbal) :: Balr20
   REAL, INTENT(IN), DIMENSION(Numbal) :: Tcbalg
   REAL, INTENT(IN) :: Balvel
   REAL, INTENT(IN) :: Cmmv
   INTEGER, INTENT(IN), DIMENSION(Numbal) :: Bfixfg
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cslit
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cmmd1
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cmmd2
   REAL, INTENT(IN), DIMENSION(Numbal) :: Tcbalr
   REAL, INTENT(IN) :: Frrif
   REAL, INTENT(IN) :: Cremvl
   REAL, INTENT(IN) :: Cmmbi
   REAL, INTENT(IN) :: Binv
   REAL, INTENT(IN) :: Tcgraz
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cslof1
   REAL, INTENT(IN), DIMENSION(Numbal) :: Cslof2
   REAL, INTENT(IN) :: Minbal
   REAL, INTENT(IN) :: Fravl
   INTEGER, INTENT(IN) :: Bnpfg
   REAL, INTENT(IN) :: Campr
   REAL, INTENT(IN) :: Nmingr
   REAL, INTENT(IN) :: Pmingr
   REAL, INTENT(IN) :: Cmingr
   REAL, INTENT(IN) :: Lmingr
   REAL, INTENT(IN) :: Nminc
   REAL, INTENT(IN) :: Nmaxfx
   REAL, INTENT(IN), DIMENSION(Numbal) :: Grores
   REAL, INTENT(INOUT) :: Po4
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Orn
   REAL, INTENT(INOUT) :: Orp
   REAL, INTENT(INOUT) :: Orc
   REAL, INTENT(INOUT) :: Bod
   REAL, INTENT(INOUT), DIMENSION(Numbal) :: Benal
   REAL, INTENT(OUT), DIMENSION(Numbal) :: Limbal
   REAL, INTENT(INOUT) :: Baco2
   REAL, INTENT(OUT), DIMENSION(Numbal) :: Balcla
   REAL, INTENT(INOUT) :: Dobalg
   REAL, INTENT(INOUT) :: Bodbal
   REAL, INTENT(INOUT) :: Tambal
   REAL, INTENT(INOUT) :: No3bal
   REAL, INTENT(INOUT) :: Po4bal
   REAL, INTENT(OUT), DIMENSION(Numbal) :: Balgro
   REAL, INTENT(OUT), DIMENSION(Numbal) :: Bdth
   REAL, INTENT(INOUT) :: Balorn
   REAL, INTENT(INOUT) :: Balorp
   REAL, INTENT(INOUT) :: Balorc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BALLIT - amount of light available to benthic algae in lgly/min
   !     TW     - water temperature in degrees C
   !     TAMFG  - switch for simulation of ammonia nitrogen
   !     NSFG   - switch for algal uptake of both NO3 and TAM
   !     DELT60 - simulation time interval in hours
   !     CVBPN  - phosphorus to nitrogen equivalency
   !     PHFG   - switch for simulation of pH in section PHCARB
   !     DECFG  - switch for carbon dioxide decoupled from growth
   !     CVBPC  - phosphorus to carbon equivalency
   !     ALNPR  - fraction of N requirement for growth satisfied by NO3
   !     CVBO   - conversion from biomass to oxygen
   !     REFR   - refractory fraction
   !     CVNRBO - conversion from biomass to BOD
   !     CVPB   - conversion between biomass and umol P/L
   !     DEPCOR - depth correction factor to convert from areal to volume terms
   !     CVBCL  - conversion between biomass and ug chla/L
   !     CO2    - concentration of CO2 as carbon
   !     NUMBAL - number of benthic algae types in the model
   !     MBALGR - vector of optimal benthic algae growth rates at 20C
   !     CMMPB  - vector of phosphorus half-saturation coefficients
   !     CMMNB  - vector of nitrogen half-saturation coefficients
   !     BALR20 - vector of benthic algal respiration rates at 20C
   !     TCBALG - vector of temperature correction coefficients for growth
   !     BALVEL - stream velocity for benthic algae
   !     CMMV   - velocity half-saturation coefficients for nutrients
   !     BFIXFG - vector of switches for whether N-fixing blue-green
   !     CSLIT  - vector of saturation light levels for algae in lgly/min
   !     CMMD1  - vector of intercepts for benthic algae density functions
   !     CMMD2  - vector of half-saturation coeff. for density functions
   !     TCBALR - vector of temperature coefficients for respiration
   !     FRRIF  - fraction of reach that is riffle
   !     CREMVL - coeff. of invertebrate removal in mg algae/mg invert./ivl
   !     CMMBI  - half-sat. coeff. for invertebrate removal in mg OM/m2
   !     BINV   - benthic macroinvertebrate biomass in mg OM/m2
   !     TCGRAZ - temperature correction for grazing rate
   !     CSLOF1 - vector of scour regression coeff. in per interval
   !     CSLOF2 - vector of scour regression exponents for each algae type
   !     MINBAL - minimum benthic algae biomass allowed in mg OM/m2
   !     FRAVL  - fraction of nonrefractory biomass for avail. nutrients
   !     BNPFG  - switch for nitrogen preference function (1=DSSAMt's)
   !     CAMPR  - coeff. for calculating nitrogen preference factor
   !     NMINGR - minimum nitrate concentration for algal growth
   !     PMINGR - minimum phosphate concentration for algal growth
   !     CMINGR - minimum CO2-carbon concentration for algal growth
   !     LMINGR - minimum light intensity for algal growth
   !     NMINC  - minimum concentration of inorganic N species in mg N/L
   !     NMAXFX - maximum available nitrogen concentration for n-fixation to occur
   !     GRORES - fraction of photorespiration required to support growth for each species
   !     PO4    - dissolved inorganic phosphorus in mg P /L
   !     NO3    - dissolved nitrate concentration in mg/L
   !     TAM    - total ammonia (nh3 + nh4) in mg n/L
   !     DOX    - dissolved oxygen concentration in mg/L
   !     ORN    - dead refractory organic nitrogen
   !     ORP    - dead refractory organic phosphorus
   !     ORC    - dead refractory organic carbon
   !     BOD    - biochemical oxygen demand
   !     BENAL  - benthic algae biomass for each species in mg OM/m2
   !     LIMBAL - limiting factor for benthic algae growth for each species
   !     BACO2  - effect on dissolved CO2 due to benthic algae
   !     BALCLA - benthic algae biomass in ug chl-a/m2 for each species
   !     DOBALG - effect on dissolved O2 due to benthic algae
   !     BODBAL - effect on BOD due to benthic algae
   !     TAMBAL - effect on ammonia due to benthic algae
   !     NO3BAL - effect on nitrate due to benthic algae
   !     PO4BAL - effect on orthophosphate due to benthic algae
   !     BALGRO - net growth/respiration of each species of benthic algae
   !     BDTH   - death/removal of each species of benthic algae
   !     BALORN - effect on organic refractory nitrogen due to benthic algae
   !     BALORP - effect on organic refractory phosphorus due to benthic algae
   !     BALORC - effect on organic refractory carbon due to benthic algae

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     conversions for elements in mg per umol

   REAL :: avlnit, avlpho, balmin, crem, groba, groban, grotm2, grotmp, grotot, grtotn, resba, &
         & sumba, sumbal, sumdth, sumgrn, sumgro
   REAL, DIMENSION(4) :: bal, dthbal, grobal
   INTEGER :: i, nfixfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL algro2, balrem, grochk, nutup2, orgbal

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     compute total biomass of all benthic algal types
   sumba = 0.0
   DO i = 1, Numbal
      sumba = sumba + Benal(i)
   END DO
   !     convert to umoles P/l
   sumbal = (sumba / Cvpb) * Depcor * Frrif

   !     initialize variables for cumulative net growth/removal
   !     of benthic algae types, and for growth affecting available N conc.
   grotot = 0.0
   grtotn = 0.0
   sumgro = 0.0
   sumgrn = 0.0
   sumdth = 0.0

   DO i = 1, Numbal

      !       convert benal to units of umoles phosphorus/l (bal) for
      !       internal calculations, and adjust for % riffle to which
      !       periphyton are limited
      bal(i) = (Benal(i) / Cvpb) * Depcor * Frrif

      !       compute unit growth and respiration rates
      CALL algro2(Ballit, Po4, No3, Tw, Mbalgr(i), Cmmpb(i), Tamfg, Tam, Nsfg, Cmmnb(i), Balr20(i) &
            & , Delt60, Tcbalg(i), Balvel, Cmmv, Bfixfg(i), Cslit(i), Cmmd1(i), Cmmd2(i), &
            & sumba, Tcbalr(i), Nmingr, Pmingr, Lmingr, Nmaxfx, Grores(i), nfixfg, Limbal(i), &
            & groba, resba)

      !       calculate net growth rate of algae; grobal is expressed as
      !       umoles phosphorus per liter per interval; benthic algae growth
      !       will be expressed in terms of volume rather than area for the
      !       duration of the subroutines subordinate to balrx; the output
      !       values for benthic algae are converted to either mg biomass per
      !       sq meter or mg chla per sq meter, whichever the user
      !       specifies
      grobal(i) = (groba - resba) * bal(i)

      !       track growth that affects water column available N concentrations
      IF (nfixfg/=1) THEN
         !         algae are not fixing N, net growth affects concentrations
         groban = grobal(i)
      ELSE
         !         algae that are fixing N affect water column N through respiration only
         groban = -resba * bal(i)
      END IF

      !       calculate cumulative net growth of algal types simulated so far
      grotot = grotot + grobal(i)

      !       calculate cumulative algal growth that affects available N
      grtotn = grtotn + groban

      IF ((grobal(i) > 0.0) .AND. (grotot > 0.0)) THEN
         !         check that cumulative growth rate of algal types does not exceed
         !         limitations imposed by the availability of required nutrients;
         !         if so, reduce growth rate of last algal type

         !         set temporary variable for comparison purposes
         grotmp = grotot

         CALL grochk(Po4, No3, Tam, Phfg, Decfg, Co2, Cvbpc, Cvbpn, Nsfg, Nmingr, Pmingr, Cmingr, &
               & nfixfg, grtotn, grotot)
         !           this should never happen
         IF (grotot < 0.0) grotot = 0.0

         !         compare nutrient-checked growth to original cumulative total,
         IF (grotot < grotmp) THEN
            !           adjust growth rate of last algal type
            grobal(i) = grobal(i) - (grotmp - grotot)
            !           track changes in growth that affect available N concentrations
            IF (nfixfg/=1) THEN
               !             N-fixation not occurring, all growth affects N
               groban = grobal(i)
            ELSE
               !             N-fixation is occurring, proportionately adjust
               !             respiration (GROBAN)
               groban = groban * grotot / grotmp
            END IF
         END IF
      END IF

      !       calculate benthic algae removal
      crem = Cremvl * Depcor * Frrif
      CALL balrem(crem, sumba, sumbal, Cmmbi, Tcgraz, Tw, Binv, bal(i), Cslof1(i), Cslof2(i), &
            & Balvel, dthbal(i))

      !       add the net growth
      bal(i) = bal(i) + grobal(i)

      balmin = Minbal * Depcor * Frrif
      IF ((bal(i) < balmin) .AND. (grobal(i) < 0.0)) THEN
         !         adjust net growth rate so that population does not fall
         !         below minimum level

         !         set temporary variable for growth
         grotm2 = grobal(i)
         grobal(i) = grobal(i) + (balmin - bal(i))
         bal(i) = balmin
         !         adjust growth that affects available N concentrations
         IF (nfixfg/=1) THEN
            !           N-fixation not occurring, all growth affects N
            groban = grobal(i)
         ELSE
            !           N-fixation is occurring, proportionately adjust
            !           respiration (GROBAN)
            groban = groban * grobal(i) / grotm2
         END IF
      END IF

      !       subtract death/removal
      bal(i) = bal(i) - dthbal(i)

      IF (bal(i) < balmin) THEN
         !         adjust death rate so that population does not
         !         drop below minimum level
         dthbal(i) = dthbal(i) - (balmin - bal(i))
         IF (dthbal(i) < 0.0) dthbal(i) = 0.0
         bal(i) = balmin
      END IF

      !       calculate total net growth and removal of all benthic algae types
      sumgro = sumgro + grobal(i)
      sumdth = sumdth + dthbal(i)
      sumgrn = sumgrn + groban
      !       update internal loop tracking variables for cumulative growth
      !       to account for GROCHK and minimum biomass adjustments
      grotot = sumgro
      grtotn = sumgrn

   END DO

   !     update do state variable to account for net effect of benthic
   !     algae photosynthesis and respiration
   Dobalg = Cvpb * Cvbo * sumgro

   IF (Dox > -Dobalg) THEN
      !       enough oxygen available to satisfy demand
      Dox = Dox + Dobalg
   ELSE
      !       take only available oxygen
      Dobalg = -Dox
      Dox = 0.0
   END IF

   !     calculate amount of refractory organic constituents which result
   !     from benthic algae death
   Balorn = Refr * sumdth * Cvbpn * NMGPUM
   Balorp = Refr * sumdth * PMGPUM
   Balorc = Refr * sumdth * Cvbpc * CMGPUM

   !     add to ORC the carbon associated with nutrients immediately
   !     released to the available pool from removed benthic algal
   !     biomass
   Balorc = Balorc + Fravl * (1.0 - Refr) * sumdth * Cvbpc * CMGPUM

   !     calculate amount of nonrefractory organics (bod) which result
   !     from benthic algae death
   Bodbal = Cvnrbo * (1.0 - Fravl) * Cvpb * sumdth

   !     perform materials balance resulting from benthic algae death
   CALL orgbal(Balorn, Balorp, Balorc, Bodbal, Orn, Orp, Orc, Bod)

   !     perform materials balance resulting from uptake of nutrients
   !     by benthic algae
   CALL nutup2(sumgro, Nsfg, Cvbpn, Alnpr, Cvbpc, Phfg, Decfg, Bnpfg, Campr, sumgrn, Nminc, Po4, &
         & Tam, No3, Baco2, Tambal, No3bal, Po4bal)
   Baco2 = -Baco2

   !     update available nutrient pools with nutrients immediately
   !     released from benthic algal biomass removal processes; nutrients
   !     immediately cycled are calculated as a fraction (FRAVL) of the
   !     nonrefractory biomass
   avlpho = Fravl * (1.0 - Refr) * sumdth * PMGPUM
   Po4 = Po4 + avlpho
   Po4bal = Po4bal + avlpho

   !     nitrogen is released as tam if tam is simulated otherwise as no3
   avlnit = Fravl * (1.0 - Refr) * sumdth * Cvbpn * NMGPUM
   IF (Tamfg/=0) THEN
      Tam = Tam + avlnit
      Tambal = Tambal + avlnit
   ELSE
      No3 = No3 + avlnit
      No3bal = No3bal + avlnit
   END IF

   !     convert biomass to units of mg biomass/m2 and ug chlorophyll a/m2
   DO i = 1, Numbal
      Benal(i) = (bal(i) * Cvpb) / (Depcor * Frrif)
      Balgro(i) = (grobal(i) * Cvpb) / (Depcor * Frrif)
      Bdth(i) = (dthbal(i) * Cvpb) / (Depcor * Frrif)
      Balcla(i) = Benal(i) * Cvbcl
   END DO

END SUBROUTINE balrx2
