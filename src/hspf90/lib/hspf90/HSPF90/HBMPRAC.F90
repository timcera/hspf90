SUBROUTINE pbmprc(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_category_state, ONLY: &
         ncat
   USE hspf_scratch_cbmpr, ONLY: &
         aciffg, &
         acifrc, &
         acifrm, &
         bflag, &
         bivl, &
         bmpbfg, &
         bmpid, &
         bmpno, &
         bmppfg, &
         bmptyp, &
         bunit, &
         byrend, &
         conffg, &
         confrc, &
         confrm, &
         conid, &
         cqtyid, &
         datim, &
         dayfg, &
         delt, &
         dnufrc, &
         dnufrm, &
         gqdfrc, &
         gqdfrm, &
         gqffg, &
         gqid, &
         gqsfrc, &
         gqsfrm, &
         gqtyid, &
         hrfg, &
         htffg, &
         htfrc, &
         htfrm, &
         iunits, &
         messu, &
         mon, &
         msgfl, &
         nacid, &
         ncats, &
         ncons, &
         nday, &
         ndays, &
         ngqual, &
         nutffg, &
         nxtmon, &
         ounits, &
         oxffg, &
         oxfrc, &
         oxfrm, &
         pflag, &
         phffg, &
         phfrc, &
         phfrm, &
         pivl, &
         pivlno, &
         plkffg, &
         plkfrc, &
         plkfrm, &
         punit, &
         pyrend, &
         sedffg, &
         sedfrc, &
         sedfrm, &
         snufrc, &
         snufrm, &
         spivl, &
         spopno, &
         stfg, &
         uunits, &
         volffg, &
         volfrc, &
         volfrm, &
         yr
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the BMPRAC module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes ???
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     MAXOSV - maximum size of osv
   !     OSVKEY - key to where we are in OSV file

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, lev, n, nval, osvknd, osvkst, osvrec, retcod, tbno, tbsb
   INTEGER, DIMENSION(14) :: ival
   REAL, DIMENSION(11) :: rval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99003 FORMAT(" ", 132("-"))

   EXTERNAL bmprst, hsckfl, itable, mdatbl, putosv, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (REsmfg/=1) THEN
      !       read the general part of the osv from osvfl
      !       - not implemented in this release of hspf
      !       initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   !     file units in use by this opertation
   MEssu = FIle(1)
   MSgfl = FIle(15)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPntab(3, OPno), Ndelt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " PROCESSING BMP GENERATOR NO:", i4, &
            "     TIME STEP(DELT):", &
            & i5, "  MINS")
   END IF

   !     id for this bmp
   BMpno = OPntab(3, OPno)
   !     minimum size of osv for this operation
   osvrec = 8

   !     put english/metric units flag into implnd common
   UUnits = Emfg

   DElt = Ndelt

   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO

   NDays = daymnh(YR, MOn, Ndamon)
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO

   HRfg = 1
   DAyfg = 1
   PIvlno = 0
   STfg = 1
   SPivl = 0
   SPopno = OPno

   IF (MOn < 12) THEN
      NXtmon = MOn + 1
   ELSE
      NXtmon = 1
   END IF

   !     process table-type print-info
   tbno = 1
   tbsb = 1
   nval = 11
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   DO i = 1, 9
      PFlag(i) = ival(i)
   END DO
   !     printout flag
   PFlag(10) = PFlag(9)
   PIvl = ival(10)
   PYrend = ival(11)
   !     dummy value of overall print flag until run starts
   BMppfg = 6

   !     process table-type binary-info
   tbno = 2
   tbsb = 1
   nval = 11
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   DO i = 1, 9
      BFlag(i) = ival(i)
   END DO
   !     printout flag
   BFlag(10) = PFlag(9)
   BIvl = ival(10)
   BYrend = ival(11)
   !     dummy value of overall print flag until run starts
   BMpbfg = 6

   !     process table-type gen-info
   tbno = 3
   tbsb = 1
   nval = 14
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   DO i = 1, 5
      BMpid(i) = ival(i)
   END DO
   BMptyp = ival(6)
   NCons = ival(7)
   NGqual = ival(8)
   IUnits = ival(9)
   OUnits = ival(10)
   PUnit(1) = ival(11)
   PUnit(2) = ival(12)
   BUnit(1) = ival(13)
   BUnit(2) = ival(14)

   !     check output files - if not open,
   !     then open them with a standard name
   DO i = 1, 2
      IF (PUnit(i) > 0) CALL hsckfl(PUnit(i))
   END DO

   !     process table-type flow-flag
   tbno = 4
   tbsb = 1
   nval = 1
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   VOlffg = ival(1)

   !     process table-type flow-frac
   tbno = 5
   tbsb = 1
   nval = 1
   CALL rtable(tbno, tbsb, nval, UUnits, rval)
   VOlfrc = rval(1)

   !     check if monthly values needed
   !       monthly fraction must be read
   IF (VOlffg >= 1) CALL mdatbl(VOlffg, VOlfrm, retcod)

   IF (NCat >= 1) THEN
      !       there are categories in category block - place in osv
      NCats = NCat
   ELSE
      !       no categories
      NCats = 0
   END IF

   IF (NCons >= 1) THEN
      !       handle conseratives

      !       process table-type cons-flag
      tbno = 6
      tbsb = 1
      nval = NCons
      CALL itable(tbno, tbsb, nval, UUnits, COnffg)

      !       process table-type cons-frac
      tbno = 7
      nval = 8
      DO tbsb = 1, NCons
         CALL rtable(tbno, tbsb, nval, UUnits, rval)
         DO i = 1, 5
            COnid(i, tbsb) = rval(i)
         END DO
         CQtyid(1, tbsb) = rval(6)
         CQtyid(2, tbsb) = rval(7)
         COnfrc(tbsb) = rval(8)

         !         check if monthly values needed
         !           monthly fraction must be read
         IF (COnffg(tbsb) >= 1) CALL mdatbl(COnffg(tbsb), COnfrm(1, tbsb), retcod)
      END DO
   END IF

   !     process table-type heat-flag
   tbno = 8
   tbsb = 1
   nval = 1
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   HTffg = ival(1)

   !     process table-type heat-frac
   tbno = 9
   tbsb = 1
   nval = 1
   CALL rtable(tbno, tbsb, nval, UUnits, rval)
   HTfrc = rval(1)

   !     check if monthly values needed
   !       monthly fraction must be read
   IF (HTffg >= 1) CALL mdatbl(HTffg, HTfrm, retcod)

   !     process table-type sed-flag
   tbno = 10
   tbsb = 1
   nval = 3
   CALL itable(tbno, tbsb, nval, UUnits, SEdffg)

   !     process table-type sed-frac
   tbno = 11
   tbsb = 1
   nval = 3
   CALL rtable(tbno, tbsb, nval, UUnits, SEdfrc)

   !     check if monthly values needed
   DO i = 1, 3
      !         monthly fraction must be read
      IF (SEdffg(i) >= 1) CALL mdatbl(SEdffg(i), SEdfrm(1, i), retcod)
   END DO

   IF (NGqual >= 1) THEN
      !       handle quals

      !       process table-type gq-flag
      tbno = 12
      tbsb = 1
      nval = NGqual * 4
      CALL itable(tbno, tbsb, nval, UUnits, GQffg)

      !       process table-type gq-frac
      tbno = 13
      nval = 11
      DO tbsb = 1, NGqual
         CALL rtable(tbno, tbsb, nval, UUnits, rval)
         DO i = 1, 5
            GQid(i, tbsb) = rval(i)
         END DO
         GQtyid(1, tbsb) = rval(6)
         GQtyid(2, tbsb) = rval(7)
         GQdfrc(tbsb) = rval(8)

         !         check if monthly values needed
         n = (tbsb - 1) * 4 + 1
         !           monthly fraction must be read
         IF (GQffg(n) >= 1) CALL mdatbl(GQffg(n), GQdfrm(1, tbsb), retcod)
         DO i = 1, 3
            GQsfrc(i, tbsb) = rval(i + 8)

            !           check if monthly values needed
            n = (tbsb - 1) * 4 + i + 1
            !             monthly fraction must be read
            IF (GQffg(n) >= 1) CALL mdatbl(GQffg(n), GQsfrm(1, i, tbsb), retcod)
         END DO
      END DO
   END IF

   !     process table-type oxy-flag
   tbno = 14
   tbsb = 1
   nval = 2
   CALL itable(tbno, tbsb, nval, UUnits, OXffg)

   !     process table-type oxy-frac
   tbno = 15
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, OXfrc)

   !     check if monthly values needed
   DO i = 1, 2
      !         monthly fraction must be read
      IF (OXffg(i) >= 1) CALL mdatbl(OXffg(i), OXfrm(1, i), retcod)
   END DO

   !     process table-type nut-flag
   tbno = 16
   tbsb = 1
   nval = 10
   CALL itable(tbno, tbsb, nval, UUnits, NUtffg)

   !     process table-type dnut-frac
   tbno = 17
   tbsb = 1
   nval = 4
   CALL rtable(tbno, tbsb, nval, UUnits, DNufrc)

   !     check if monthly values needed
   DO i = 1, 4
      !         monthly fraction must be read
      IF (NUtffg(i) >= 1) CALL mdatbl(NUtffg(i), DNufrm(1, i), retcod)
   END DO

   !     process table-type adsnut-frac
   tbno = 18
   tbsb = 1
   nval = 6
   CALL rtable(tbno, tbsb, nval, UUnits, SNufrc)
   DO i = 1, 2
      DO j = 1, 3

         !         check if monthly values needed
         n = (i - 1) * 3 + j + 4
         !           monthly fraction must be read
         IF (NUtffg(n) >= 1) CALL mdatbl(NUtffg(n), SNufrm(1, j, i), retcod)
      END DO
   END DO

   !     process table-type plank-flag
   tbno = 19
   tbsb = 1
   nval = 5
   CALL itable(tbno, tbsb, nval, UUnits, PLkffg)

   !     process table-type plank-frac
   tbno = 20
   tbsb = 1
   nval = 5
   CALL rtable(tbno, tbsb, nval, UUnits, PLkfrc)

   !     check if monthly values needed
   DO i = 1, 5
      !         monthly fraction must be read
      IF (PLkffg(i) >= 1) CALL mdatbl(PLkffg(i), PLkfrm(1, i), retcod)
   END DO

   !     process table-type ph-flag
   tbno = 21
   tbsb = 1
   nval = 2
   CALL itable(tbno, tbsb, nval, UUnits, PHffg)

   !     process table-type ph-frac
   tbno = 22
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, PHfrc)

   !     check if monthly values needed
   DO i = 1, 2
      !         monthly fraction must be read
      IF (PHffg(i) >= 1) CALL mdatbl(PHffg(i), PHfrm(1, i), retcod)
   END DO

   !     process table-type acid-flag
   tbno = 23
   tbsb = 1
   nval = 8
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   NAcid = ival(1)
   DO i = 1, NAcid
      ACiffg(i) = ival(i + 1)
   END DO

   !     process table-type acid-frac
   tbno = 24
   tbsb = 1
   nval = NAcid
   CALL rtable(tbno, tbsb, nval, UUnits, ACifrc)

   !     check if monthly values needed
   DO i = 1, NAcid
      !         monthly fraction must be read
      IF (ACiffg(i) >= 1) CALL mdatbl(ACiffg(i), ACifrm(1, i), retcod)
   END DO

   !     set flux accumulators to zero
   DO lev = 2, 5
      CALL bmprst(lev)
   END DO

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      !       done processing message
      WRITE(MEssu, 99002) BMpno
      99002 FORMAT(/, " FINISHED PROCESSING BMP GENERATOR NO. ", i4, /, " ", 132("+"))
   END IF

END SUBROUTINE pbmprc


SUBROUTINE bmprac(Stivl, Width)
   USE hspf_scratch_cbmpr, ONLY: &
         aciffg, &
         acifrc, &
         acifrm, &
         bmpno, &
         bmppfg, &
         civlfp, &
         civol, &
         conffg, &
         confrc, &
         confrm, &
         crmvol, &
         crovol, &
         datim, &
         day, &
         dayfg, &
         delt, &
         dnufrc, &
         dnufrm, &
         edayfg, &
         emonfg, &
         epyrfg, &
         gqdfrc, &
         gqdfrm, &
         gqffg, &
         gqsfrc, &
         gqsfrm, &
         hrfg, &
         htffg, &
         htfrc, &
         htfrm, &
         iacid, &
         iacidx, &
         icnfp, &
         icon, &
         idnut, &
         idnutx, &
         idqal, &
         idqfp, &
         iheat, &
         ihtfp, &
         iox, &
         ioxfp, &
         iph, &
         iphfp, &
         iplk, &
         iplkfp, &
         ised, &
         isedfp, &
         isnut, &
         isnutx, &
         isqal, &
         isqfp, &
         ivl, &
         ivl1, &
         ivol, &
         ivolfp, &
         messu, &
         mon, &
         msgfl, &
         nacid, &
         ncats, &
         ncons, &
         nday, &
         ndays, &
         ngqual, &
         nutffg, &
         nxtmon, &
         oxffg, &
         oxfrc, &
         oxfrm, &
         pflag, &
         phffg, &
         phfrc, &
         phfrm, &
         pivl, &
         pivlno, &
         plkffg, &
         plkfrc, &
         plkfrm, &
         pyrend, &
         rmacid, &
         rmcon, &
         rmdnut, &
         rmdqal, &
         rmheat, &
         rmox, &
         rmph, &
         rmplk, &
         rmsed, &
         rmsnut, &
         rmsqal, &
         rmvol, &
         roacid, &
         rocon, &
         rodnut, &
         rodqal, &
         roheat, &
         roox, &
         roph, &
         roplk, &
         rosed, &
         rosnut, &
         rosqal, &
         rovol, &
         sedffg, &
         sedfrc, &
         sedfrm, &
         snufrc, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         stfg, &
         volffg, &
         volfrc, &
         volfrm
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform reductions in fluxes due to implementation of BMPs

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - of inpad
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: actfg, i, idelt, j, n

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"BMPRAC"/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, bbarot, bprint, specl, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))
   PIvlno = 0

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1
      SPivl = SPivl + 1

      !       increment date/time
      CALL addtim(idelt, NDay, PIvl, PYrend, DAtim, PIvlno, NDays, NXtmon, HRfg, DAyfg, EDayfg, &
            & EMonfg, EPyrfg)
      IF (STfg == 1) THEN
         !         first interval of run
         STfg = 0
         HRfg = 1
         DAyfg = 1

         !         set overall print flag according to sections with input t.s.

         !         initialize to no output
         BMppfg = 6

         IF (NCats > 0) THEN
            !           check flow with categories
            actfg = 0
            DO i = 1, NCats
               IF (CIvlfp(i) >= 1) THEN
                  BMppfg = min0(BMppfg, PFlag(1))
                  actfg = 1
               END IF
            END DO
            IF (actfg == 0) PFlag(1) = 6
            !           check flow without categories
         ELSE IF (IVolfp >= 1) THEN
            BMppfg = min0(BMppfg, PFlag(1))
         ELSE
            PFlag(1) = 6
         END IF

         !         check conservatives
         actfg = 0
         DO i = 1, NCons
            IF (ICnfp(1) >= 1) THEN
               BMppfg = min0(BMppfg, PFlag(2))
               actfg = 1
            END IF
         END DO
         IF (actfg == 0) PFlag(2) = 6

         !         check heat
         IF (IHtfp >= 1) THEN
            BMppfg = min0(BMppfg, PFlag(3))
         ELSE
            PFlag(3) = 6
         END IF

         !         check sediment fractions
         IF ((ISedfp(1) >= 1) .OR. (ISedfp(2) >= 1) .OR. (ISedfp(3) >= 1)) THEN
            BMppfg = min0(BMppfg, PFlag(4))
         ELSE
            PFlag(4) = 6
         END IF

         !         check each qual, dissolved and adsorbed to sediment fractions
         actfg = 0
         DO i = 1, NGqual
            IF ((ISqfp(1, i) >= 1) .OR. (ISqfp(2, i) >= 1) .OR. (ISqfp(3, i) >= 1) .OR. (IDqfp(i) &
                  >= 1)) &
                  & THEN
               BMppfg = min0(BMppfg, PFlag(5))
               actfg = 1
            END IF
         END DO
         IF (actfg == 0) PFlag(5) = 6

         !         check oxygen components
         IF ((IOxfp(1) >= 1) .OR. (IOxfp(2) >= 1)) THEN
            BMppfg = min0(BMppfg, PFlag(6))
         ELSE
            PFlag(6) = 6
         END IF

         !         check nutrients
         IF ((IDnutx(1) >= 1) .OR. (IDnutx(2) >= 1) .OR. (IDnutx(3) >= 1) .OR. (IDnutx(4) >= 1) &
               .OR. &
               & (ISnutx(1, 1) >= 1) .OR. (ISnutx(1, 2) >= 1) .OR. (ISnutx(2, 1) >= 1) .OR. (ISnutx&
               (2, 2) >= 1) &
               & .OR. (ISnutx(3, 1) >= 1) .OR. (ISnutx(3, 2) >= 1)) THEN
            BMppfg = min0(BMppfg, PFlag(7))
         ELSE
            PFlag(7) = 6
         END IF

         !         check plankton components
         IF ((IPlkfp(1) >= 1) .OR. (IPlkfp(2) >= 1) .OR. (IPlkfp(3) >= 1) .OR. (IPlkfp(4) >= 1) &
               .OR. &
               & (IPlkfp(5) >= 1)) THEN
            BMppfg = min0(BMppfg, PFlag(8))
         ELSE
            PFlag(8) = 6
         END IF

         !         check inorganic carbon components
         IF ((IPhfp(1) >= 1) .OR. (IPhfp(2) >= 1)) THEN
            BMppfg = min0(BMppfg, PFlag(9))
         ELSE
            PFlag(9) = 6
         END IF

         !         check each acid mine drainage component
         actfg = 0
         DO i = 1, NAcid
            IF (IAcidx(1) >= 1) THEN
               BMppfg = min0(BMppfg, PFlag(10))
               actfg = 1
            END IF
         END DO
         IF (actfg == 0) PFlag(10) = 6
      END IF

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, BMpno, SPaknd, SPopno, DAtim, MEssu, &
            & MSgfl, SPivl, SPout, SPnund, SPafp)

      !       perform removals

      !         it is the first interval of the day and
      !         the fraction is allowed to vary throughout the year
      !         interpolate for the daily value
      IF ((DAyfg == 1) .AND. (VOlffg >= 1)) VOlfrc = dayval(VOlfrm(MOn), VOlfrm(NXtmon), DAy, NDays)
      IF (IVolfp >= 1) THEN
         !         flow
         IVol = PAd(IVolfp + IVl1)
         RMvol = IVol * VOlfrc
         ROvol = IVol - RMvol
      ELSE
         IVol = 0.0
         RMvol = 0.0
         ROvol = 0.0
      END IF

      DO i = 1, NCats
         IF (CIvlfp(i) >= 1) THEN
            !           this category
            CIvol(i) = PAd(CIvlfp(i) + IVl1)
            CRmvol(i) = CIvol(i) * VOlfrc
            CRovol(i) = CIvol(i) - CRmvol(i)
         ELSE
            CIvol(i) = 0.0
            CRmvol(i) = 0.0
            CRovol(i) = 0.0
         END IF
         IVol = IVol + CIvol(i)
         ROvol = ROvol + CRovol(i)
         RMvol = RMvol + CRmvol(i)
      END DO

      DO i = 1, NCons
         IF (ICnfp(i) >= 1) THEN
            !           this cons
            ICon(i) = PAd(ICnfp(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (COnffg(i) >= 1)) COnfrc(i) &
                  & = dayval(COnfrm(MOn, i), COnfrm(NXtmon, i), DAy, NDays)
            RMcon(i) = ICon(i) * COnfrc(i)
            ROcon(i) = ICon(i) - RMcon(i)
         ELSE
            ICon(i) = 0.0
            RMcon(i) = 0.0
            ROcon(i) = 0.0
         END IF
      END DO

      IF (IHtfp >= 1) THEN
         !         heat
         IHeat = PAd(IHtfp + IVl1)
         !           it is the first interval of the day and
         !           the fraction is allowed to vary throughout the year
         !           interpolate for the daily value
         IF ((DAyfg == 1) .AND. (HTffg >= 1)) HTfrc = dayval(HTfrm(MOn), HTfrm(NXtmon), DAy, NDays)
         RMheat = IHeat * HTfrc
         ROheat = IHeat - RMheat
      ELSE
         IHeat = 0.0
         RMheat = 0.0
         ROheat = 0.0
      END IF

      DO i = 1, 3
         IF (ISedfp(i) >= 1) THEN
            !           this sediment fraction
            ISed(i) = PAd(ISedfp(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (SEdffg(i) >= 1)) SEdfrc(i) &
                  & = dayval(SEdfrm(MOn, i), SEdfrm(NXtmon, i), DAy, NDays)
            RMsed(i) = ISed(i) * SEdfrc(i)
            ROsed(i) = ISed(i) - RMsed(i)
         ELSE
            ISed(i) = 0.0
            RMsed(i) = 0.0
            ROsed(i) = 0.0
         END IF
      END DO

      DO i = 1, NGqual
         IF (IDqfp(i) >= 1) THEN
            !           this qual
            IDqal(i) = PAd(IDqfp(i) + IVl1)
            n = (i - 1) * 4 + i
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (GQffg(n) >= 1)) GQdfrc(i) &
                  & = dayval(GQdfrm(MOn, i), GQdfrm(NXtmon, i), DAy, NDays)
            RMdqal(i) = IDqal(i) * GQdfrc(i)
            ROdqal(i) = IDqal(i) - RMdqal(i)
         ELSE
            IDqal(i) = 0.0
            RMdqal(i) = 0.0
            ROdqal(i) = 0.0
         END IF
         DO j = 1, 3
            IF (ISqfp(j, i) >= 1) THEN
               !             this qual on this fraction
               ISqal(j, i) = PAd(ISqfp(j, i) + IVl1)
               n = (i - 1) * 4 + j + 1
               !               it is the first interval of the day and
               !               the fraction is allowed to vary throughout the year
               !               interpolate for the daily value
               IF ((DAyfg == 1) .AND. (GQffg(n) >= 1)) GQsfrc(j, i) &
                     & = dayval(GQsfrm(MOn, j, i), GQsfrm(NXtmon, j, i), DAy, NDays)
               RMsqal(j, i) = ISqal(j, i) * GQsfrc(j, i)
               ROsqal(j, i) = ISqal(j, i) - RMsqal(j, i)
            ELSE
               ISqal(j, i) = 0.0
               RMsqal(j, i) = 0.0
               ROsqal(j, i) = 0.0
            END IF
         END DO
      END DO

      DO i = 1, 2
         IF (IOxfp(i) >= 1) THEN
            !           this oxygen component
            IOx(i) = PAd(IOxfp(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (OXffg(i) >= 1)) OXfrc(i) = dayval(OXfrm(MOn, i), &
                  OXfrm(NXtmon, i), &
                  & DAy, NDays)
            RMox(i) = IOx(i) * OXfrc(i)
            ROox(i) = IOx(i) - RMox(i)
         ELSE
            IOx(i) = 0.0
            RMox(i) = 0.0
            ROox(i) = 0.0
         END IF
      END DO

      DO i = 1, 4
         IF (IDnutx(i) >= 1) THEN
            !           this nutrient
            IDnut(i) = PAd(IDnutx(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (NUtffg(i) >= 1)) DNufrc(i) &
                  & = dayval(DNufrm(MOn, i), DNufrm(NXtmon, i), DAy, NDays)
            RMdnut(i) = IDnut(i) * DNufrc(i)
            ROdnut(i) = IDnut(i) - RMdnut(i)
         ELSE
            IDnut(i) = 0.0
            RMdnut(i) = 0.0
            ROdnut(i) = 0.0
         END IF
      END DO

      DO i = 1, 2
         DO j = 1, 3
            IF (ISnutx(j, i) >= 1) THEN
               !             this nutrient on this sediment fraction
               ISnut(j, i) = PAd(ISnutx(j, i) + IVl1)
               RMsnut(j, i) = ISnut(j, i) * SNufrc(j, i)
               ROsnut(j, i) = ISnut(j, i) - RMsnut(j, i)
            ELSE
               ISnut(j, i) = 0.0
               RMsnut(j, i) = 0.0
               ROsnut(j, i) = 0.0
            END IF
         END DO
      END DO

      DO i = 1, 5
         IF (IPlkfp(i) >= 1) THEN
            !           this plankton component
            IPlk(i) = PAd(IPlkfp(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (PLkffg(i) >= 1)) PLkfrc(i) &
                  & = dayval(PLkfrm(MOn, i), PLkfrm(NXtmon, i), DAy, NDays)
            RMplk(i) = IPlk(i) * PLkfrc(i)
            ROplk(i) = IPlk(i) - RMplk(i)
         ELSE
            IPlk(i) = 0.0
            RMplk(i) = 0.0
            ROplk(i) = 0.0
         END IF
      END DO

      DO i = 1, 2
         IF (IPhfp(i) >= 1) THEN
            !           this inorganic carbon component
            IPh(i) = PAd(IPhfp(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (PHffg(i) >= 1)) PHfrc(i) = dayval(PHfrm(MOn, i), &
                  PHfrm(NXtmon, i), &
                  & DAy, NDays)
            RMph(i) = IPh(i) * PHfrc(i)
            ROph(i) = IPh(i) - RMph(i)
         ELSE
            IPh(i) = 0.0
            RMph(i) = 0.0
            ROph(i) = 0.0
         END IF
      END DO

      DO i = 1, NAcid
         IF (IAcidx(i) >= 1) THEN
            !           this acid component
            IAcid(i) = PAd(IAcidx(i) + IVl1)
            !             it is the first interval of the day and
            !             the fraction is allowed to vary throughout the year
            !             interpolate for the daily value
            IF ((DAyfg == 1) .AND. (ACiffg(i) >= 1)) ACifrc(i) &
                  & = dayval(ACifrm(MOn, i), ACifrm(NXtmon, i), DAy, NDays)
            RMacid(i) = IAcid(i) * ACifrc(i)
            ROacid(i) = IAcid(i) - RMacid(i)
         ELSE
            IAcid(i) = 0.0
            RMacid(i) = 0.0
            ROacid(i) = 0.0
         END IF
      END DO

      !       output time series
      CALL bbarot

      !       handle flux accumulation, printout
      IF (BMppfg < 6) CALL bprint

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

END SUBROUTINE bmprac


SUBROUTINE bmprst(Lev)
   USE hspf_scratch_cbmpr, ONLY: &
         acif, &
         acof, &
         acrf, &
         cnif, &
         cnof, &
         cnrf, &
         dnuif, &
         dnuof, &
         dnurf, &
         gqdif, &
         gqdof, &
         gqdrf, &
         gqsif, &
         gqsof, &
         gqsrf, &
         htif, &
         htof, &
         htrf, &
         hyif, &
         hyifc, &
         hyof, &
         hyofc, &
         hyrf, &
         hyrfc, &
         mxcat, &
         oxif, &
         oxof, &
         oxrf, &
         phif, &
         phof, &
         phrf, &
         pkif, &
         pkof, &
         pkrf, &
         sdif, &
         sdof, &
         sdrf, &
         snuif, &
         snuof, &
         snurf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux accumulators and state variables used for printout.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i10, i2, i3, i4, i5, i6, i7, i9
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA r0, i2, i3, i4, i5, i6, i7, i9, i10/0.0, 2, 3, 4, 5, 6, 7, 9, 10/

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     inflow fluxes
   HYif(Lev) = r0
   CALL setvec(MXCAT, r0, HYifc(1, Lev))
   CALL setvec(i10, 0.0, CNif(1, Lev))
   HTif(Lev) = 0.0
   CALL setvec(i3, 0.0, SDif(1, Lev))
   CALL setvec(i3, 0.0, GQdif(1, Lev))
   CALL setvec(i9, 0.0, GQsif(1, 1, Lev))
   CALL setvec(i2, 0.0, OXif(1, Lev))
   CALL setvec(i4, 0.0, DNuif(1, Lev))
   CALL setvec(i6, 0.0, SNuif(1, 1, Lev))
   CALL setvec(i5, 0.0, PKif(1, Lev))
   CALL setvec(i2, 0.0, PHif(1, Lev))
   CALL setvec(i7, 0.0, ACif(1, Lev))

   !     outflow fluxes
   HYof(Lev) = r0
   CALL setvec(MXCAT, r0, HYofc(1, Lev))
   CALL setvec(i10, 0.0, CNof(1, Lev))
   HTof(Lev) = 0.0
   CALL setvec(i3, 0.0, SDof(1, Lev))
   CALL setvec(i3, 0.0, GQdof(1, Lev))
   CALL setvec(i9, 0.0, GQsof(1, 1, Lev))
   CALL setvec(i2, 0.0, OXof(1, Lev))
   CALL setvec(i4, 0.0, DNuof(1, Lev))
   CALL setvec(i6, 0.0, SNuof(1, 1, Lev))
   CALL setvec(i5, 0.0, PKof(1, Lev))
   CALL setvec(i2, 0.0, PHof(1, Lev))
   CALL setvec(i7, 0.0, ACof(1, Lev))

   !     removal fluxes
   HYrf(Lev) = r0
   CALL setvec(MXCAT, r0, HYrfc(1, Lev))
   CALL setvec(i10, 0.0, CNrf(1, Lev))
   HTrf(Lev) = 0.0
   CALL setvec(i3, 0.0, SDrf(1, Lev))
   CALL setvec(i3, 0.0, GQdrf(1, Lev))
   CALL setvec(i9, 0.0, GQsrf(1, 1, Lev))
   CALL setvec(i2, 0.0, OXrf(1, Lev))
   CALL setvec(i4, 0.0, DNurf(1, Lev))
   CALL setvec(i6, 0.0, SNurf(1, 1, Lev))
   CALL setvec(i5, 0.0, PKrf(1, Lev))
   CALL setvec(i2, 0.0, PHrf(1, Lev))
   CALL setvec(i7, 0.0, ACrf(1, Lev))

END SUBROUTINE bmprst


SUBROUTINE bbarot
   USE hspf_scratch_cbmpr, ONLY: &
         civol, &
         crmvfp, &
         crmvol, &
         crovfp, &
         crovol, &
         iacid, &
         icon, &
         idnut, &
         idqal, &
         iheat, &
         iox, &
         iph, &
         iplk, &
         ised, &
         isnut, &
         isqal, &
         ivl1, &
         ivol, &
         nacid, &
         ncats, &
         ncons, &
         ngqual, &
         rcacix, &
         rccnfp, &
         rccvfp, &
         rcdnux, &
         rcdqfp, &
         rchtfp, &
         rcoxfp, &
         rcphfp, &
         rcpkfp, &
         rcsdfp, &
         rcsnux, &
         rcsqfp, &
         rcvolx, &
         rmacid, &
         rmacix, &
         rmcnfp, &
         rmcon, &
         rmdnut, &
         rmdnux, &
         rmdqal, &
         rmdqfp, &
         rmheat, &
         rmhtfp, &
         rmox, &
         rmoxfp, &
         rmph, &
         rmphfp, &
         rmplk, &
         rmplkx, &
         rmsdfp, &
         rmsed, &
         rmsnut, &
         rmsnux, &
         rmsqal, &
         rmsqfp, &
         rmvfp, &
         rmvol, &
         roacid, &
         roacix, &
         rocnfp, &
         rocon, &
         rodnut, &
         rodnux, &
         rodqal, &
         rodqfp, &
         roheat, &
         rohtfp, &
         roox, &
         rooxfp, &
         roph, &
         rophfp, &
         roplk, &
         roplkx, &
         rosdfp, &
         rosed, &
         rosnut, &
         rosnux, &
         rosqal, &
         rosqfp, &
         rovfp, &
         rovol
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Place the current values of all bar-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     outflow fluxes
   IF (ROvfp >= 1) PAd(ROvfp + IVl1) = ROvol
   DO i = 1, NCats
      IF (CRovfp(i) >= 1) PAd(CRovfp(i) + IVl1) = CRovol(i)
   END DO
   DO i = 1, NCons
      IF (ROcnfp(i) >= 1) PAd(ROcnfp(i) + IVl1) = ROcon(i)
   END DO
   IF (ROhtfp >= 1) PAd(ROhtfp + IVl1) = ROheat
   DO i = 1, 3
      IF (ROsdfp(i) >= 1) PAd(ROsdfp(i) + IVl1) = ROsed(i)
   END DO
   DO i = 1, NGqual
      IF (ROdqfp(i) >= 1) PAd(ROdqfp(i) + IVl1) = ROdqal(i)
      DO j = 1, 3
         IF (ROsqfp(j, i) >= 1) PAd(ROsqfp(j, i) + IVl1) = ROsqal(j, i)
      END DO
   END DO
   DO i = 1, 2
      IF (ROoxfp(i) >= 1) PAd(ROoxfp(i) + IVl1) = ROox(i)
   END DO
   DO i = 1, 4
      IF (ROdnux(i) >= 1) PAd(ROdnux(i) + IVl1) = ROdnut(i)
   END DO
   DO i = 1, 2
      DO j = 1, 3
         IF (ROsnux(j, i) >= 1) PAd(ROsnux(j, i) + IVl1) = ROsnut(j, i)
      END DO
   END DO
   DO i = 1, 5
      IF (ROplkx(i) >= 1) PAd(ROplkx(i) + IVl1) = ROplk(i)
   END DO
   DO i = 1, 2
      IF (ROphfp(i) >= 1) PAd(ROphfp(i) + IVl1) = ROph(i)
   END DO
   DO i = 1, NAcid
      IF (ROacix(i) >= 1) PAd(ROacix(i) + IVl1) = ROacid(i)
   END DO

   !     removal fluxes
   IF (RMvfp >= 1) PAd(RMvfp + IVl1) = RMvol
   DO i = 1, NCats
      IF (CRmvfp(i) >= 1) PAd(CRmvfp(i) + IVl1) = CRmvol(i)
   END DO
   DO i = 1, NCons
      IF (RMcnfp(i) >= 1) PAd(RMcnfp(i) + IVl1) = RMcon(i)
   END DO
   IF (RMhtfp >= 1) PAd(RMhtfp + IVl1) = RMheat
   DO i = 1, 3
      IF (RMsdfp(i) >= 1) PAd(RMsdfp(i) + IVl1) = RMsed(i)
   END DO
   DO i = 1, NGqual
      IF (RMdqfp(i) >= 1) PAd(RMdqfp(i) + IVl1) = RMdqal(i)
      DO j = 1, 3
         IF (RMsqfp(j, i) >= 1) PAd(RMsqfp(j, i) + IVl1) = RMsqal(j, i)
      END DO
   END DO
   DO i = 1, 2
      IF (RMoxfp(i) >= 1) PAd(RMoxfp(i) + IVl1) = RMox(i)
   END DO
   DO i = 1, 4
      IF (RMdnux(i) >= 1) PAd(RMdnux(i) + IVl1) = RMdnut(i)
   END DO
   DO i = 1, 2
      DO j = 1, 3
         IF (RMsnux(j, i) >= 1) PAd(RMsnux(j, i) + IVl1) = RMsnut(j, i)
      END DO
   END DO
   DO i = 1, 5
      IF (RMplkx(i) >= 1) PAd(RMplkx(i) + IVl1) = RMplk(i)
   END DO
   DO i = 1, 2
      IF (RMphfp(i) >= 1) PAd(RMphfp(i) + IVl1) = RMph(i)
   END DO
   DO i = 1, NAcid
      IF (RMacix(i) >= 1) PAd(RMacix(i) + IVl1) = RMacid(i)
   END DO

   !     received fluxes
   IF (RCvolx >= 1) PAd(RCvolx + IVl1) = IVol
   DO i = 1, NCats
      IF (RCcvfp(i) >= 1) PAd(RCcvfp(i) + IVl1) = CIvol(i)
   END DO
   DO i = 1, NCons
      IF (RCcnfp(i) >= 1) PAd(RCcnfp(i) + IVl1) = ICon(i)
   END DO
   IF (RChtfp >= 1) PAd(RChtfp + IVl1) = IHeat
   DO i = 1, 3
      IF (RCsdfp(i) >= 1) PAd(RCsdfp(i) + IVl1) = ISed(i)
   END DO
   DO i = 1, NGqual
      IF (RCdqfp(i) >= 1) PAd(RCdqfp(i) + IVl1) = IDqal(i)
      DO j = 1, 3
         IF (RCsqfp(j, i) >= 1) PAd(RCsqfp(j, i) + IVl1) = ISqal(j, i)
      END DO
   END DO
   DO i = 1, 2
      IF (RCoxfp(i) >= 1) PAd(RCoxfp(i) + IVl1) = IOx(i)
   END DO
   DO i = 1, 4
      IF (RCdnux(i) >= 1) PAd(RCdnux(i) + IVl1) = IDnut(i)
   END DO
   DO i = 1, 2
      DO j = 1, 3
         IF (RCsnux(j, i) >= 1) PAd(RCsnux(j, i) + IVl1) = ISnut(j, i)
      END DO
   END DO
   DO i = 1, 5
      IF (RCpkfp(i) >= 1) PAd(RCpkfp(i) + IVl1) = IPlk(i)
   END DO
   DO i = 1, 2
      IF (RCphfp(i) >= 1) PAd(RCphfp(i) + IVl1) = IPh(i)
   END DO
   DO i = 1, NAcid
      IF (RCacix(i) >= 1) PAd(RCacix(i) + IVl1) = IAcid(i)
   END DO

END SUBROUTINE bbarot


SUBROUTINE bmpacc(Frmrow, Torow)
   USE hspf_scratch_cbmpr, ONLY: &
         acif, &
         acof, &
         acrf, &
         cnif, &
         cnof, &
         cnrf, &
         dnuif, &
         dnuof, &
         dnurf, &
         gqdif, &
         gqdof, &
         gqdrf, &
         gqsif, &
         gqsof, &
         gqsrf, &
         htif, &
         htof, &
         htrf, &
         hyif, &
         hyifc, &
         hyof, &
         hyofc, &
         hyrf, &
         hyrfc, &
         mxcat, &
         nacid, &
         ncats, &
         ncons, &
         ngqual, &
         oxif, &
         oxof, &
         oxrf, &
         phif, &
         phof, &
         phrf, &
         pkif, &
         pkof, &
         pkrf, &
         sdif, &
         sdof, &
         sdrf, &
         snuif, &
         snuof, &
         snurf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for printout.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i2, i3, i4, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i2, i3, i4, i5/2, 3, 4, 5/

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     inflow fluxes
   HYif(Torow) = HYif(Torow) + HYif(Frmrow)
   !       category inflow
   IF (NCats > 0) CALL accvec(MXCAT, HYifc(1, Frmrow), HYifc(1, Torow))
   CALL accvec(NCons, CNif(1, Frmrow), CNif(1, Torow))
   HTif(Torow) = HTif(Torow) + HTif(Frmrow)
   CALL accvec(i3, SDif(1, Frmrow), SDif(1, Torow))
   IF (NGqual >= 1) THEN
      CALL accvec(NGqual, GQdif(1, Frmrow), GQdif(1, Torow))
      DO i = 1, NGqual
         CALL accvec(i3, GQsif(1, i, Frmrow), GQsif(1, i, Torow))
      END DO
   END IF
   CALL accvec(i2, OXif(1, Frmrow), OXif(1, Torow))
   CALL accvec(i4, DNuif(1, Frmrow), DNuif(1, Torow))
   DO i = 1, 2
      CALL accvec(i3, SNuif(1, i, Frmrow), SNuif(1, i, Torow))
   END DO
   CALL accvec(i5, PKif(1, Frmrow), PKif(1, Torow))
   CALL accvec(i2, PHif(1, Frmrow), PHif(1, Torow))
   IF (NAcid >= 1) CALL accvec(NAcid, ACif(1, Frmrow), ACif(1, Torow))

   !     outflow fluxes
   HYof(Torow) = HYof(Torow) + HYof(Frmrow)
   !       category inflow
   IF (NCats > 0) CALL accvec(MXCAT, HYofc(1, Frmrow), HYofc(1, Torow))
   CALL accvec(NCons, CNof(1, Frmrow), CNof(1, Torow))
   HTof(Torow) = HTof(Torow) + HTof(Frmrow)
   CALL accvec(i3, SDof(1, Frmrow), SDof(1, Torow))
   IF (NGqual >= 1) THEN
      CALL accvec(NGqual, GQdof(1, Frmrow), GQdof(1, Torow))
      DO i = 1, NGqual
         CALL accvec(i3, GQsof(1, i, Frmrow), GQsof(1, i, Torow))
      END DO
   END IF
   CALL accvec(i2, OXof(1, Frmrow), OXof(1, Torow))
   CALL accvec(i4, DNuof(1, Frmrow), DNuof(1, Torow))
   DO i = 1, 2
      CALL accvec(i3, SNuof(1, i, Frmrow), SNuof(1, i, Torow))
   END DO
   CALL accvec(i5, PKof(1, Frmrow), PKof(1, Torow))
   CALL accvec(i2, PHof(1, Frmrow), PHof(1, Torow))
   IF (NAcid >= 1) CALL accvec(NAcid, ACof(1, Frmrow), ACof(1, Torow))

   !     removal fluxes
   HYrf(Torow) = HYrf(Torow) + HYrf(Frmrow)
   !       category inflow
   IF (NCats > 0) CALL accvec(MXCAT, HYrfc(1, Frmrow), HYrfc(1, Torow))
   CALL accvec(NCons, CNrf(1, Frmrow), CNrf(1, Torow))
   HTrf(Torow) = HTrf(Torow) + HTrf(Frmrow)
   CALL accvec(i3, SDrf(1, Frmrow), SDrf(1, Torow))
   IF (NGqual >= 1) THEN
      CALL accvec(NGqual, GQdrf(1, Frmrow), GQdrf(1, Torow))
      DO i = 1, NGqual
         CALL accvec(i3, GQsrf(1, i, Frmrow), GQsrf(1, i, Torow))
      END DO
   END IF
   CALL accvec(i2, OXrf(1, Frmrow), OXrf(1, Torow))
   CALL accvec(i4, DNurf(1, Frmrow), DNurf(1, Torow))
   DO i = 1, 2
      CALL accvec(i3, SNurf(1, i, Frmrow), SNurf(1, i, Torow))
   END DO
   CALL accvec(i5, PKrf(1, Frmrow), PKrf(1, Torow))
   CALL accvec(i2, PHrf(1, Frmrow), PHrf(1, Torow))
   IF (NAcid >= 1) CALL accvec(NAcid, ACrf(1, Frmrow), ACrf(1, Torow))

END SUBROUTINE bmpacc


SUBROUTINE bmpprt(Unitfg, Lev, Printu, Binu)
   USE hspf_category_state, ONLY: &
         catnam
   USE hspf_scratch_cbmpr, ONLY: &
         acif, &
         acof, &
         acrf, &
         bflag, &
         bmpno, &
         bunit, &
         cnif, &
         cnof, &
         cnrf, &
         conid, &
         cqtyid, &
         datim, &
         dnuif, &
         dnuof, &
         dnurf, &
         gqdif, &
         gqdof, &
         gqdrf, &
         gqid, &
         gqsif, &
         gqsof, &
         gqsrf, &
         gqtyid, &
         htif, &
         htof, &
         htrf, &
         hyif, &
         hyifc, &
         hyof, &
         hyofc, &
         hyrf, &
         hyrfc, &
         icnfp, &
         idnutx, &
         idqfp, &
         ioxfp, &
         iphfp, &
         iplkfp, &
         isnutx, &
         isqfp, &
         mxcat, &
         nacid, &
         ncats, &
         ncons, &
         ngqual, &
         oxif, &
         oxof, &
         oxrf, &
         pflag, &
         phif, &
         phof, &
         phrf, &
         pkif, &
         pkof, &
         pkrf, &
         sdif, &
         sdof, &
         sdrf, &
         snuif, &
         snuof, &
         snurf, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform printout for module BMPRAC.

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +
   REAL, DIMENSION(2, 2), SAVE :: hfact, mfact, sfact, vfact
   CHARACTER(8), DIMENSION(2), SAVE :: hunit, munit, sunit, vunit
   CHARACTER(5), DIMENSION(4), SAVE :: nutnam
   CHARACTER(4), DIMENSION(3), SAVE :: sdsize

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, j
   REAL, DIMENSION((3 * MXCAT) + 123 + (12 * 3)) :: aprint
   CHARACTER(256), ALLOCATABLE, DIMENSION(:) :: chead
   INTEGER, DIMENSION((3 * MXCAT) + 123 + (12 * 3)) :: clen
   CHARACTER(12), DIMENSION(7) :: cnames
   CHARACTER(20) :: conname
   INTEGER, DIMENSION(5) :: exdat
   REAL :: piflux, poflux, prflux

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA vfact/1.0, 8.1071E+2, 1.2335E-3, 1.0/
   DATA hfact/1.0, 3.969, 0.2520, 1.0/
   DATA sfact/1.0, 1.1025, 0.9070, 1.0/
   DATA mfact/1.0, 2.205, 0.4536, 1.0/
   DATA sdsize/"SAND", "SILT", "CLAY"/
   DATA nutnam/"NO3-N", "TAM-N", "NO2-N", "PO4-P"/
   DATA vunit/"   AC-FT", "    MM^3"/
   DATA hunit/"     BTU", "    KCAL"/
   DATA sunit/"    TONS", "  TONNES"/
   DATA munit/"     LBS", "      KG"/

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate

   !     + + + HISTORY + + +
   !     2014  PBD added binary output

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   ALLOCATE(chead((3 * MXCAT) + 123 + (12 * 3)))

   acnt = 0

   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, /, " CONSTITUENT", 34X, "INFLOW", 5X, "OUTFLOW", 5X, "REMOVAL")
   END IF

   !     total flow
   piflux = HYif(Lev) * vfact(UUnits, Unitfg)
   poflux = HYof(Lev) * vfact(UUnits, Unitfg)
   prflux = HYrf(Lev) * vfact(UUnits, Unitfg)

   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      !       printout flow results
      IF (NCats <= 0) THEN
         WRITE(Printu, 99002) vunit(Unitfg), piflux, poflux, prflux
         99002 FORMAT(/, 2X, "FLOW (", a8, ")", 23X, 3(1PG12.3))
      ELSE
         WRITE(Printu, 99003) vunit(Unitfg)
         99003 FORMAT(/, 2X, "FLOW (", a8, ")")
         WRITE(Printu, 99004) piflux, poflux, prflux
         99004 FORMAT(4X, "TOTAL", 31X, 3(1PG12.3))
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      !       binary flow results
      acnt = acnt + 1
      aprint(acnt) = piflux
      chead(acnt) = "IVOL"
      clen(acnt) = 4
      acnt = acnt + 1
      aprint(acnt) = poflux
      chead(acnt) = "ROVOL"
      clen(acnt) = 5
      acnt = acnt + 1
      aprint(acnt) = prflux
      chead(acnt) = "RMVOL"
      clen(acnt) = 5
   END IF

   !     flow results by category
   DO i = 1, NCats
      piflux = HYifc(i, Lev) * vfact(UUnits, Unitfg)
      poflux = HYofc(i, Lev) * vfact(UUnits, Unitfg)
      prflux = HYrfc(i, Lev) * vfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         WRITE(Printu, 99005) CAtnam(i), piflux, poflux, prflux
         99005 FORMAT(6X, a16, 18X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "CIVOL" // CAtnam(i)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "CROVOL" // CAtnam(i)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "CRMVOL" // CAtnam(i)
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END DO

   !     printout conservative results
   IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
      WRITE(Printu, 99007)
      99007 FORMAT(/, 2X, "CONSERVATIVES")
   END IF
   DO i = 1, NCons
      IF (ICnfp(i) >= 1) THEN
         WRITE(conname, 99006)(COnid(j, i), j = 1, 5)
         conname = adjustl(conname)
         piflux = CNif(i, Lev)
         poflux = CNof(i, Lev)
         prflux = CNrf(i, Lev)
         IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
            WRITE(Printu, 99008)(COnid(j, i), j = 1, 5), (CQtyid(j, i), j = 1, 2), piflux, poflux, &
                  & prflux
            99008 FORMAT(4X, 5A4, " (", 2A4, ")", 5X, 3(1PG12.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = piflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ICON"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = poflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ROCON"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = prflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-RMCON"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF
   END DO

   !     printout heat results
   piflux = HTif(Lev) * hfact(UUnits, Unitfg)
   poflux = HTof(Lev) * hfact(UUnits, Unitfg)
   prflux = HTrf(Lev) * hfact(UUnits, Unitfg)
   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99009) hunit(Unitfg), piflux, poflux, prflux
      99009 FORMAT(/, 2X, "HEAT (", a8, ")", 23X, 3(1PG12.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
      !       binary heat results
      acnt = acnt + 1
      aprint(acnt) = piflux
      chead(acnt) = "IHEAT"
      clen(acnt) = 5
      acnt = acnt + 1
      aprint(acnt) = poflux
      chead(acnt) = "ROHEAT"
      clen(acnt) = 6
      acnt = acnt + 1
      aprint(acnt) = prflux
      chead(acnt) = "RMHEAT"
      clen(acnt) = 6
   END IF

   !     printout sediment results
   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      WRITE(Printu, 99010) sunit(Unitfg)
      99010 FORMAT(/, 2X, "SEDIMENT (", a8, ")")
   END IF
   DO i = 1, 3
      piflux = SDif(i, Lev) * sfact(UUnits, Unitfg)
      poflux = SDof(i, Lev) * sfact(UUnits, Unitfg)
      prflux = SDrf(i, Lev) * sfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99011) sdsize(i), piflux, poflux, prflux
         99011 FORMAT(4X, a4, 32X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         !           binary sediment results
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "ISED-" // sdsize(i)
         clen(acnt) = 9
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ROSED-" // sdsize(i)
         clen(acnt) = 10
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "RMSED-" // sdsize(i)
         clen(acnt) = 10
      END IF
   END DO

   !     printout general qual results
   IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
      WRITE(Printu, 99012)
      99012 FORMAT(/, 2X, "GENERAL QUALITY")
   END IF
   DO i = 1, NGqual
      IF ((ISqfp(1, i) >= 1) .OR. (ISqfp(2, i) >= 1) .OR. (ISqfp(3, i) >= 1) .OR. (IDqfp(i) >= 1)) &
            THEN
         !           dissolved
         WRITE(conname, 99006)(GQid(j, i), j = 1, 5)
         conname = adjustl(conname)
         IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
            WRITE(Printu, 99013)(GQid(j, i), j = 1, 5), (GQtyid(j, i), j = 1, 2)
            99013 FORMAT(4X, 5A4, " (", 2A4, ")")
         END IF
         piflux = GQdif(i, Lev)
         poflux = GQdof(i, Lev)
         prflux = GQdrf(i, Lev)
         IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
            WRITE(Printu, 99014) piflux, poflux, prflux
            99014 FORMAT(6X, "DISSOLVED", 25X, 3(1PG12.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = piflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-IDQAL"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = poflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-RODQAL"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = prflux
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-RMDQAL"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         DO j = 1, 3
            piflux = GQsif(j, i, Lev)
            poflux = GQsof(j, i, Lev)
            prflux = GQsrf(j, i, Lev)
            IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
               WRITE(Printu, 99015) sdsize(j), piflux, poflux, prflux
               99015 FORMAT(6X, "ADSORBED TO ", a4, 18X, 3(1PG12.3))
            END IF
            IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
               acnt = acnt + 1
               aprint(acnt) = piflux
               chead(acnt) = trim(conname) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-ISQAL"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = poflux
               chead(acnt) = trim(conname) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-ROSQAL"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = prflux
               chead(acnt) = trim(conname) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-RMSQAL"
               clen(acnt) = len_trim(chead(acnt))
            END IF
         END DO
      END IF
   END DO

   !     printout oxygen results
   IF (IOxfp(1) >= 1) THEN
      !       dissolved oxygen
      piflux = OXif(1, Lev) * mfact(UUnits, Unitfg)
      poflux = OXof(1, Lev) * mfact(UUnits, Unitfg)
      prflux = OXrf(1, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99016) munit(Unitfg), piflux, poflux, prflux
         99016 FORMAT(/, 2X, "DISSOLVED OXYGEN (", a8, ")", 11X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "IOX-DO"
         clen(acnt) = 6
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ROOX-DO"
         clen(acnt) = 7
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "RMOX-DO"
         clen(acnt) = 7
      END IF
   END IF

   IF (IOxfp(2) >= 1) THEN
      !       bod
      piflux = OXif(2, Lev) * mfact(UUnits, Unitfg)
      poflux = OXof(2, Lev) * mfact(UUnits, Unitfg)
      prflux = OXrf(2, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99017) munit(Unitfg), piflux, poflux, prflux
         99017 FORMAT(/, 2X, "BIOCHEMICAL OXYGEN DEMAND (", a8, ")", 2X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "IOX-BOD"
         clen(acnt) = 7
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ROOX-BOD"
         clen(acnt) = 8
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "RMOX-BOD"
         clen(acnt) = 8
      END IF
   END IF

   !     printout nutrient results
   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99018) munit(Unitfg)
      99018 FORMAT(/, 2X, "NUTRIENTS (", a8, ")")
   END IF
   !     dissolved
   DO i = 1, 4
      IF (IDnutx(i) >= 1) THEN
         piflux = DNuif(i, Lev) * mfact(UUnits, Unitfg)
         poflux = DNuof(i, Lev) * mfact(UUnits, Unitfg)
         prflux = DNurf(i, Lev) * mfact(UUnits, Unitfg)
         IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
            WRITE(Printu, 99019) nutnam(i), piflux, poflux, prflux
            99019 FORMAT(4X, "DISSOLVED ", a5, 21X, 3(1PG12.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = piflux
            chead(acnt) = nutnam(i)
            chead(acnt) = trim(chead(acnt)) // "-IDNUT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = poflux
            chead(acnt) = nutnam(i)
            chead(acnt) = trim(chead(acnt)) // "-RODNUT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = prflux
            chead(acnt) = nutnam(i)
            chead(acnt) = trim(chead(acnt)) // "-RMDNUT"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF
   END DO
   DO i = 1, 2
      IF ((ISnutx(1, i) >= 1) .OR. (ISnutx(2, i) >= 1) .OR. (ISnutx(3, i) >= 1)) THEN
         DO j = 1, 3
            piflux = SNuif(j, i, Lev) * mfact(UUnits, Unitfg)
            poflux = SNuof(j, i, Lev) * mfact(UUnits, Unitfg)
            prflux = SNurf(j, i, Lev) * mfact(UUnits, Unitfg)
            IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
               WRITE(Printu, 99020) nutnam(2 * i), sdsize(j), piflux, poflux, prflux
               99020 FORMAT(4X, a5, " ADSORBED TO ", a4, 14X, 3(1PG12.3))
            END IF
            IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
               acnt = acnt + 1
               aprint(acnt) = piflux
               chead(acnt) = trim(nutnam(2 * i)) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-ISNUT"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = poflux
               chead(acnt) = trim(nutnam(2 * i)) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-ROSNUT"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = prflux
               chead(acnt) = trim(nutnam(2 * i)) // "-" // sdsize(j)
               chead(acnt) = trim(chead(acnt)) // "-RMSNUT"
               clen(acnt) = len_trim(chead(acnt))
            END IF
         END DO
      END IF
   END DO

   !     printout plankton results
   IF (IPlkfp(1) >= 1) THEN
      !       phytoplankton
      piflux = PKif(1, Lev) * mfact(UUnits, Unitfg)
      poflux = PKof(1, Lev) * mfact(UUnits, Unitfg)
      prflux = PKrf(1, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99021) munit(Unitfg), piflux, poflux, prflux
         99021 FORMAT(/, 2X, "PHYTOPLANKTON (", a8, ")", 14X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "PHYTO-IPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "PHYTO-ROPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "PHYTO-RMPLK"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   IF (IPlkfp(2) >= 1) THEN
      !       zooplankton
      piflux = PKif(2, Lev) * mfact(UUnits, Unitfg)
      poflux = PKof(2, Lev) * mfact(UUnits, Unitfg)
      prflux = PKrf(2, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99022) munit(Unitfg), piflux, poflux, prflux
         99022 FORMAT(/, 2X, "ZOOPLANKTON (", a8, ")", 16X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "ZOO-IPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ZOO-ROPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "ZOO-RMPLK"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   IF (IPlkfp(3) >= 1) THEN
      !       organic n
      piflux = PKif(3, Lev) * mfact(UUnits, Unitfg)
      poflux = PKof(3, Lev) * mfact(UUnits, Unitfg)
      prflux = PKrf(3, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99023) munit(Unitfg), piflux, poflux, prflux
         99023 FORMAT(/, 2X, "ORGANIC N (", a8, ")", 18X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "ORN-IPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ORN-ROPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "ORN-RMPLK"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   IF (IPlkfp(4) >= 1) THEN
      !       organic p
      piflux = PKif(4, Lev) * mfact(UUnits, Unitfg)
      poflux = PKof(4, Lev) * mfact(UUnits, Unitfg)
      prflux = PKrf(4, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99024) munit(Unitfg), piflux, poflux, prflux
         99024 FORMAT(/, 2X, "ORGANIC P (", a8, ")", 18X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "ORP-IPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ORP-ROPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "ORP-RMPLK"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   IF (IPlkfp(5) >= 1) THEN
      !       organic c
      piflux = PKif(5, Lev) * mfact(UUnits, Unitfg)
      poflux = PKof(5, Lev) * mfact(UUnits, Unitfg)
      prflux = PKrf(5, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99025) munit(Unitfg), piflux, poflux, prflux
         99025 FORMAT(/, 2X, "ORGANIC C (", a8, ")", 18X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "ORC-IPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "ORC-ROPLK"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "ORC-RMPLK"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   !     printout inorganic carbon results
   IF (IPhfp(1) >= 1) THEN
      !       total inorganic carbon
      piflux = PHif(1, Lev) * mfact(UUnits, Unitfg)
      poflux = PHof(1, Lev) * mfact(UUnits, Unitfg)
      prflux = PHrf(1, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99026) munit(Unitfg), piflux, poflux, prflux
         99026 FORMAT(/, 2X, "TOTAL INORGANIC C (", a8, ")", 10X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "TIC-IPH"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "TIC-ROPH"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "TIC-RMPH"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF
   IF (IPhfp(2) >= 1) THEN
      !       dissolved co2
      piflux = PHif(2, Lev) * mfact(UUnits, Unitfg)
      poflux = PHof(2, Lev) * mfact(UUnits, Unitfg)
      prflux = PHrf(2, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99027) munit(Unitfg), piflux, poflux, prflux
         99027 FORMAT(/, 2X, "DISSOLVED CO2 (", a8, ")", 14X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = "CO2-IPH"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = "CO2-ROPH"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = "CO2-RMPH"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   !     printout acid mine results
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99028) munit(Unitfg)
      99028 FORMAT(/, 2X, "ACID MINE DRAINAGE CHEMICALS (", a8, ")")
   END IF
   cnames(1) = "TOTAL AL+3"
   cnames(2) = "FREE AL+3"
   cnames(3) = "TOTAL FE+3"
   cnames(4) = "FREE FE+3"
   cnames(5) = "H+"
   cnames(6) = "TOT INORG C"
   cnames(7) = "ALKALINITY"
   DO i = 1, NAcid
      piflux = ACif(i, Lev) * mfact(UUnits, Unitfg)
      poflux = ACof(i, Lev) * mfact(UUnits, Unitfg)
      prflux = ACrf(i, Lev) * mfact(UUnits, Unitfg)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99029) i, piflux, poflux, prflux
         99029 FORMAT(4X, "CHEMICAL NO.", i3, 21X, 3(1PG12.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflux
         chead(acnt) = cnames(i)
         chead(acnt) = trim(chead(acnt)) // "-IACID"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = poflux
         chead(acnt) = cnames(i)
         chead(acnt) = trim(chead(acnt)) // "-ROACID"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prflux
         chead(acnt) = cnames(i)
         chead(acnt) = trim(chead(acnt)) // "-RMACID"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END DO

   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(1) > 0) THEN
         !         at start of run, write the header
         CALL binhed(Binu, "BMPRAC  ", BMpno, "        ", acnt, clen, chead)
         !           set bflag to negative to not write headers anymore
         IF (BUnit(2) <= 0 .OR. Binu == BUnit(2)) BFlag(1) = -BFlag(1)
      END IF
      CALL binrec(Binu, "BMPRAC  ", BMpno, "        ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99006 FORMAT(5A4)

END SUBROUTINE bmpprt


SUBROUTINE bprint
   USE hspf_scratch_cbmpr, ONLY: &
         bivl, &
         bmpbfg, &
         bmpid, &
         bmpno, &
         bmppfg, &
         bunit, &
         datim, &
         edayfg, &
         emonfg, &
         epyrfg, &
         pivl, &
         pivlno, &
         punit
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes and produce printed output for BMPRAC module.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION BMPR2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i1, i2, i3, i4, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: binu, j, printu, unitfg
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i2, i3, i4, i5/1, 2, 3, 4, 5/

   !  + + + EXTERNALS + + +
   EXTERNAL bmpacc, bmpprt, bmprst, exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     flux accumulation
   !       printout at the pivl level is being produced, so
   !       accumulate fluxes to this level
   IF (BMppfg == 2) CALL bmpacc(i1, i2)

   !     always accumulate to the daily level
   CALL bmpacc(i1, i3)

   IF (EDayfg == 1) THEN
      !       it's the last interval of the day - accumulate daily
      !       fluxes to the month level
      CALL bmpacc(i3, i4)

      !         it's the last interval of the month - accumulate
      !         monthly fluxes to the year level
      IF (EMonfg == 1) CALL bmpacc(i4, i5)
   END IF

   !     printout
   DO unitfg = 1, 2

      printu = PUnit(unitfg)
      binu = BUnit(unitfg)
      IF (printu/=0 .OR. binu/=0) THEN
         !         printout is required in this set of external units.
         !         unitfg= 1 for english, 2 for metric.  printu is the
         !         fortran logical unit no. to be used for printout

         IF ((PIvlno == PIvl .AND. BMppfg == 2) .OR. (PIvlno == BIvl .AND. BMpbfg == 2)) THEN
            !           it's time to handle any pivl level printout, and some
            !           is required
            !           convert hour and minute fields in date/time
            !           to external format
            CALL exdate(DAtim, exdat)
            IF (printu > 0 .AND. BMppfg == 2) THEN
               WRITE(printu, 99001) BMpno, BMpid, PIvl, exdat

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT("1", //, " BMP SCENARIO NO.", i4, 15X, 20X, 5A4, 6X, "REPORT FOR", i4, &
                     &" INTERVALS ENDING ", i4, "/", i2, "/", i2, " ", i2, ":", i2)
            END IF
            CALL bmpprt(unitfg, i2, printu, binu)
         END IF

         IF (EDayfg == 1) THEN
            IF (BMppfg <= 3 .OR. BMpbfg <= 3) THEN
               !             it's time to handle daily printout
               IF (printu > 0 .AND. BMppfg <= 3) THEN
                  WRITE(printu, 99002) BMpno, BMpid, (DAtim(j), j = 1, 3)
                  99002 FORMAT("1", //, " BMP SCENARIO NO.", i4, 15X, 20X, 5A4, 30X, &
                        "REPORT FOR DAY ", &
                        & i4, "/", i2, "/", i2)
               END IF
               CALL bmpprt(unitfg, i3, printu, binu)
            END IF

            IF (EMonfg == 1) THEN
               IF (BMppfg <= 4 .OR. BMpbfg <= 4) THEN
                  !               it's time to handle monthly printout
                  IF (printu > 0 .AND. BMppfg <= 4) THEN
                     WRITE(printu, 99003) BMpno, BMpid, (DAtim(j), j = 1, 2)
                     99003 FORMAT("1", //, " BMP SCENARIO NO.", i4, 15X, 20X, 5A4, 31X, &
                           &"REPORT FOR MONTH ", i4, "/", i2)
                  END IF
                  CALL bmpprt(unitfg, i4, printu, binu)
               END IF

               IF (EPyrfg == 1) THEN
                  !               it's time to handle yearly printout
                  IF (printu > 0 .AND. BMppfg <= 5) THEN
                     WRITE(printu, 99004) BMpno, BMpid, (DAtim(j), j = 1, 2)
                     99004 FORMAT("1", //, " BMP SCENARIO NO.", i4, 15X, 20X, 5A4, 16X, &
                           &"REPORT FOR PRINTOUT YEAR ENDING ", i4, "/", i2)
                  END IF
                  CALL bmpprt(unitfg, i5, printu, binu)
               END IF
            END IF
         END IF
      END IF
   END DO

   !     reset flux accumulators and state variables used in material
   !     balance checks
   !       reset any pivl level variables in use
   IF ((PIvlno == PIvl .AND. BMppfg == 2) .OR. (PIvlno == BIvl .AND. BMpbfg == 2)) CALL bmprst(i2)

   IF (EDayfg == 1) THEN
      !       reset any daily variables in use
      CALL bmprst(i3)

      IF (EMonfg == 1) THEN
         !         reset any monthly variables in use
         CALL bmprst(i4)

         !           reset any yearly variables in use
         IF (EPyrfg == 1) CALL bmprst(i5)
      END IF
   END IF

END SUBROUTINE bprint
