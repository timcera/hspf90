SUBROUTINE ppqual
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplpq, ONLY: &
         acqop, &
         acqopm, &
         aoqc, &
         aoqcm, &
         aoqual, &
         delt60, &
         ioqc, &
         ioqcm, &
         ioqual, &
         lifac, &
         messu, &
         msgfl, &
         mxqal2, &
         mxqual, &
         nqgw, &
         nqif, &
         nqof, &
         nqsd, &
         nqual, &
         potfs, &
         potfsm, &
         potfw, &
         potfwm, &
         pqacnm, &
         pqadfg, &
         pqafxm, &
         pqcf6, &
         pqcf7, &
         pwgfg, &
         qagwfg, &
         qagwfp, &
         qifwfg, &
         qifwfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         qtyid, &
         qualid, &
         remqom, &
         remqop, &
         scrqs, &
         soqo, &
         sqo, &
         uunits, &
         vaqcfg, &
         viqcfg, &
         vpfsfg, &
         vpfwfg, &
         vqofg, &
         washqs, &
         wsfac
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section pqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: chstr
   CHARACTER(1), DIMENSION(12) :: chstr1
   REAL :: cvt, r0, sqolim
   INTEGER :: i, i1, i12, i2, i4, j, n, retcod, sclu, sgrp
   INTEGER, DIMENSION(16) :: ival
   REAL, DIMENSION(12) :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, mdatbl, omsg, omstc, omsti, rtable, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PQUAL")
   END IF

   r0 = 0.0
   i1 = 1
   i12 = 12

   IF (UUnits == 1) THEN
      !       english units - conversion from mg/l to lb/ft3
      cvt = 6.238E-5
   ELSE
      !       metric units - conversion from mg/l to kg/l
      cvt = 1.0E-6
   END IF

   !     error/warn message cluster
   sclu = 307

   !     initialize month-data input
   i = 120
   CALL zipr(i, r0, PQafxm)
   CALL zipr(i, r0, PQacnm)

   !     initialize atmospheric deposition fluxes
   i = 50
   CALL zipr(i, r0, PQcf6)
   CALL zipr(i, r0, PQcf7)

   IF (PWgfg == 0) THEN
      !       process values in table-type lat-factor
      i2 = 60
      i4 = 4
      CALL rtable(i2, i1, i4, UUnits, LIfac)
   END IF

   !     find number of quality constituents - table-type nquals
   i2 = 67
   i4 = 1
   CALL itable(i2, i1, i4, UUnits, ival)
   NQual = ival(1)

   !     get atmospheric deposition flags - table-type pql-ad-flags
   i2 = 68
   i4 = MXQAL2
   CALL itable(i2, i1, i4, UUnits, PQadfg)

   !     read in month-data tables where necessary
   DO j = 1, NQual
      n = 2 * (j - 1) + 1
      IF (PQadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(PQadfg(n), PQafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ac.day to qty/ac.ivl
            DO i = 1, 12
               PQafxm(i, j) = PQafxm(i, j) * DElt60 / 24.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/ha.day to qty/ac.ivl (not qty/ha.ivl)
            DO i = 1, 12
               PQafxm(i, j) = PQafxm(i, j) * 0.4047 * DElt60 / 24.0
            END DO
         END IF
      END IF
      IF (PQadfg(n + 1) > 0) THEN
         !         monthly ppn conc must be read
         CALL mdatbl(PQadfg(n + 1), PQacnm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ft3 to qty/ac.in
            DO i = 1, 12
               PQacnm(i, j) = PQacnm(i, j) * 3630.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/L to qty/ac.in (not qty/ha.in)
            DO i = 1, 12
               PQacnm(i, j) = PQacnm(i, j) * 102833.0
            END DO
         END IF
      END IF
   END DO

   !     initialize counters
   NQsd = 0
   NQof = 0
   NQif = 0
   NQgw = 0
   !     initialize flux arrays
   DO j = 1, MXQUAL
      WAshqs(j) = 0.0
      SCrqs(j) = 0.0
      SOqo(j) = 0.0
      IOqual(j) = 0.0
      AOqual(j) = 0.0
   END DO

   DO n = 1, NQual
      !       get id's and flags - table-type qual-props
      i2 = 69
      i4 = 13
      CALL itable(i2, n, i4, UUnits, ival)

      DO j = 1, 3
         QUalid(j, n) = ival(j)
      END DO

      QTyid(1, n) = ival(4)

      QSdfg(n) = ival(5)
      IF (QSdfg(n)/=0) THEN
         !         this is a qualsd
         NQsd = NQsd + 1

         IF (NQsd > MXQUAL) THEN
            !           error - too many sediment associated quality constituents
            CALL omsti(MXQUAL)
            WRITE(chstr, 99003)(QUalid(j, n), j = 1, 3)
            CALL omstc(i12, chstr1)
            sgrp = 1
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            NQsd = MXQUAL
         END IF

         QSdfp(n) = NQsd
         VPfwfg(NQsd) = ival(6)
         VPfsfg(NQsd) = ival(7)
      ELSE
         !         not sed related
         QSdfp(n) = 0
      END IF

      QSofg(n) = ival(8)
      IF (QSofg(n)/=0) THEN
         !         this is a qualof
         NQof = NQof + 1

         IF (NQof > MXQUAL) THEN
            !           error - too many overland-flow-associated quality constituents
            CALL omsti(MXQUAL)
            WRITE(chstr, 99003)(QUalid(j, n), j = 1, 3)
            CALL omstc(i12, chstr1)
            sgrp = 2
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            NQof = MXQUAL
         END IF

         QSofp(n) = NQof
         VQofg(NQof) = ival(9)
      ELSE
         !         not a qualof
         QSofp(n) = 0

         j = 2 * (n - 1) + 1
         IF ((PQadfg(j)/=0) .OR. (PQadfg(j + 1)/=0)) THEN
            !           error - non-qualof cannot have atmospheric deposition
            WRITE(chstr, 99003)(QUalid(i, n), i = 1, 3)
            CALL omstc(i12, chstr1)
            sgrp = 5
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            PQadfg(j) = 0
            PQadfg(j + 1) = 0
         END IF
      END IF

      QIfwfg(n) = ival(10)
      IF (QIfwfg(n)/=0) THEN
         !         this is a qualif
         NQif = NQif + 1

         IF (NQif > MXQUAL) THEN
            !           error - too many interflow-associated quality constituents
            WRITE(chstr, 99003)(QUalid(j, n), j = 1, 3)
            CALL omsti(MXQUAL)
            CALL omstc(i12, chstr1)
            sgrp = 3
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            NQif = MXQUAL
         END IF

         QIfwfp(n) = NQif
         VIqcfg(NQif) = ival(11)
      ELSE
         !         not a qualif
         QIfwfp(n) = 0
      END IF

      QAgwfg(n) = ival(12)
      IF (QAgwfg(n)/=0) THEN
         !         this is a qualgw
         NQgw = NQgw + 1

         IF (NQgw > MXQUAL) THEN
            !           error - too many groundwater-associated
            !           quality constituents
            CALL omsti(MXQUAL)
            WRITE(chstr, 99003)(QUalid(j, n), j = 1, 3)
            CALL omstc(i12, chstr1)
            sgrp = 4
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            NQgw = MXQUAL
         END IF

         QAgwfp(n) = NQgw
         VAqcfg(NQgw) = ival(13)
      ELSE
         !         not a qualgw
         QAgwfp(n) = 0
      END IF

      !       read in storage on surface and values for any
      !       parameters which do not vary seasonally - qual-input
      i2 = 70
      i4 = 8
      CALL rtable(i2, n, i4, UUnits, rval)

      IF (QSdfg(n)/=0) THEN
         POtfw(NQsd) = rval(2)
         POtfs(NQsd) = rval(3)
      END IF

      IF (QSofg(n)/=0) THEN
         SQo(NQof) = rval(1)
         ACqop(NQof) = rval(4)
         sqolim = rval(5)

         !         compute removal rate
         REmqop(NQof) = ACqop(NQof) / sqolim
         WSfac(NQof) = 2.30 / rval(6)
      END IF

      IF (QIfwfg(n)/=0) IOqc(NQif) = rval(7)

      IF (QAgwfg(n)/=0) AOqc(NQgw) = rval(8)

      IF (QSdfg(n)/=0) THEN
         !         allow optional no interpolation of potency factor
         !         for chesapeake bay model
         IF (VPfwfg(NQsd) > 0) THEN
            !           get monthly vals of washoff pot factor - table-type mon-potfw
            i2 = 71
            i4 = 12
            CALL rtable(i2, NQsd, i4, UUnits, POtfwm(1, NQsd))
         END IF

         IF (VPfsfg(NQsd) == 1) THEN
            !           get monthly vals of scour pot factor - table-type mon-potfs
            i2 = 72
            i4 = 12
            CALL rtable(i2, NQsd, i4, UUnits, POtfsm(1, NQsd))
         END IF
      END IF

      IF (QSofg(n)/=0) THEN

         IF (VQofg(NQof) == 1) THEN
            !           get monthly values of accum rates - table-type mon-accum
            i2 = 73
            i4 = 12
            CALL rtable(i2, NQof, i4, UUnits, ACqopm(1, NQof))

            !           get monthly values of limiting storage - table-type mon-sqolim
            i2 = 74
            i4 = 12
            CALL rtable(i2, NQof, i4, UUnits, rval)

            !           calculate monthly values of removal rate
            DO j = 1, 12
               REmqom(j, NQof) = ACqopm(j, NQof) / rval(j)
            END DO
         END IF
      END IF

      IF (QIfwfg(n)/=0) THEN
         IF (NQif > 0) THEN
            IF (VIqcfg(NQif) > 0) THEN
               !             get monthly values of concentration in
               !             interflow - table-type mon-ifwconc
               i2 = 75
               i4 = 12
               CALL rtable(i2, NQif, i4, UUnits, IOqcm(1, NQif))

               !             modification to allow units of mg/l (for chesapeake bay)
               IF (VIqcfg(NQif) == 3 .OR. VIqcfg(NQif) == 4) THEN
                  DO i4 = 1, 12
                     IOqcm(i4, NQif) = IOqcm(i4, NQif) * cvt
                  END DO
                  VIqcfg(NQif) = VIqcfg(NQif) - 2
               END IF
               !             end chesapeake bay modification
            END IF
         END IF
      END IF

      IF (QAgwfg(n)/=0 .AND. VAqcfg(NQgw) > 0) THEN
         !         get monthly values of concentration in
         !         groundwater - table-type mon-grndconc
         i2 = 76
         i4 = 12
         CALL rtable(i2, NQgw, i4, UUnits, AOqcm(1, NQgw))

         !         modification to allow units of mg/l (for chesapeake bay)
         IF (VAqcfg(NQgw) == 3 .OR. VAqcfg(NQgw) == 4) THEN
            DO i4 = 1, 12
               AOqcm(i4, NQgw) = AOqcm(i4, NQgw) * cvt
            END DO
            VAqcfg(NQgw) = VAqcfg(NQgw) - 2
         END IF
         !         end chesapeake bay modification
      END IF
      !       end nqual loop
   END DO

   IF (OUtlev > 1) THEN
      !       finished processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PQUAL")
   END IF
   99003 FORMAT(3A4)

END SUBROUTINE ppqual


!     4.2(1).7

SUBROUTINE pqual
   USE hspf_scratch_cplpq, ONLY: &
         acqop, &
         acqopm, &
         agwli, &
         agwo, &
         alifp, &
         aliqc, &
         aliqcx, &
         aofp, &
         aoqc, &
         aoqce, &
         aoqcm, &
         aoqual, &
         csdfp, &
         datim, &
         day, &
         dayfg, &
         delt60, &
         ifwli, &
         ifwo, &
         ilifp, &
         iliqc, &
         iliqcx, &
         iofp, &
         ioqc, &
         ioqce, &
         ioqcm, &
         ioqual, &
         isqo, &
         ivl1, &
         lifac, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nqual, &
         nxtmon, &
         pero, &
         pofp, &
         poqc, &
         poqual, &
         potfs, &
         potfsm, &
         potfw, &
         potfwm, &
         pqacfp, &
         pqacnm, &
         pqaddr, &
         pqadep, &
         pqadfg, &
         pqadwt, &
         pqaffp, &
         pqafxm, &
         prec, &
         precfp, &
         pwatfg, &
         qagwfg, &
         qagwfp, &
         qifwfg, &
         qifwfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         remqom, &
         remqop, &
         scrqs, &
         scrsd, &
         sedfg, &
         sliqo, &
         sliqox, &
         sliqsp, &
         sliqsx, &
         slsdfp, &
         slsed, &
         sofp, &
         soqc, &
         soqo, &
         soqoc, &
         soqs, &
         soqsp, &
         soqual, &
         sqo, &
         suro, &
         vaqcfg, &
         viqcfg, &
         vpfsfg, &
         vpfwfg, &
         vqofg, &
         washqs, &
         wsdfp, &
         wsfac, &
         wssd
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate quality constituents (other than sediment, heat, dox,
   !     and co2) using simple relationships with sediment and water
   !     yield

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: atdpcn, atdpfx, suroqo, suroqs
   INTEGER :: flgval, j, n, qafp, qifp, qofp, qsfp, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "PQUAL "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, qualgw, qualif, qualof, qualsd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     nqual is the number of constituents being simulated
   DO n = 1, NQual
      !       simulate constituent n

      !       simulate by association with sediment
      IF (QSdfg(n)/=0) THEN
         !         constituent n is simulated by association with sediment
         !         the value of qsfp refers to the set of sediment
         !         associated parameters to use
         qsfp = QSdfp(n)

         !         get input time series
         IF (SEdfg == 0) THEN
            !           get time series from inpad
            !THJ            WSSD = PAD(WSDFP+IVL1)
            reqfg = 5
            msecnm = "SEDMNT"
            opfgnm = "QSDFG "
            tsnam = "WSSD  "
            CALL hreqts(WSdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, QSdfg(n), WSsd)
            !THJ            SCRSD= PAD(CSDFP+IVL1)
            tsnam = "SCRSD "
            CALL hreqts(CSdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, QSdfg(n), SCrsd)
            IF (SLsdfp >= 1) THEN
               !             sediment lateral inflow present
               SLsed = PAd(SLsdfp + IVl1)
            ELSE
               !             no sediment lateral inflow
               SLsed = 0.0
            END IF
            !           wssd,scrsd, and optionally slsed, are available from sedmnt
         END IF

         IF ((SLsed <= 0.0) .OR. (SLiqsx(qsfp) < 1)) THEN
            !           no defined potency factor of lateral inflow
            SLiqsp(qsfp) = -1.0E30
         ELSE
            !           there is qualsd potency factor of lateral inflow
            SLiqsp(qsfp) = PAd(SLiqsx(qsfp) + IVl1)
         END IF

         CALL qualsd(DAyfg, VPfwfg(qsfp), VPfsfg(qsfp), WSsd, SCrsd, LIfac(1), SLiqsp(qsfp), &
               & POtfwm(1, qsfp), POtfsm(1, qsfp), MOn, NXtmon, DAy, NDays, POtfw(qsfp), &
               & POtfs(qsfp), WAshqs(qsfp), SCrqs(qsfp), SOqs(qsfp), SOqsp(qsfp))
         suroqs = SOqs(qsfp)
      ELSE
         !         not a qualsd
         suroqs = 0.0
      END IF

      !       simulate by association with overland flow
      IF (QSofg(n)/=0) THEN
         !         constituent n is simulated by association with overland
         !         flow
         !         the value of qofp refers to the set of overland flow
         !         associated parameters to use
         qofp = QSofp(n)

         !         get input time series
         IF (PWatfg == 0) THEN
            !           get time series from inpad
            !THJ            SURO= PAD(SOFP+IVL1)
            reqfg = 5
            msecnm = "PWATER"
            opfgnm = "QSOFG "
            tsnam = "SURO  "
            CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, QSofg(n), SUro)
            !           suro is available from pwater
         END IF
         !THJ          PREC= PAD(PRECFP+IVL1)
         reqfg = 2
         tsnam = "PREC  "
         CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, PRec)

         !           lateral inflow of qualof
         !          ELSE
         !           no lateral inflow
         !           SLIQO(QOFP)= 0.0
         IF (SLiqox(qofp) >= 1) SLiqo(qofp) = SLiqo(qofp) + PAd(SLiqox(qofp) + IVl1)

         !         initialize atmospheric deposition
         atdpfx = 0.0
         atdpcn = 0.0
         j = (n - 1) * 2 + 1
         IF (PQadfg(j) <= -1) THEN
            !           flux time series
            !THJ            ATDPFX= PAD(PQAFFP(N)+IVL1)
            reqfg = 4
            opfgnm = "PQADFG"
            tsnam = "PQADFX"
            tssub(1) = n
            CALL hreqts(PQaffp(n), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PQadfg(j), atdpfx)
         END IF
         IF (PQadfg(j + 1) <= -1) THEN
            !           conc time series
            !THJ            ATDPCN= PAD(PQACFP(N)+IVL1)
            reqfg = 4
            opfgnm = "PQADFG"
            tsnam = "PQADCN"
            tssub(1) = n
            CALL hreqts(PQacfp(n), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PQadfg(j + 1), atdpcn)
         END IF
         tssub(1) = 1

         CALL qualof(DAyfg, VQofg(qofp), ACqopm(1, qofp), REmqom(1, qofp), MOn, NXtmon, DAy, NDays,&
               & SUro, WSfac(qofp), PRec, PQadfg(j), PQadfg(j + 1), PQafxm(1, n), PQacnm(1, n), &
               & atdpfx, atdpcn, SLiqo(qofp), DElt60, QSofg(n), ACqop(qofp), REmqop(qofp), &
               & SQo(qofp), SOqo(qofp), SOqoc(qofp), PQaddr(n), PQadwt(n), PQadep(n), &
               & ISqo(qofp))

         suroqo = SOqo(qofp)
      ELSE
         !         not a qualof
         suroqo = 0.0
      END IF

      !       sum outflows of constituent n from the land surface
      SOqual(n) = suroqs + suroqo
      POqual(n) = SOqual(n)

      !       compute the concentration - units are qty/acre-inch
      IF (PWatfg == 0) THEN
         !         read time series from inpad
         !THJ          SURO= PAD(SOFP+IVL1)
         reqfg = 5
         msecnm = "PWATER"
         opfgnm = "QSDFG "
         tsnam = "SURO  "
         CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, QSdfg(n), SUro)
         !         suro is available from pwater
      END IF

      IF (SUro > 0.0) THEN
         !         define concentration
         SOqc(n) = SOqual(n) / SUro
      ELSE
         !         undefined
         SOqc(n) = -1.0E30
      END IF

      !       simulate quality constituent in interflow
      IF (QIfwfg(n)/=0) THEN
         !         constiuent n is present in interflow
         !         get input time series
         qifp = QIfwfp(n)
         IF (PWatfg == 0) THEN
            !THJ            IFWO= PAD(IOFP+IVL1)
            reqfg = 5
            msecnm = "PWATER"
            opfgnm = "QIFWFG"
            tsnam = "IFWO  "
            CALL hreqts(IOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, QIfwfg(n), IFwo)
            IF (ILifp >= 1) THEN
               !             interflow lateral inflow present
               IFwli = PAd(ILifp + IVl1)
            ELSE
               !             no interflow lateral inflow
               IFwli = 0.0
            END IF
            !           ifwo, and optionally ifwli, are available from pwater
         END IF

         IF ((IFwli <= 0.0) .OR. (ILiqcx(qifp) < 1)) THEN
            !           no defined concentration in lateral inflow
            ILiqc(qifp) = -1.0E30
         ELSE
            !           there is qualif concentration of lateral inflow
            ILiqc(qifp) = PAd(ILiqcx(qifp) + IVl1)
         END IF

         CALL qualif(DAyfg, VIqcfg(qifp), IFwo, LIfac(3), ILiqc(qifp), IOqcm(1, qifp), MOn, NXtmon,&
               & DAy, NDays, IOqc(qifp), IOqual(qifp), IOqce(qifp))

         !         cumulate outflow
         POqual(n) = POqual(n) + IOqual(qifp)
      END IF

      !       simulate quality constituent in active groundwater outflow
      IF (QAgwfg(n)/=0) THEN
         !         constituent n is present in groundwater
         !         get groundwater time series input
         qafp = QAgwfp(n)
         IF (PWatfg == 0) THEN
            !THJ            AGWO= PAD(AOFP+IVL1)
            reqfg = 5
            msecnm = "PWATER"
            opfgnm = "QAGWFG"
            tsnam = "AGWO  "
            CALL hreqts(AOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, QAgwfg(n), AGwo)
            IF (ALifp >= 1) THEN
               !             baseflow lateral inflow present
               AGwli = PAd(ALifp + IVl1)
            ELSE
               !             no baseflow lateral inflow
               AGwli = 0.0
            END IF
            !           agwo, and optionally agwli, are available from pwater
         END IF

         IF ((AGwli <= 0.0) .OR. (ALiqcx(qafp) < 1)) THEN
            !           no defined concentration in lateral inflow
            ALiqc(qafp) = -1.0E30
         ELSE
            !           there is qualgw concentration of lateral inflow
            ALiqc(qafp) = PAd(ALiqcx(qafp) + IVl1)
         END IF

         CALL qualgw(DAyfg, VAqcfg(qafp), AGwo, LIfac(4), ALiqc(qafp), AOqcm(1, qafp), MOn, NXtmon,&
               & DAy, NDays, AOqc(qafp), AOqual(qafp), AOqce(qafp))

         !         cumulate outflow
         POqual(n) = POqual(n) + AOqual(qafp)
      END IF

      !       compute the concentration of constituent n in the total
      !       outflow
      !       get water outflow time series
      IF (PWatfg == 0) THEN
         !         need pero as time series
         !THJ          PERO= PAD(POFP+IVL1)
         reqfg = 3
         msecnm = "PWATER"
         tsnam = "PERO  "
         CALL hreqts(POfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, PEro)
         !         pero is available from pwater
      END IF

      IF (PEro > 0.0) THEN
         !         define concentration
         POqc(n) = POqual(n) / PEro
      ELSE
         !         undefined
         POqc(n) = -1.0E30
      END IF

   END DO

END SUBROUTINE pqual


!     4.2(1).15.1.5

SUBROUTINE pqacc(Frmrow, Torow)
   USE hspf_scratch_cplpq, ONLY: &
         mxqual, &
         pqcf1, &
         pqcf2, &
         pqcf3, &
         pqcf4, &
         pqcf5, &
         pqcf6, &
         pqcf7, &
         pqif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section pqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO n = 1, MXQUAL
      PQif(n, Torow) = PQif(n, Torow) + PQif(n, Frmrow)
      PQcf1(n, Torow) = PQcf1(n, Torow) + PQcf1(n, Frmrow)
      PQcf2(n, Torow) = PQcf2(n, Torow) + PQcf2(n, Frmrow)
      PQcf3(n, Torow) = PQcf3(n, Torow) + PQcf3(n, Frmrow)
      PQcf4(n, Torow) = PQcf4(n, Torow) + PQcf4(n, Frmrow)
      PQcf5(n, Torow) = PQcf5(n, Torow) + PQcf5(n, Frmrow)
   END DO

   DO n = 1, MXQUAL
      PQcf6(n, Torow) = PQcf6(n, Torow) + PQcf6(n, Frmrow)
      PQcf7(n, Torow) = PQcf7(n, Torow) + PQcf7(n, Frmrow)
   END DO

END SUBROUTINE pqacc


SUBROUTINE pqalpb
   USE hspf_scratch_cplpq, ONLY: &
         aoqfp, &
         aoqual, &
         ioqfp, &
         ioqual, &
         isqo, &
         isqofp, &
         ivl1, &
         nqual, &
         poqc, &
         poqcfp, &
         poqfp, &
         poqual, &
         pqaddr, &
         pqaddx, &
         pqadep, &
         pqadpx, &
         pqadwt, &
         pqadwx, &
         qagwfg, &
         qagwfp, &
         qifwfg, &
         qifwfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         scqsfp, &
         scrqs, &
         soqc, &
         soqcfp, &
         soqfp, &
         soqo, &
         soqoc, &
         soqocx, &
         soqofp, &
         soqs, &
         soqsfp, &
         soqual, &
         washqs, &
         wsqsfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     handle section pqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, qafp, qifp, qofp, qsfp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO n = 1, NQual
      !       sediment associated constituents
      IF (QSdfg(n)/=0) THEN
         !         this qual is a qualsd
         qsfp = QSdfp(n)
         IF (WSqsfp(qsfp) >= 1) PAd(WSqsfp(qsfp) + IVl1) = WAshqs(qsfp)
         IF (SCqsfp(qsfp) >= 1) PAd(SCqsfp(qsfp) + IVl1) = SCrqs(qsfp)
         IF (SOqsfp(qsfp) >= 1) PAd(SOqsfp(qsfp) + IVl1) = SOqs(qsfp)

      END IF

      !       surface runoff-associated quality constituents
      IF (QSofg(n)/=0) THEN
         !         this qual is a qualof
         qofp = QSofp(n)
         IF (SOqofp(qofp) >= 1) PAd(SOqofp(qofp) + IVl1) = SOqo(qofp)
         IF (SOqocx(qofp) >= 1) PAd(SOqocx(qofp) + IVl1) = SOqoc(qofp)
         IF (PQaddx(n) >= 1) PAd(PQaddx(n) + IVl1) = PQaddr(n)
         IF (PQadwx(n) >= 1) PAd(PQadwx(n) + IVl1) = PQadwt(n)
         IF (PQadpx(n) >= 1) PAd(PQadpx(n) + IVl1) = PQadep(n)
         IF (ISqofp(qofp) >= 1) PAd(ISqofp(qofp) + IVl1) = ISqo(qofp)

      END IF

      !       interflow associated constituents
      IF (QIfwfg(n)/=0) THEN
         !         this qual is a qualif
         qifp = QIfwfp(n)
         IF (IOqfp(qifp) >= 1) PAd(IOqfp(qifp) + IVl1) = IOqual(qifp)
      END IF

      !       groundwater associated constituents
      IF (QAgwfg(n)/=0) THEN
         !         this qual is a qualgw
         qafp = QAgwfp(n)
         IF (AOqfp(qafp) >= 1) PAd(AOqfp(qafp) + IVl1) = AOqual(qafp)
      END IF

      !       output of global variables
      IF (SOqfp(n) >= 1) PAd(SOqfp(n) + IVl1) = SOqual(n)
      IF (SOqcfp(n) >= 1) PAd(SOqcfp(n) + IVl1) = SOqc(n)
      IF (POqfp(n) >= 1) PAd(POqfp(n) + IVl1) = POqual(n)
      IF (POqcfp(n) >= 1) PAd(POqcfp(n) + IVl1) = POqc(n)

   END DO

END SUBROUTINE pqalpb


!     4.2(1).13.7

SUBROUTINE pqalpt
   USE hspf_scratch_cplpq, ONLY: &
         aoqce, &
         aoqcfp, &
         ioqce, &
         ioqcfp, &
         ivl1, &
         nqual, &
         qagwfg, &
         qagwfp, &
         qifwfg, &
         qifwfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         soqsp, &
         soqspx, &
         sqo, &
         sqofp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PQUAL.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, qafp, qifp, qofp, qsfp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pqual
   DO n = 1, NQual

      IF (QSdfg(n)/=0) THEN
         !         this qual is a qualsd
         qsfp = QSdfp(n)
         IF (SOqspx(qsfp) >= 1) PAd(SOqspx(qsfp) + IVl1) = SOqsp(qsfp)
      END IF

      IF (QSofg(n)/=0) THEN
         !         this qual is a qualof
         qofp = QSofp(n)
         IF (SQofp(qofp) >= 1) PAd(SQofp(qofp) + IVl1) = SQo(qofp)
      END IF

      IF (QIfwfg(n)/=0) THEN
         !         this qual is a qualif
         qifp = QIfwfp(n)
         IF (IOqcfp(qifp) >= 1) PAd(IOqcfp(qifp) + IVl1) = IOqce(qifp)
      END IF

      IF (QAgwfg(n)/=0) THEN
         !         this qual is a qualgw
         qafp = QAgwfp(n)
         IF (AOqcfp(qafp) >= 1) PAd(AOqcfp(qafp) + IVl1) = AOqce(qafp)
      END IF

   END DO

END SUBROUTINE pqalpt


!     4.2(1).15.2.7

SUBROUTINE pqprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplpq, ONLY: &
         aliqc, &
         aliqcx, &
         aoqce, &
         bflag, &
         datim, &
         iliqc, &
         iliqcx, &
         ioqce, &
         lsno, &
         nqual, &
         pflag, &
         poqc, &
         pqadfg, &
         pqcf1, &
         pqcf2, &
         pqcf3, &
         pqcf4, &
         pqcf5, &
         pqcf6, &
         pqcf7, &
         pqif, &
         qagwfg, &
         qagwfp, &
         qifwfg, &
         qifwfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         qtyid, &
         qualid, &
         sliqox, &
         sliqsp, &
         sliqsx, &
         soqc, &
         soqoc, &
         soqsp, &
         sqo
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units,
   !     and produce printout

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +
   REAL, SAVE :: undef

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, concfg, fluxfg, i, i0, i1, j, n, qafp, qifp, qofp, qsfp
   REAL, DIMENSION(23 * NQual) :: aprint
   REAL :: cfacta, facta, padtot, pcflx1, pcflx2, pcflx3, pcflx4, pcflx5, pcflx6, pcflx7, pfacta, &
         & pliflx, ppoqal, psoqal, psoqs, ptiflx
   CHARACTER(256), DIMENSION(23 * NQual) :: chead
   INTEGER, DIMENSION(23 * NQual) :: clen
   CHARACTER(8), DIMENSION(7) :: cstat1
   CHARACTER(8), DIMENSION(3) :: cstat2
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(7) :: pstat1
   REAL, DIMENSION(3) :: pstat2
   CHARACTER(12), DIMENSION(NQual) :: qualname

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA undef/ -1.0E30/

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat2(1) = "SLIQSP"
   cstat2(2) = "ILIQC"
   cstat2(3) = "ALIQC"
   cstat1(1) = "SQO"
   cstat1(2) = "SOQSP"
   cstat1(3) = "SOQOC"
   cstat1(4) = "SOQC"
   cstat1(5) = "IOQC"
   cstat1(6) = "AOQC"
   cstat1(7) = "POQC"

   concfg = 0
   fluxfg = 0
   DO n = 1, NQual
      WRITE(qualname(n), 99008)(QUalid(j, n), j = 1, 3)
      99008 FORMAT(3A4)
      qualname(n) = adjustl(qualname(n))
      IF (QSdfg(n)/=0) THEN
         !         check qualsd
         !           lateral inflow of qualsd
         IF (SLiqsx(QSdfp(n)) >= 1) concfg = 1
      END IF
      IF (QSofg(n)/=0) THEN
         !         check qualof
         !           lateral inflow of qualof
         IF (SLiqox(QSofp(n)) >= 1) fluxfg = 1
         j = (n - 1) * 2 + 1
         !           atmospheric deposition
         IF ((PQadfg(j)/=0) .OR. (PQadfg(j + 1)/=0)) fluxfg = 1
      END IF
      IF (QIfwfg(n)/=0) THEN
         !         check qualif
         !           lateral inflow of qualif
         IF (ILiqcx(QIfwfp(n)) >= 1) concfg = 1
      END IF
      IF (QAgwfg(n)/=0) THEN
         !         check qualgw
         !           lateral inflow of qualgw
         IF (ALiqcx(QAgwfp(n)) >= 1) concfg = 1
      END IF
   END DO

   !     assign values to parameter used for conversion from
   !     internal to external units
   IF (Unitfg == 1) THEN
      !       english system
      facta = 1.0
      cfacta = 2.7548E-04
      pfacta = 1.0
   ELSE
      !       metric system
      facta = 2.471
      cfacta = 9.7275E-06
      pfacta = 1.1025
   END IF

   !     compute and write results
   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PQUAL ***")

      !       state variables

      !       write header
      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")
   END IF

   IF (concfg == 1) THEN
      !       write lateral inflow concentrations

      IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
         !         write header
         WRITE(Printu, 99003)
         99003 FORMAT(/, "     LAT INFLOW CONCENTRATIONS   SEDIMENT INTERFLOW", " GRNDWATER")
         WRITE(Printu, 99004)
         99004 FORMAT(31X, "    SLIQSP     ILIQC     ALIQC")
         IF (Unitfg == 1) THEN
            !           english system
            WRITE(Printu, 99005)
            99005 FORMAT(31X, " (QTY/TON) (QTY/FT3) (QTY/FT3)")
         ELSE
            !           metric system
            WRITE(Printu, 99006)
            99006 FORMAT(31X, " (QTY/TNE)   (QTY/L)   (QTY/L)")
         END IF
      END IF

      !       convert to printout units
      DO n = 1, NQual

         !         all start undefined
         j = 3
         CALL zipr(j, undef, pstat2)

         IF (QSdfg(n)/=0) THEN
            !           qual is qualsd
            qsfp = QSdfp(n)
            !             lateral inflow potency factor needs conversion
            IF (SLiqsp(qsfp) >= 0.0) pstat2(1) = SLiqsp(qsfp) * pfacta
         END IF

         IF (QIfwfg(n)/=0) THEN
            !           qual is qualif
            qifp = QIfwfp(n)
            !             lateral inflow concentration needs conversion
            IF (ILiqc(qifp) >= 0.0) pstat2(2) = ILiqc(qifp) * cfacta
         END IF

         IF (QAgwfg(n)/=0) THEN
            !           qual is qualgw
            qafp = QAgwfp(n)
            !             lateral inflow concentration needs conversion
            IF (ALiqc(qafp) >= 0.0) pstat2(3) = ALiqc(qafp) * cfacta
         END IF

         !         write results
         IF (Printu > 0 .AND. PFlag(7) <= Lev) WRITE(Printu, 99007)(QUalid(j, n), j = 1, 3), &
               & QTyid(1, n), pstat2
         IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
            DO i = 1, 3
               acnt = acnt + 1
               aprint(acnt) = pstat2(i)
               chead(acnt) = trim(cstat2(i)) // "-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END DO
   END IF

   !     write storages and outflow concentrations
   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99009)
      99009 FORMAT(/, "     STOR AND OUTFLOW CONC        STORAGE<---------", &
            &"---------OUTFLOW CONCENTRATIONS------------------>")
      WRITE(Printu, 99010)
      99010 FORMAT("                            OF FLOW ASSOC    ON SED", &
            &" FLOW ASSO  TOT SURF INTERFLOW GRNDWATER     TOTAL")
      WRITE(Printu, 99011)
      99011 FORMAT("                                      SQO     SOQSP", &
            &"     SOQOC      SOQC      IOQC      AOQC      POQC")

      IF (Unitfg == 1) THEN
         !         english system
         WRITE(Printu, 99012)
         99012 FORMAT(31X, "  (QTY/AC) (QTY/TON)", 5(" (QTY/FT3)"))
      ELSE
         !         metric system
         WRITE(Printu, 99013)
         99013 FORMAT(31X, "  (QTY/HA) (QTY/TNE)", 5("   (QTY/L)"))
      END IF
   END IF

   DO n = 1, NQual

      !       all start undefined
      j = 7
      CALL zipr(j, undef, pstat1)

      IF (QSdfg(n)/=0) THEN
         !         qual is qualsd
         qsfp = QSdfp(n)
         !           outflow potency factor needs conversion
         IF (SOqsp(qsfp) >= 0.0) pstat1(2) = SOqsp(qsfp) * pfacta
      END IF

      IF (QSofg(n)/=0) THEN
         !         constituent is simulated by association with
         !         overland flow
         !         storage
         qofp = QSofp(n)
         pstat1(1) = SQo(qofp) * facta
         !           outflow concentration
         IF (SOqoc(qofp) >= 0.0) pstat1(3) = SOqoc(qofp) * cfacta
      ELSE
         !         not a qualof
         pstat1(1) = 0.0
      END IF

      IF ((QSdfg(n)/=0) .OR. (QSofg(n)/=0)) THEN
         !         there is some surface association
         !           total surface outflow concentration
         IF (SOqc(n) >= 0.0) pstat1(4) = SOqc(n) * cfacta
      END IF

      IF (QIfwfg(n)/=0) THEN
         !         qual is qualif
         qifp = QIfwfp(n)
         !           outflow concentration needs conversion
         IF (IOqce(qifp) >= 0.0) pstat1(5) = IOqce(qifp) * cfacta
      END IF

      IF (QAgwfg(n)/=0) THEN
         !         qual is qualgw
         qafp = QAgwfp(n)
         !           outflow concentration needs conversion
         IF (AOqce(qafp) >= 0.0) pstat1(6) = AOqce(qafp) * cfacta
      END IF

      !         total outflow concentration
      IF (POqc(n) >= 0.0) pstat1(7) = POqc(n) * cfacta

      !       write results
      IF (Printu > 0 .AND. PFlag(7) <= Lev) WRITE(Printu, 99007)(QUalid(j, n), j = 1, 3), QTyid(1, &
            n) &
            & , pstat1
      IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
         DO i = 1, 7
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = trim(cstat1(i)) // "-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END DO

   !     write fluxes

   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      !       write header
      WRITE(Printu, 99014)
      99014 FORMAT(/, "   FLUXES")
   END IF

   IF (fluxfg == 1) THEN
      !       there is atmospheric deposition and/or lateral inflow to output

      IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
         !         write header
         WRITE(Printu, 99015)
         99015 FORMAT(/, "     INFLOWS", 19X, "<---ATMOSPHERIC DEPOSITION--->", "   LATERAL")
         WRITE(Printu, 99016)
         99016 FORMAT(35X, "   DRY       WET     TOTAL    INFLOW     TOTAL")
         WRITE(Printu, 99017)
         99017 FORMAT(35X, "PQADDR    PQADWT     ATDEP     SLIQO    INFLOW")
      END IF

      DO n = 1, NQual
         IF (QSofg(n)/=0) THEN
            !           constituent is simulated by association with
            !           overland flow

            !           atdep for this qual
            pcflx6 = PQcf6(n, Lev) * facta
            pcflx7 = PQcf7(n, Lev) * facta
            padtot = pcflx6 + pcflx7

            pliflx = PQif(QSofp(n), Lev) * facta
            ptiflx = pliflx + padtot

            !           write results
            IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
               IF (Unitfg == 1) THEN
                  !               english system
                  WRITE(Printu, 99018)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx6, pcflx7, &
                        & padtot, pliflx, ptiflx
               ELSE
                  !               metric system
                  WRITE(Printu, 99019)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx6, pcflx7, &
                        & padtot, pliflx, ptiflx
               END IF
            END IF
            IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
               acnt = acnt + 1
               aprint(acnt) = pcflx6
               chead(acnt) = "PQADDR-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pcflx7
               chead(acnt) = "PQADWT-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = padtot
               chead(acnt) = "ATDEP-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pliflx
               chead(acnt) = "SLIQO-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = ptiflx
               chead(acnt) = "INFLOW-"
               chead(acnt) = trim(chead(acnt)) // qualname(n)
               clen(acnt) = len_trim(chead(acnt))
            END IF
         END IF
      END DO
   END IF

   !     write outflow fluxes
   IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
      WRITE(Printu, 99020)
      99020 FORMAT(/, "     OUTFLOWS", 18X, "<--------------------SURFACE-", &
            &"--------------------> INTERFLOW GRNDWATER     TOTAL")
      WRITE(Printu, 99021)
      99021 FORMAT(31X, "<----SEDIMENT ASSOCIATED----->", &
            &"FLOW ASSOC     TOTAL                       OUTFLOW")
      WRITE(Printu, 99022)
      99022 FORMAT(31X, "    WASHQS     SCRQS      SOQS", &
            &"      SOQO    SOQUAL    IOQUAL    AOQUAL    POQUAL")
   END IF

   DO n = 1, NQual
      IF (QSdfg(n)/=0) THEN
         !         qual is qualsd
         qsfp = QSdfp(n)
         pcflx1 = PQcf1(qsfp, Lev) * facta
         pcflx2 = PQcf2(qsfp, Lev) * facta
         psoqs = pcflx1 + pcflx2
      ELSE
         !         not qualsd
         pcflx1 = 0.0
         pcflx2 = 0.0
         psoqs = 0.0
      END IF

      IF (QSofg(n)/=0) THEN
         !         qual is qualof
         pcflx3 = PQcf3(QSofp(n), Lev) * facta
      ELSE
         !         not qualof
         pcflx3 = 0.0
      END IF

      IF (QIfwfg(n)/=0) THEN
         !         constituent is simulated in interflow
         pcflx4 = PQcf4(QIfwfp(n), Lev) * facta
      ELSE
         !         no interflow association
         pcflx4 = 0.0
      END IF

      IF (QAgwfg(n)/=0) THEN
         !         constituent is simulated in groundwater flow
         pcflx5 = PQcf5(QAgwfp(n), Lev) * facta
      ELSE
         !         no baseflow association
         pcflx5 = 0.0
      END IF

      !       cumulate total outflow
      psoqal = psoqs + pcflx3
      ppoqal = psoqal + pcflx4 + pcflx5

      !       write results

      IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
         IF (Unitfg == 1) THEN
            !           english system
            WRITE(Printu, 99018)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx1, pcflx2, psoqs, &
                  & pcflx3, psoqal, pcflx4, pcflx5, ppoqal
         ELSE
            !           metric system
            WRITE(Printu, 99019)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx1, pcflx2, psoqs, &
                  & pcflx3, psoqal, pcflx4, pcflx5, ppoqal
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pcflx1
         chead(acnt) = "WASHQS-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx2
         chead(acnt) = "SCRQS-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = psoqs
         chead(acnt) = "SOQS-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx3
         chead(acnt) = "SOQO-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = psoqal
         chead(acnt) = "SOQUAL-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx4
         chead(acnt) = "IOQUAL-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx5
         chead(acnt) = "AOQUAL-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = ppoqal
         chead(acnt) = "POQUAL-"
         chead(acnt) = trim(chead(acnt)) // qualname(n)
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END DO

   IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(7) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'PQUAL   ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "PQUAL   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(7) = -BFlag(7)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'PQUAL   ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "PQUAL   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99007 FORMAT(3X, 3A4, " (", a4, ")", 9X, 1PG10.3, 6G10.3)
   99018 FORMAT(3X, 3A4, " (", a4, "/AC)", 6X, 1PG10.3, 7G10.3)
   99019 FORMAT(3X, 3A4, " (", a4, "/HA)", 6X, 1PG10.3, 7G10.3)

END SUBROUTINE pqprt


!     4.2(1).15.3.5

SUBROUTINE pqrst(Lev)
   USE hspf_scratch_cplpq, ONLY: &
         mxqual, &
         pqcf1, &
         pqcf2, &
         pqcf3, &
         pqcf4, &
         pqcf5, &
         pqcf6, &
         pqcf7, &
         pqif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators in section pqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO n = 1, MXQUAL
      PQif(n, Lev) = 0.0
      PQcf1(n, Lev) = 0.0
      PQcf2(n, Lev) = 0.0
      PQcf3(n, Lev) = 0.0
      PQcf4(n, Lev) = 0.0
      PQcf5(n, Lev) = 0.0
   END DO

   DO n = 1, MXQUAL
      PQcf6(n, Lev) = 0.0
      PQcf7(n, Lev) = 0.0
   END DO

END SUBROUTINE pqrst


!     4.2(1).7.4

SUBROUTINE qualgw(Dayfg, Vaqcfg, Agwo, Lifac, Aliqc, Aoqcm, Mon, Nxtmon, Day, Ndays, Aoqc, Aoqual, &
      & Aoqce)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate quality constituents by fixed concentration in
   !     groundwater flow

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vaqcfg
   REAL, INTENT(IN) :: Agwo
   REAL, INTENT(IN) :: Lifac
   REAL, INTENT(IN) :: Aliqc
   REAL, INTENT(IN), DIMENSION(12) :: Aoqcm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Aoqc
   REAL, INTENT(OUT) :: Aoqual
   REAL, INTENT(INOUT) :: Aoqce

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VAQCFG - ???
   !     AGWO   - ???
   !     LIFAC  - weighting factor for lateral inflow concentration
   !     ALIQC  - concentration in lateral inflow
   !     AOQCM  - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     AOQC   - ???
   !     AOQUAL - ???
   !     AOQCE  - concentration in outflow

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Vaqcfg > 0) THEN

         !         modification to allow optional no interpolation of
         !         monthly values  (modified for chesapeake bay)
         IF (Vaqcfg == 2) THEN
            !           no interpolation
            Aoqc = Aoqcm(Mon)
         ELSE
            !           concentrations are allowed to vary throughout the year
            !           interpolate for the daily value
            !           linearly interpolate aoqc between two values from the
            !           monthly array aoqcm(12) for this interflow quality
            !           constituent (no. qafp)
            Aoqc = dayval(Aoqcm(Mon), Aoqcm(Nxtmon), Day, Ndays)
         END IF
         !         concentrations do not vary throughout the year.
         !         aoqc value has been supplied by the run interpreter
      END IF

   END IF

   !     simulate constituents carried by groundwater flow - units
   !     are qty/acre-ivl
   IF (Agwo > 0.0) THEN
      !       there is baseflow
      IF (Aliqc >= 0.0) THEN
         !         lateral inflow has an effect on concentration
         Aoqce = Aliqc * Lifac + Aoqc * (1.0 - Lifac)
      ELSE
         !         no effect of lateral inflow
         Aoqce = Aoqc
      END IF
      Aoqual = Aoqce * Agwo
   ELSE
      !       no baseflow
      Aoqce = -1.0E30
      Aoqual = 0.0
   END IF

END SUBROUTINE qualgw


!     4.2(1).7.3

SUBROUTINE qualif(Dayfg, Viqcfg, Ifwo, Lifac, Iliqc, Ioqcm, Mon, Nxtmon, Day, Ndays, Ioqc, Ioqual, &
      & Ioqce)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate quality constituents by fixed concentration in interflow

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Viqcfg
   REAL, INTENT(IN) :: Ifwo
   REAL, INTENT(IN) :: Lifac
   REAL, INTENT(IN) :: Iliqc
   REAL, INTENT(IN), DIMENSION(12) :: Ioqcm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Ioqc
   REAL, INTENT(OUT) :: Ioqual
   REAL, INTENT(INOUT) :: Ioqce

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VIQCFG - ???
   !     IFWO   - ???
   !     LIFAC  - weighting factor for lateral inflow concentration
   !     ILIQC  - concentration in lateral inflow
   !     IOQCM  - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     IOQC   - ???
   !     IOQUAL - ???
   !     IOQCE  - concentration in outflow

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Viqcfg > 0) THEN

         !         modification to allow optional no interpolation of
         !         monthly values  (modified for chesapeake bay)
         IF (Viqcfg == 2) THEN
            !           no interpolation
            Ioqc = Ioqcm(Mon)
         ELSE
            !           concentrations are allowed to vary throughout the year
            !           interpolate for the daily value
            !           linearly interpolate ioqc between two values from the
            !           monthly array ioqcm(12) for this interflow quality
            !           constituent (no. qifp)
            Ioqc = dayval(Ioqcm(Mon), Ioqcm(Nxtmon), Day, Ndays)
         END IF
         !         concentrations do not vary throughout the year.
         !         ioqc value has been supplied by the run interpreter
      END IF

   END IF

   !     simulate constituents carried by interflow - units are
   !     qty/acre-ivl
   IF (Ifwo > 0.0) THEN
      !       there is interflow
      IF (Iliqc >= 0.0) THEN
         !         lateral inflow has an effect on concentration
         Ioqce = Iliqc * Lifac + Ioqc * (1.0 - Lifac)
      ELSE
         !         no effect of lateral inflow
         Ioqce = Ioqc
      END IF
      Ioqual = Ioqce * Ifwo
   ELSE
      !       no interflow
      Ioqce = -1.0E30
      Ioqual = 0.0
   END IF

END SUBROUTINE qualif


!     4.2(1).7.2

SUBROUTINE qualof(Dayfg, Vqofg, Acqopm, Remqom, Mon, Nxtmon, Day, Ndays, Suro, Wsfac, Prec, &
      & Adfxfg, Adcnfg, Adfxmn, Adcnmn, Adflx, Adcnc, Sliqo, Delt60, Qsofg, Acqop, &
      & Remqop, Sqo, Soqo, Soqoc, Adfxfx, Adcnfx, Adtot, Intot)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate accumulation of a quality constituent on the land
   !     surface and its removal by a constant unit rate and by overland
   !     flow

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vqofg
   REAL, INTENT(IN), DIMENSION(12) :: Acqopm
   REAL, INTENT(IN), DIMENSION(12) :: Remqom
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Wsfac
   REAL, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Adfxfg
   INTEGER, INTENT(IN) :: Adcnfg
   REAL, INTENT(IN), DIMENSION(12) :: Adfxmn
   REAL, INTENT(IN), DIMENSION(12) :: Adcnmn
   REAL, INTENT(IN) :: Adflx
   REAL, INTENT(IN) :: Adcnc
   REAL, INTENT(IN) :: Sliqo
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Qsofg
   REAL, INTENT(INOUT) :: Acqop
   REAL, INTENT(INOUT) :: Remqop
   REAL, INTENT(INOUT) :: Sqo
   REAL, INTENT(INOUT) :: Soqo
   REAL, INTENT(OUT) :: Soqoc
   REAL, INTENT(INOUT) :: Adfxfx
   REAL, INTENT(INOUT) :: Adcnfx
   REAL, INTENT(INOUT) :: Adtot
   REAL, INTENT(INOUT) :: Intot

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VQOFG  - ???
   !     ACQOPM - ???
   !     REMQOM - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     SURO   - surface output
   !     WSFAC  - ???
   !     PREC   - precipitation during current interval in inches
   !     ADFXFG - flag indicating source of dry deposition flux
   !              positive means monthly, -1 means time series,
   !              0 means none
   !     ADCNFG - flag indicating source of wet deposition flux
   !              postive means monthly, -1 means time series,
   !              0 means none
   !     ADFXMN - monthly dry atmospheric deposition in qty/ac
   !     ADCNMN - monthly wet atmospheric deposition in qty/ac.inch
   !     ADFLX  - current dry atmospheric deposition in qty/ac
   !     ADCNC  - current wet atmospheric deposition in qty/ac.inch
   !     SLIQO  - lateral inflow of qualof
   !     ACQOP  - ???
   !     REMQOP - ???
   !     SQO    - ???
   !     SOQO   - ???
   !     SOQOC  - ???
   !     ADFXFX - actual dry atmospheric deposition flux for current interval
   !     ADCNFX - actual wet atmospheric deposition flux for current interval

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Vqofg == 1) THEN
         !         accumulation rate of this quality constituent is allowed
         !         to vary throughout the year
         !         interpolate for the daily value
         !         linearly interpolate acqop between two values from the
         !         monthly array acqopm(12) for this overland flow associated
         !         quality constituent (no. qofp)
         Acqop = dayval(Acqopm(Mon), Acqopm(Nxtmon), Day, Ndays)

         !         removal unit rate of this quality constituent is allowed
         !         to vary throughout the year
         !         interpolate for the daily value
         !         linearly interpolate remqop between two values from the
         !         monthly array remqom(12) for this overland flow associated
         !         quality constituent (no. qofp)
         Remqop = dayval(Remqom(Mon), Remqom(Nxtmon), Day, Ndays)
      END IF

      !         update storage due to accumulation and removal which occurs
      !         independent of runoff - units are qty/acre
      IF (Qsofg == 1) Sqo = Acqop + Sqo * (1.0 - Remqop)
   END IF

   !     handle atmospheric deposition
   !     dry deposition
   IF (Adfxfg <= -1) THEN
      !       dry flux has been input as a time series
      Adfxfx = Adflx
   ELSE IF (Adfxfg >= 1) THEN
      !       dry flux is taken from monthly values
      Adfxfx = dayval(Adfxmn(Mon), Adfxmn(Nxtmon), Day, Ndays)
   ELSE
      Adfxfx = 0.0
   END IF
   !     wet deposition
   IF (Adcnfg <= -1) THEN
      !       wet deposition concentration has been input as a time series
      Adcnfx = Prec * Adcnc
   ELSE IF (Adcnfg >= 1) THEN
      !       wet deposition concentration is taken from monthly values
      Adcnfx = Prec * dayval(Adcnmn(Mon), Adcnmn(Nxtmon), Day, Ndays)
   ELSE
      Adcnfx = 0.0
   END IF
   Adtot = Adfxfx + Adcnfx

   !     add lateral inflow
   Intot = Adtot + Sliqo

   IF (Qsofg == 2) THEN
      !       update storage due to accumulation and removal which occurs
      !       independent of runoff - units are qty/acre
      dummy = Remqop + Intot / (Acqop / Remqop)
      IF (dummy > 1.0) dummy = 1.0
      Sqo = Acqop * (Delt60 / 24.0) + Sqo * (1.0 - dummy)**(Delt60 / 24.0)
   ELSE IF (Qsofg == 3) THEN
      !       update storage due to accumulation and removal which occurs
      !       independent of runoff - units are qty/acre
      !       do not include atmos dep or lateral inflow
      Sqo = Acqop * (Delt60 / 24.0) + Sqo * (1.0 - Remqop)**(Delt60 / 24.0)
   END IF

   !     update storage
   Sqo = Sqo + Intot

   !     simulate washoff by overland flow - units are qty/acre-ivl
   IF (Suro <= 0.0) THEN
      Soqo = 0.0
      !       there is overland flow
   ELSE IF (Sqo > 0.0) THEN
      !         there is some quality constituent (no. qofp) in storage,
      !         washoff can occur
      dummy = Suro * Wsfac
      IF (dummy < 1.0E-5) THEN
         !           washoff too small for stable calculation - set to zero
         Soqo = 0.0
      ELSE
         !           calculate washoff
         dummy = 1.0 - exp(-dummy)
         Soqo = Sqo * dummy

         !           update storage of constituent - units are in qty/acre
         Sqo = Sqo - Soqo
      END IF
   ELSE
      !         no washoff load
      Soqo = 0.0
   END IF

   !     compute and output concentration - units are qty/acre-inch
   IF (Suro > 0.0) THEN
      !       define concentration
      Soqoc = Soqo / Suro
   ELSE
      !       soqoc is undefined
      Soqoc = -1.0E30
   END IF

END SUBROUTINE qualof


!     4.2(1).7.1

SUBROUTINE qualsd(Dayfg, Vpfwfg, Vpfsfg, Wssd, Scrsd, Lifac, Sliqsp, Potfwm, Potfsm, Mon, Nxtmon, &
      & Day, Ndays, Potfw, Potfs, Washqs, Scrqs, Soqs, Soqsp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate removal of a quality constituent from the land
   !     surface by association with sediment

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vpfwfg
   INTEGER, INTENT(IN) :: Vpfsfg
   REAL, INTENT(IN) :: Wssd
   REAL, INTENT(IN) :: Scrsd
   REAL, INTENT(IN) :: Lifac
   REAL, INTENT(IN) :: Sliqsp
   REAL, INTENT(IN), DIMENSION(12) :: Potfwm
   REAL, INTENT(IN), DIMENSION(12) :: Potfsm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Potfw
   REAL, INTENT(INOUT) :: Potfs
   REAL, INTENT(INOUT) :: Washqs
   REAL, INTENT(INOUT) :: Scrqs
   REAL, INTENT(INOUT) :: Soqs
   REAL, INTENT(OUT) :: Soqsp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VPFWFG - ???
   !     VPFSFG - ???
   !     WSSD   - ???
   !     SCRSD  - ???
   !     LIFAC  - weighting factor for lateral inflow potency factor
   !     SLIQSP - potency factor on lateral inflow of sediment
   !     POTFWM - ???
   !     POTFSM - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     POTFW  - ???
   !     POTFS  - ???
   !     WASHQS - ???
   !     SCRQS  - ???
   !     SOQS   - ???
   !     SOQSP  - potency factor on outflow of sediment

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: lsosed

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Vpfwfg > 0) THEN

         !         modification to allow optional no interpolation of
         !         monthly values  (modified for chesapeake bay)
         IF (Vpfwfg == 2) THEN
            !           no interpolation
            Potfw = Potfwm(Mon)
         ELSE
            !           potency factors are allowed to vary throughout the year
            !           interpolate for the daily value
            !           linearly interpolate potfw between two values from the
            !           monthly array potfwm(12) for this sediment associated quality
            !           constituent (no. qsfp)
            Potfw = dayval(Potfwm(Mon), Potfwm(Nxtmon), Day, Ndays)
         END IF
         !         washoff potency factors do not vary throughout the year.
         !         potfw value has been supplied by the run interpreter
      END IF

      !         scour potency factors are allowed to vary throughout the
      !         year
      !         interpolate for the daily value
      !         linearly interpolate potfs between two values from the
      !         monthly array potfsm(12) for this sediment associated
      !         quality constituent (no. qsfp)
      !         scour potency factors do not vary throughout the year.
      !         potsw value has been supplied by the run interpreter
      IF (Vpfsfg == 1) Potfs = dayval(Potfsm(Mon), Potfsm(Nxtmon), Day, Ndays)

   END IF

   !     associate with washoff of detached sediment - units are
   !     qty/acre-ivl
   IF (abs(Wssd) <= 0.0) THEN
      !       no washoff of sediment
      Washqs = 0.0
   ELSE IF (Sliqsp >= 0.0) THEN
      !         lateral inflow has an effect on washoff potency factor
      Washqs = Wssd * (Sliqsp * Lifac + Potfw * (1.0 - Lifac))
   ELSE
      !         no effect of lateral inflow
      Washqs = Wssd * Potfw
   END IF

   !     associate with scouring of soil matrix - units are
   !     qty/acre-ivl
   IF (abs(Scrsd) <= 0.0) THEN
      !       no scour
      Scrqs = 0.0
   ELSE
      !       scour
      Scrqs = Scrsd * Potfs
   END IF

   !     sum removals
   Soqs = Washqs + Scrqs

   !     calculate effective outflow potency factor
   lsosed = Wssd + Scrsd
   IF (lsosed > 0.0) THEN
      !       there is some sediment outflow
      Soqsp = Soqs / lsosed
   ELSE
      !       no sediment outflow
      Soqsp = -1.0E30
   END IF

END SUBROUTINE qualsd
