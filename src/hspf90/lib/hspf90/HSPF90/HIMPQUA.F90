SUBROUTINE piqual(Messfl, Outlev, Ecount)
   USE hspf_scratch_ciliq, ONLY: &
         acqop, &
         acqopm, &
         delt60, &
         iqacnm, &
         iqadfg, &
         iqafxm, &
         iqcf3, &
         iqcf4, &
         iwgfg, &
         lifac, &
         messu, &
         msgfl, &
         mxqal2, &
         mxqual, &
         nqof, &
         nqsd, &
         nqual, &
         potfw, &
         potfwm, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         qtyid, &
         qualid, &
         remqom, &
         remqop, &
         soqo, &
         soqs, &
         sqo, &
         uunits, &
         vpfwfg, &
         vqofg, &
         wsfac
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section iqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     ECOUNT - count of run interp errors
   !     OUTLEV - run interp output level

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: cstr
   CHARACTER(1), DIMENSION(12) :: cstr1
   INTEGER :: i, i1, i2, i4, j, n, retcod, sclu, sgrp
   INTEGER, DIMENSION(11) :: ival
   REAL :: r0, sqolim
   REAL, DIMENSION(12) :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cstr, cstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, mdatbl, omsg, omstc, omsti, rtable, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   sclu = 326

   IF (Outlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION IQUAL")
   END IF

   !     initialize month-data input
   i = 12 * MXQUAL
   CALL zipr(i, r0, IQafxm)
   CALL zipr(i, r0, IQacnm)

   !     initialize atmospheric deposition fluxes
   i = 5 * MXQUAL
   CALL zipr(i, r0, IQcf3)
   CALL zipr(i, r0, IQcf4)

   IF (IWgfg == 0) THEN
      !       process values in table-type lat-factor
      i2 = 27
      i4 = 2
      CALL rtable(i2, i1, i4, UUnits, LIfac)
   END IF

   !     find number of quality constituents - table-type nquals
   i2 = 31
   i4 = 1
   CALL itable(i2, i1, i4, UUnits, ival)
   NQual = ival(1)

   !     get atmospheric deposition flags - table-type iql-ad-flags
   i2 = 32
   i4 = MXQAL2
   CALL itable(i2, i1, i4, UUnits, IQadfg)

   !     read in month-data tables where necessary
   DO j = 1, NQual
      n = 2 * (j - 1) + 1
      IF (IQadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(IQadfg(n), IQafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ac.day to qty/ac.ivl
            DO i = 1, 12
               IQafxm(i, j) = IQafxm(i, j) * DElt60 / 24.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/ha.day to qty/ac.ivl (not qty/ha.ivl)
            DO i = 1, 12
               IQafxm(i, j) = IQafxm(i, j) * 0.4047 * DElt60 / 24.0
            END DO
         END IF
      END IF
      IF (IQadfg(n + 1) > 0) THEN
         !         monthly ppn conc must be read
         CALL mdatbl(IQadfg(n + 1), IQacnm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ft3 to qty/ac.in
            DO i = 1, 12
               IQacnm(i, j) = IQacnm(i, j) * 3630.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/L to qty/ac.in (not qty/ha.in)
            DO i = 1, 12
               IQacnm(i, j) = IQacnm(i, j) * 102833.0
            END DO
         END IF
      END IF
   END DO

   !     initialize counters
   NQsd = 0
   NQof = 0
   !     initialize outflow and washoff arrays
   DO j = 1, MXQUAL
      SOqs(j) = 0.0
      SOqo(j) = 0.0
   END DO

   DO n = 1, NQual
      !       get id's and flags - table-type qual-props
      i2 = 33
      i4 = 8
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
            WRITE(cstr, 99002)(QUalid(j, n), j = 1, 3)
            i = 12
            CALL omstc(i, cstr1)
            sgrp = 1
            CALL omsg(MEssu, Messfl, sclu, sgrp, Ecount)
            NQsd = MXQUAL
         END IF
         QSdfp(n) = NQsd
         VPfwfg(NQsd) = ival(6)
      ELSE
         QSdfp(n) = 0
      END IF

      QSofg(n) = ival(7)
      IF (QSofg(n)/=0) THEN
         !         this is a qualof
         NQof = NQof + 1
         IF (NQof > MXQUAL) THEN
            !           error - too many overland-flow-associated
            !           quality constituents
            CALL omsti(MXQUAL)
            WRITE(cstr, 99002)(QUalid(j, n), j = 1, 3)
            i = 12
            CALL omstc(i, cstr1)
            sgrp = 2
            CALL omsg(MEssu, Messfl, sclu, sgrp, Ecount)
            NQof = MXQUAL
         END IF
         QSofp(n) = NQof
         VQofg(NQof) = ival(8)
      ELSE
         QSofp(n) = 0

         j = 2 * (n - 1) + 1
         IF ((IQadfg(j)/=0) .OR. (IQadfg(j + 1)/=0)) THEN
            !           error - non-qualof cannot have atmospheric deposition
            WRITE(cstr, 99002)(QUalid(i, n), i = 1, 3)
            i = 12
            CALL omstc(i, cstr1)
            sgrp = 3
            CALL omsg(MEssu, MSgfl, sclu, sgrp, Ecount)
            IQadfg(j) = 0
            IQadfg(j + 1) = 0
         END IF
      END IF

      !       read in storage on surface and values for any
      !       parameters which do not vary seasonally - qual-input
      i2 = 34
      i4 = 5
      CALL rtable(i2, n, i4, UUnits, rval)

      IF (QSdfg(n)/=0) POtfw(NQsd) = rval(2)

      IF (QSofg(n) >= 1) THEN
         SQo(NQof) = rval(1)
         ACqop(NQof) = rval(3)
         sqolim = rval(4)
         !         compute removal rate
         REmqop(NQof) = ACqop(NQof) / sqolim
         WSfac(NQof) = 2.30 / rval(5)
      ELSE IF (QSofg(n) == -1) THEN
         !         special case for ches bay - allow constant conc qualof
         !         this converts units from mg/l to lb/ac/in
         ACqop(NQof) = rval(3) * 0.2266
         SQo(NQof) = 0.0
      END IF

      IF (QSdfg(n)/=0) THEN
         IF (VPfwfg(NQsd) == 1) THEN
            !           get monthly values of washoff potency
            !           factor - table-type mon-potfw
            i2 = 35
            i4 = 12
            CALL rtable(i2, NQsd, i4, UUnits, POtfwm(1, NQsd))
         END IF
      END IF

      IF (QSofg(n) >= 1) THEN
         !         using buildup/washoff method
         IF (VQofg(NQof) == 1) THEN
            !           get monthly values of accumulation rates -
            !           table-type mon-accum
            i2 = 36
            i4 = 12
            CALL rtable(i2, NQof, i4, UUnits, ACqopm(1, NQof))
            !           get monthly values of limiting storage
            !           table-type mon-sqolim
            i2 = 37
            i4 = 12
            CALL rtable(i2, NQof, i4, UUnits, rval)
            !           calculate monthly values of removal rate
            DO j = 1, 12
               REmqom(j, NQof) = ACqopm(j, NQof) / rval(j)
            END DO
         END IF
      END IF
   END DO

   IF (Outlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99003)
      99003 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION IQUAL")
   END IF
   99002 FORMAT(3A4)

END SUBROUTINE piqual


!     4.2(2).6

SUBROUTINE iqual
   USE hspf_scratch_ciliq, ONLY: &
         acqop, &
         acqopm, &
         datim, &
         day, &
         dayfg, &
         delt60, &
         iqacfp, &
         iqacnm, &
         iqaddr, &
         iqadep, &
         iqadfg, &
         iqadwt, &
         iqaffp, &
         iqafxm, &
         ivl1, &
         iwatfg, &
         lifac, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nqual, &
         nxtmon, &
         potfw, &
         potfwm, &
         prec, &
         precfp, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         remqom, &
         remqop, &
         sldfg, &
         sliqo, &
         sliqox, &
         sliqsp, &
         sliqsx, &
         slsdfp, &
         slsld, &
         sofp, &
         soqc, &
         soqo, &
         soqoc, &
         soqs, &
         soqsp, &
         soqual, &
         sosdfp, &
         sosld, &
         sqo, &
         suro, &
         vpfwfg, &
         vqofg, &
         wsfac
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate quality constituents (other than sediment, heat, dox,
   !     and co2) using simple relationships with solids and runoff

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: atdpcn, atdpfx, suroqo, suroqs
   INTEGER :: flgval, j, n, qofp, qsfp, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"IMPLND", "IQUAL "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, washof, washsd

   !     + + + LOCAL VARIABLES + + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Simulate washoff of quality constituents (other than solids,
   !     Heat, dox, and co2) using simple relationships with solids
   !     And/or water yield

   !     nqual is the number of constituents being simulated
   DO n = 1, NQual
      !       simulate constituent n

      !       simulate by association with solids
      IF (QSdfg(n)/=0) THEN
         !         constituent n is simulated by association with solids
         !         the value of qsfp refers to the set of solids
         !         associated parameters to use
         qsfp = QSdfp(n)

         !         get input time series
         IF (SLdfg == 0) THEN
            !           read time series from inpad
            !THJ            SOSLD= PAD(SOSDFP+IVL1)
            reqfg = 5
            msecnm = "SOLIDS"
            opfgnm = "QSDFG "
            tsnam = "SOSLD "
            CALL hreqts(SOsdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, QSdfg(n), SOsld)
            IF (SLsdfp >= 1) THEN
               !             sediment lateral inflow present
               SLsld = PAd(SLsdfp + IVl1)
            ELSE
               !             no sediment lateral inflow
               SLsld = 0.0
            END IF
            !           sosld, and optionally slsld, are available from solids
         END IF

         IF ((SLsld <= 0.0) .OR. (SLiqsx(qsfp) < 1)) THEN
            !           no defined potency factor of lateral inflow
            SLiqsp(qsfp) = -1.0E30
         ELSE
            !           there is qualsd potency factor of lateral inflow
            SLiqsp(qsfp) = PAd(SLiqsx(qsfp) + IVl1)
         END IF

         CALL washsd(DAyfg, VPfwfg(qsfp), SOsld, LIfac(1), SLiqsp(qsfp), POtfwm(1, qsfp), MOn, &
               & NXtmon, DAy, NDays, POtfw(qsfp), SOqs(qsfp), SOqsp(qsfp))

         suroqs = SOqs(qsfp)

      ELSE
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
         IF (IWatfg == 0) THEN
            !           read time series from inpad
            !THJ            SURO= PAD(SOFP+IVL1)
            reqfg = 5
            msecnm = "IWATER"
            opfgnm = "QSOFG "
            tsnam = "SURO  "
            CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
                  & msecnm, opfgnm, QSofg(n), SUro)
            !           suro is available from iwater
         END IF
         !THJ          PREC= PAD(PRECFP+IVL1)
         reqfg = 2
         tsnam = "PREC  "
         CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, PRec)

         !           lateral inflow of qualof
         !          ELSE
         !           no lateral inflow
         !            SLIQO(QOFP)= 0.0
         IF (SLiqox(qofp) >= 1) SLiqo(qofp) = SLiqo(qofp) + PAd(SLiqox(qofp) + IVl1)

         !         initialize atmospheric deposition
         atdpfx = 0.0
         atdpcn = 0.0
         j = (n - 1) * 2 + 1
         IF (IQadfg(j) <= -1) THEN
            !           flux time series
            !THJ            ATDPFX= PAD(IQAFFP(N)+IVL1)
            reqfg = 4
            opfgnm = "IQADFG"
            tsnam = "IQADFX"
            tssub(1) = n
            CALL hreqts(IQaffp(n), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, IQadfg(j), atdpfx)
         END IF
         IF (IQadfg(j + 1) <= -1) THEN
            !           conc time series
            !THJ            ATDPCN= PAD(IQACFP(N)+IVL1)
            reqfg = 4
            opfgnm = "IQADFG"
            tsnam = "IQADCN"
            tssub(1) = n
            CALL hreqts(IQacfp(n), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, IQadfg(j + 1), atdpcn)
         END IF
         tssub(1) = 1

         IF (QSofg(n) >= 1) THEN
            !           standard qualof simulation
            CALL washof(DAyfg, VQofg(qofp), ACqopm(1, qofp), REmqom(1, qofp), SUro, WSfac(qofp), &
                  & MOn, NXtmon, DAy, NDays, PRec, IQadfg(j), IQadfg(j + 1), IQafxm(1, n), &
                  & IQacnm(1, n), atdpfx, atdpcn, SLiqo(qofp), DElt60, QSofg(n), ACqop(qofp), &
                  & REmqop(qofp), SQo(qofp), SOqo(qofp), SOqoc(qofp), IQaddr(n), IQadwt(n), &
                  & IQadep(n))

         ELSE IF (QSofg(n) == -1) THEN
            !           special case for ches bay - constant conc of qualof
            !           input value of acqop = mg/l and soqo = lb/ac
            !           note - this assumes that qty = lb
            !           note - acqop is converted to (lb/ac/in) in the run interpeter
            !           the computed concs (soqoc and soqc) are reported in qty/ft3
            !           the internal units are lb/ac/in and external units are lb/ft3
            !           the storage (sqo) is reported as zero
            SOqo(qofp) = SUro * ACqop(qofp)
            SOqoc(qofp) = ACqop(qofp)
            SQo(qofp) = 0.0
         END IF

         suroqo = SOqo(qofp)

      ELSE
         suroqo = 0.0

      END IF

      !       sum outflows of constituent n from the land surface
      SOqual(n) = suroqs + suroqo

      !       compute the concentration - units are qty/acre-in.
      IF (IWatfg == 0) THEN
         !         read time series from inpad
         !THJ          SURO= PAD(SOFP+IVL1)
         reqfg = 3
         msecnm = "IWATER"
         tsnam = "SURO  "
         CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, SUro)
         !         suro is available from iwater
      END IF

      IF (SUro > 0.0) THEN
         SOqc(n) = SOqual(n) / SUro
      ELSE
         SOqc(n) = -1.0E30
      END IF

   END DO

END SUBROUTINE iqual


!     4.2(2).9.1.5

SUBROUTINE iqacc(Frmrow, Torow)
   USE hspf_scratch_ciliq, ONLY: &
         iqcf1, &
         iqcf2, &
         iqcf3, &
         iqcf4, &
         iqif, &
         mxqual
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section iqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

   !     + + + LOCAL VARIABLES +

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
      IQif(n, Torow) = IQif(n, Torow) + IQif(n, Frmrow)
      IQcf1(n, Torow) = IQcf1(n, Torow) + IQcf1(n, Frmrow)
      IQcf2(n, Torow) = IQcf2(n, Torow) + IQcf2(n, Frmrow)
   END DO

   DO n = 1, MXQUAL
      IQcf3(n, Torow) = IQcf3(n, Torow) + IQcf3(n, Frmrow)
      IQcf4(n, Torow) = IQcf4(n, Torow) + IQcf4(n, Frmrow)
   END DO

END SUBROUTINE iqacc


!     4.2(2).8.4

SUBROUTINE iqalib
   USE hspf_scratch_ciliq, ONLY: &
         iqaddr, &
         iqaddx, &
         iqadep, &
         iqadpx, &
         iqadwt, &
         iqadwx, &
         ivl1, &
         nqual, &
         qsdfg, &
         qsdfp, &
         qsofg, &
         qsofp, &
         soqc, &
         soqcfp, &
         soqfp, &
         soqo, &
         soqoc, &
         soqocx, &
         soqofp, &
         soqs, &
         soqsfp, &
         soqual
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section iqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, qofp, qsfp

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
         IF (SOqsfp(qsfp) >= 1) PAd(SOqsfp(qsfp) + IVl1) = SOqs(qsfp)
      END IF

      !       surface runoff-associated quality constituents
      IF (QSofg(n)/=0) THEN
         !         this qual is a qualof
         qofp = QSofp(n)
         IF (SOqofp(qofp) >= 1) PAd(SOqofp(qofp) + IVl1) = SOqo(qofp)

         IF (SOqocx(qofp) >= 1) PAd(SOqocx(qofp) + IVl1) = SOqoc(qofp)

         IF (IQaddx(n) >= 1) PAd(IQaddx(n) + IVl1) = IQaddr(n)

         IF (IQadwx(n) >= 1) PAd(IQadwx(n) + IVl1) = IQadwt(n)

         IF (IQadpx(n) >= 1) PAd(IQadpx(n) + IVl1) = IQadep(n)
      END IF

      !       output of global variables
      IF (SOqfp(n) >= 1) PAd(SOqfp(n) + IVl1) = SOqual(n)

      IF (SOqcfp(n) >= 1) PAd(SOqcfp(n) + IVl1) = SOqc(n)
   END DO

END SUBROUTINE iqalib


!     4.2(2).7.4

SUBROUTINE iqalip
   USE hspf_scratch_ciliq, ONLY: &
         ivl1, &
         nqual, &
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
   !     Handle section iqual

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, qofp, qsfp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO n = 1, NQual

      IF (QSofg(n)/=0) THEN
         !         this qual is a qualof
         qofp = QSofp(n)
         IF (SQofp(qofp) >= 1) PAd(SQofp(qofp) + IVl1) = SQo(qofp)
      END IF

      IF (QSdfg(n)/=0) THEN
         !         this qual is a qualsd
         qsfp = QSdfp(n)
         IF (SOqspx(qsfp) >= 1) PAd(SOqspx(qsfp) + IVl1) = SOqsp(qsfp)
      END IF

   END DO

END SUBROUTINE iqalip


!     4.2(2).9.2.6

SUBROUTINE iqprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_ciliq, ONLY: &
         bflag, &
         datim, &
         iqadfg, &
         iqcf1, &
         iqcf2, &
         iqcf3, &
         iqcf4, &
         iqif, &
         lsno, &
         nqual, &
         pflag, &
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
   !     and produce printout.
   !     Note: local arrays have
   !     identical sizes and structures to the corresponding arrays in
   !     the osv apart from dropping the dimension lev for fluxes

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

   !  + + + SAVES + + +
   REAL, SAVE :: undef

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, concfg, fluxfg, i, i0, i1, j, n, qofp, qsfp
   REAL, DIMENSION(13 * NQual) :: aprint
   REAL :: cfacta, facta, padtot, pcflx1, pcflx2, pcflx3, pcflx4, pfacta, piflx, pliflx, plstat, &
         & psoqal
   CHARACTER(256), DIMENSION(13 * NQual) :: chead
   INTEGER, DIMENSION(13 * NQual) :: clen
   CHARACTER(8), DIMENSION(4) :: cstat1
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(4) :: pstat1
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
   acnt = 0

   concfg = 0
   fluxfg = 0
   DO n = 1, NQual
      WRITE(qualname(n), 99013)(QUalid(j, n), j = 1, 3)
      99013 FORMAT(3A4)
      qualname(n) = adjustl(qualname(n))
      IF (QSdfg(n)/=0) THEN
         !         check qualsd
         qsfp = QSdfp(n)
         !           lateral inflow of qualsd
         IF (SLiqsx(qsfp) >= 1) concfg = 1
      END IF
      IF (QSofg(n)/=0) THEN
         !         check qualof
         qofp = QSofp(n)
         !           lateral inflow of qualof
         IF (SLiqox(qofp) >= 1) fluxfg = 1
         j = (n - 1) * 2 + 1
         !           atmospheric deposition
         IF ((IQadfg(j)/=0) .OR. (IQadfg(j + 1)/=0)) fluxfg = 1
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
   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** IQUAL ***")
   END IF

   !     state variables

   IF (concfg == 1) THEN
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         !         write header
         !         need to write inflow sed conc plus storage and outflow concs
         WRITE(Printu, 99002)
         99002 FORMAT(/, "   STATE VARIABLES", 13X, "   STORAGE  LAT CONC", &
               &"<---OUTFLOW CONCENTRATIONS--->")
         WRITE(Printu, 99003)
         99003 FORMAT(31X, "FLOW ASSOC ON SOLIDS ON SOLIDS   IN FLOW", "     TOTAL")
         WRITE(Printu, 99004)
         99004 FORMAT(31X, "       SQO    SLIQSP     SOQSP     SOQOC", "      SOQC")
         IF (Unitfg == 1) THEN
            !           english system
            WRITE(Printu, 99005)
            99005 FORMAT(31X, "  (QTY/AC) (QTY/TON) (QTY/TON) (QTY/FT3)", " (QTY/FT3)")
         ELSE
            !           metric system
            WRITE(Printu, 99006)
            99006 FORMAT(31X, "  (QTY/HA) (QTY/TNE) (QTY/TNE)   (QTY/L)", "   (QTY/L)")
         END IF
      END IF
      !       initialize array counter for binary printout, store variable
      !       names in local strings for use in building binary headers
      cstat1(1) = "SLIQSP"
      cstat1(2) = "SOQSP"
      cstat1(3) = "SOQOC"
      cstat1(4) = "SOQC"
   ELSE
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         !         just need to write storage and outflow concs
         WRITE(Printu, 99007)
         99007 FORMAT(/, "   STATE VARIABLES", 13X, "   STORAGE<---OUTFLO", &
               "W CONCENTRATIONS--->")
         WRITE(Printu, 99008)
         99008 FORMAT(31X, "FLOW ASSOC ON SOLIDS   IN FLOW     TOTAL")
         WRITE(Printu, 99009)
         99009 FORMAT(31X, "       SQO     SOQSP     SOQOC      SOQC")
         IF (Unitfg == 1) THEN
            !           english system
            WRITE(Printu, 99010)
            99010 FORMAT(31X, "  (QTY/AC) (QTY/TON) (QTY/FT3) (QTY/FT3)")
         ELSE
            !           metric system
            WRITE(Printu, 99011)
            99011 FORMAT(31X, "  (QTY/HA) (QTY/TNE)   (QTY/L)   (QTY/L)")
         END IF
      END IF
      !       initialize array counter for binary printout, store variable
      !       names in local strings for use in building binary headers
      cstat1(1) = "SQO"
      cstat1(2) = "SOQSP"
      cstat1(3) = "SOQOC"
      cstat1(4) = "SOQC"
   END IF
   DO n = 1, NQual

      !       all start undefined
      j = 4
      CALL zipr(j, undef, pstat1)

      IF (QSdfg(n)/=0) THEN
         !         qual is qualsd
         qsfp = QSdfp(n)
         IF (concfg/=1) THEN
            !           no potency factor
            plstat = undef
            !           compute lateral inflow concentration
         ELSE IF (SLiqsp(qsfp) >= 0.0) THEN
            !             lateral inflow potency factor needs conversion
            plstat = SLiqsp(qsfp) * pfacta
         ELSE
            !             no potency factor
            plstat = undef
         END IF
         !           outflow potency factor needs conversion
         IF (SOqsp(qsfp) >= 0.0) pstat1(2) = SOqsp(qsfp) * pfacta
      ELSE
         !         not a qualsd
         plstat = undef
         pstat1(2) = undef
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
         pstat1(3) = undef
      END IF

      IF (SOqc(n) >= 0.0) THEN
         !         total outflow concentration
         pstat1(4) = SOqc(n) * cfacta
      ELSE
         !         concentration is undefined
         pstat1(4) = undef
      END IF

      !       write results
      IF (concfg == 1) THEN
         !         lateral inflow concentration
         IF (Printu > 0 .AND. PFlag(6) <= Lev) WRITE(Printu, 99012)(QUalid(j, n), j = 1, 3), &
               & QTyid(1, n), plstat, pstat1
         IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
            !           compile values for direct access printout
            acnt = acnt + 1
            aprint(acnt) = plstat
            chead(acnt) = "SQO-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
         END IF
         !         no lateral inflow concentration
      ELSE IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         WRITE(Printu, 99012)(QUalid(j, n), j = 1, 3), QTyid(1, n), pstat1
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         DO i = 1, 4
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            chead(acnt) = trim(chead(acnt)) // "-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END DO

   !     write fluxes

   !     write header
   IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
      IF (fluxfg == 1) THEN
         !         need to write inflows plus outflows
         WRITE(Printu, 99014)
         99014 FORMAT(/, "   FLUXES", 22X, "<---ATMOSPHERIC DEPOSITION--->", &
               &"   LATERAL          <----------OUTFLOWS---------->")
         WRITE(Printu, 99015)
         99015 FORMAT(31X, "       DRY       WET     TOTAL    INFLOW", &
               &"     TOTAL  SEDIMENT      FLOW     TOTAL")
         WRITE(Printu, 99016)
         99016 FORMAT(31X, "    IQADDR    IQADWT     ATDEP     SLIQO", &
               &"    INFLOW      SOQS      SOQO    SOQUAL")
      ELSE
         !         just need to write outflows
         WRITE(Printu, 99017)
         99017 FORMAT(/, "   OUTFLOW FLUXES")
         WRITE(Printu, 99018)
         99018 FORMAT(31X, "  SEDIMENT      FLOW     TOTAL")
         WRITE(Printu, 99019)
         99019 FORMAT(31X, "      SOQS      SOQO    SOQUAL")
      END IF
   END IF

   DO n = 1, NQual
      IF (QSdfg(n)/=0) THEN
         !         qual is qualsd
         pcflx1 = IQcf1(QSdfp(n), Lev) * facta
      ELSE
         !         not qualsd
         pcflx1 = 0.0
      END IF

      IF (QSofg(n)/=0) THEN
         !         constituent is simulated by association with
         !         overland flow
         qofp = QSofp(n)

         IF (fluxfg == 1) THEN
            !           there is atmospheric deposition and/or lateral inflow to output

            !           atdep for this qual
            pcflx3 = IQcf3(n, Lev) * facta
            pcflx4 = IQcf4(n, Lev) * facta
            padtot = pcflx3 + pcflx4

            pliflx = IQif(qofp, Lev) * facta
            piflx = padtot + pliflx
         END IF

         !         flux
         pcflx2 = IQcf2(qofp, Lev) * facta
      ELSE
         !         not qualof
         pcflx2 = 0.0
         pcflx3 = 0.0
         pcflx4 = 0.0
         padtot = 0.0
         pliflx = 0.0
         piflx = 0.0
      END IF

      !       sum outflows of constituent from the land surface
      psoqal = pcflx1 + pcflx2

      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         IF (Unitfg == 1) THEN
            !           english system
            IF (fluxfg == 1) THEN
               !             inflows and outflows
               WRITE(Printu, 99020)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx3, pcflx4, padtot, &
                     & pliflx, piflx, pcflx1, pcflx2, psoqal
            ELSE
               WRITE(Printu, 99020)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx1, pcflx2, psoqal
            END IF
            !           metric system
         ELSE IF (fluxfg == 1) THEN
            !             inflows and outflows
            WRITE(Printu, 99021)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx3, pcflx4, padtot, &
                  & pliflx, piflx, pcflx1, pcflx2, psoqal
         ELSE
            WRITE(Printu, 99021)(QUalid(j, n), j = 1, 3), QTyid(1, n), pcflx1, pcflx2, psoqal
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         IF (fluxfg == 1) THEN
            acnt = acnt + 1
            aprint(acnt) = pcflx3
            chead(acnt) = "IQADDR-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx4
            chead(acnt) = "IQADWT-"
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
            aprint(acnt) = piflx
            chead(acnt) = "INFLOW-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx1
            chead(acnt) = "SOQS-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx2
            chead(acnt) = "SOQO-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = psoqal
            chead(acnt) = "SOQUAL-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
         ELSE
            acnt = acnt + 1
            aprint(acnt) = pcflx1
            chead(acnt) = "SOQS-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx2
            chead(acnt) = "SOQO-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = psoqal
            chead(acnt) = "SOQUAL-"
            chead(acnt) = trim(chead(acnt)) // qualname(n)
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF
   END DO

   IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(6) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'IMPLND  ',LSNO,'IQUAL   ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "IMPLND  ", LSno, "IQUAL   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(6) = -BFlag(6)
      END IF
      !       WRITE (BINU) I1,'IMPLND  ',LSNO,'IQUAL   ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "IMPLND  ", LSno, "IQUAL   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99012 FORMAT(3X, 3A4, " (", a4, ")", 9X, 1PG10.3, 4G10.3)
   99020 FORMAT(3X, 3A4, " (", a4, "/AC)", 6X, 1PG10.3, 7G10.3)
   99021 FORMAT(3X, 3A4, " (", a4, "/HA)", 6X, 1PG10.3, 7G10.3)

END SUBROUTINE iqprt


!     4.2(2).9.3.5

SUBROUTINE iqrst(Lev)
   USE hspf_scratch_ciliq, ONLY: &
         iqcf1, &
         iqcf2, &
         iqcf3, &
         iqcf4, &
         iqif, &
         mxqual
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators in section iqual

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IQUAL2 + + +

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
      IQif(n, Lev) = 0.0
      IQcf1(n, Lev) = 0.0
      IQcf2(n, Lev) = 0.0
   END DO

   DO n = 1, MXQUAL
      IQcf3(n, Lev) = 0.0
      IQcf4(n, Lev) = 0.0
   END DO

END SUBROUTINE iqrst


!     4.2(2).6.2

SUBROUTINE washof(Dayfg, Vqofg, Acqopm, Remqom, Suro, Wsfac, Mon, Nxtmon, Day, Ndays, Prec, &
      & Adfxfg, Adcnfg, Adfxmn, Adcnmn, Adflx, Adcnc, Sliqo, Delt60, Qsofg, Acqop, &
      & Remqop, Sqo, Soqo, Soqoc, Adfxfx, Adcnfx, Adtot)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate accumulation of a quality constituent on the land
   !     surface and its removal using a constant unit rate and by direct
   !     washoff by overland flow

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vqofg
   REAL, INTENT(IN), DIMENSION(12) :: Acqopm
   REAL, INTENT(IN), DIMENSION(12) :: Remqom
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Wsfac
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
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

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VQOFG  - ???
   !     ACQOPM - ???
   !     REMQOM - ???
   !     SURO   - surface output
   !     WSFAC  - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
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
   !     ADTOT  - actual total atmospheric deposition flux for current interval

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

   IF (Qsofg == 2) THEN
      !       update storage due to accumulation and removal which occurs
      !       independent of runoff - units are qty/acre
      dummy = Remqop + (Adtot + Sliqo) / (Acqop / Remqop)
      IF (dummy > 1.0) dummy = 1.0
      Sqo = Acqop * (Delt60 / 24.0) + Sqo * (1.0 - dummy)**(Delt60 / 24.0)
   ELSE IF (Qsofg == 3) THEN
      !       update storage due to accumulation and removal which occurs
      !       independent of runoff - units are qty/acre
      !       do not include atmos dep or lateral inflow
      Sqo = Acqop * (Delt60 / 24.0) + Sqo * (1.0 - Remqop)**(Delt60 / 24.0)
   END IF

   !     update storage
   Sqo = Sqo + Sliqo + Adtot

   !     simulate washoff by overland flow - units are qty/acre-ivl
   IF (Suro <= 0.0) THEN
      Soqo = 0.0
      !       there is overland flow
   ELSE IF (Sqo > 0.0) THEN
      !         there is some quality constituent (no. qofp) in storage;
      !         washoff can occur
      dummy = 1.0 - exp(-Suro * Wsfac)
      Soqo = Sqo * dummy

      !         update storage of constituent - units are in qty/acre
      Sqo = Sqo - Soqo
   ELSE
      !         no washoff load
      Soqo = 0.0

   END IF

   !     compute and output concentration - units are qty/acre-in.
   IF (Suro > 0.0) THEN
      !       define concentration
      Soqoc = Soqo / Suro
   ELSE
      !       soqoc is undefined
      Soqoc = -1.0E30
   END IF

END SUBROUTINE washof


!     4.2(2).6.1

SUBROUTINE washsd(Dayfg, Vpfwfg, Sosld, Lifac, Sliqsp, Potfwm, Mon, Nxtmon, Day, Ndays, Potfw, &
      & Soqs, Soqsp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate washoff of a quality constituent from the land surface
   !     by association with solids

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vpfwfg
   REAL, INTENT(IN) :: Sosld
   REAL, INTENT(IN) :: Lifac
   REAL, INTENT(IN) :: Sliqsp
   REAL, INTENT(IN), DIMENSION(12) :: Potfwm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Potfw
   REAL, INTENT(OUT) :: Soqs
   REAL, INTENT(INOUT) :: Soqsp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     VPFWFG - ???
   !     SOSLD  - ???
   !     LIFAC  - weighting factor for lateral inflow potency factor
   !     SLIQSP - potency factor on lateral inflow of sediment
   !     POTFWM - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     POTFW  - ???
   !     SOQS   - ???
   !     SOQSP  - potency factor on outflow of sediment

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

      !         washoff potency factors are allowed to vary throughout the
      !         year
      !         interpolate for the daily value
      !         linearly interpolate potfw between two values from the
      !         monthly array potfwm(12) for this solids associated quality
      !         constituent (no. qsfp)
      !         washoff potency factors do not vary throughout the year.
      !         potfw value has been supplied by the run interpreter
      IF (Vpfwfg == 1) Potfw = dayval(Potfwm(Mon), Potfwm(Nxtmon), Day, Ndays)

   END IF

   !     associate with washoff of solids - units are qty/acre-ivl

   !     if (sosld.eq.0.0) then
   IF ((abs(Sosld)) <= 0.0) THEN
      Soqs = 0.0
   ELSE IF (Sliqsp >= 0.0) THEN
      !         lateral inflow has an effect on washoff potency factor
      Soqsp = Sliqsp * Lifac + Potfw * (1.0 - Lifac)
      Soqs = Sosld * Soqsp
   ELSE
      !         no effect of lateral inflow
      Soqsp = Potfw
      Soqs = Sosld * Potfw
   END IF

END SUBROUTINE washsd
