SUBROUTINE ptracr
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cpltr, ONLY: &
         delt60, &
         messu, &
         tracid, &
         tracnm, &
         tradfg, &
         trafxm, &
         trcfx3, &
         trcfx4, &
         trst1, &
         trsu, &
         trwcnt, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section tracer

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4, j, k, n, retcod
   REAL :: r0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99003 FORMAT(/, " STORAGES IN BLOCK", i3)
   99004 FORMAT(/, "  SURFACE    UPPER   INTERFLOW")
   99005 FORMAT("   LAYER     LAYER    STORAGE")
   99006 FORMAT(" ", 1P3E10.3)

   EXTERNAL itable, mdatbl, rtable, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION TRACER")
   END IF

   !     initialize month-data input
   i = 24
   CALL zipr(i, r0, TRafxm)
   CALL zipr(i, r0, TRacnm)

   !     initialize atmospheric deposition fluxes
   i = 10
   CALL zipr(i, r0, TRcfx3)
   CALL zipr(i, r0, TRcfx4)

   !     warning message counter initialization
   TRwcnt(1) = 0

   !     get atmospheric deposition flags - table-type trac-ad-flags
   i2 = 144
   i4 = 4
   CALL itable(i2, i1, i4, UUnits, TRadfg)

   !     read in month-data tables where necessary
   DO j = 1, 2
      n = 2 * (j - 1) + 1
      IF (TRadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(TRadfg(n), TRafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         !         from lb/ac.day to lb/ac.ivl or from kg/ha.day to kg/ha.ivl
         DO k = 1, 12
            TRafxm(k, j) = TRafxm(k, j) * DElt60 / 24.0
         END DO
      END IF
      IF (TRadfg(n + 1) > 0) THEN
         !         monthly ppn conc must be read
         CALL mdatbl(TRadfg(n + 1), TRacnm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from mg/l to lb/ac.in
            DO k = 1, 12
               TRacnm(k, j) = TRacnm(k, j) * 0.226635
            END DO
         ELSE IF (UUnits == 2) THEN
            !             convert from mg/l to kg/ha.in
            DO k = 1, 12
               TRacnm(k, j) = TRacnm(k, j) * 0.01
            END DO
         END IF
      END IF
   END DO

   !     table-type trac-id
   i2 = 145
   i4 = 5
   CALL rtable(i2, i1, i4, UUnits, TRacid)

   !     initial storages
   IF (OUtlev > 2) THEN
      !       segment wide message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " SEGMENT-WIDE STORAGES")
   END IF
   i2 = 146
   i4 = 3
   CALL rtable(i2, i1, i4, UUnits, TRst1(1))

   !     lower and active groundwater layer storages - table-type
   !     tra-substor
   i2 = 147
   i4 = 2
   CALL rtable(i2, i1, i4, UUnits, TRst1(4))

   !     determine total storage in the system
   TRsu = 0.0
   DO i = 1, 5
      TRsu = TRsu + TRst1(i)
   END DO

   IF (OUtlev > 2) THEN
      !       storage message
      WRITE(MEssu, 99007) TRsu
      99007 FORMAT(/, " TOTAL STORAGE IN THE SEGMENT: ", 1PE10.3)
   END IF

   IF (OUtlev > 1) THEN
      !       finished processing message
      WRITE(MEssu, 99008)
      99008 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION TRACER")
   END IF

END SUBROUTINE ptracr


!     4.2(1).12

SUBROUTINE tracer
   USE hspf_scratch_cpltr, ONLY: &
         atrsu, &
         datim, &
         day, &
         frac, &
         fracfp, &
         itrsu, &
         ivl1, &
         litrs, &
         litrsx, &
         lsno, &
         ltrsu, &
         messu, &
         mon, &
         msgfl, &
         mst, &
         mstfp, &
         mstlfg, &
         ndays, &
         nitrfg, &
         nxtmon, &
         pestfg, &
         phosfg, &
         potrs, &
         prec, &
         precfp, &
         sstrs, &
         strsu, &
         tracfp, &
         tracnm, &
         traddr, &
         tradep, &
         tradfg, &
         tradwt, &
         traffp, &
         trafxm, &
         trsu, &
         tstrs, &
         utrsu
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate movement of a tracer

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, i, j, n, reqfg
   CHARACTER(6) :: opfgnm, tsnam
   REAL :: tradcn, tradfx

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"PERLND", "TRACER", "MSTLAY"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, submov, topmov

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (MStlfg == 0 .AND. PEstfg == 0 .AND. NItrfg == 0 .AND. PHosfg == 0) THEN
      !       read time series supplied by mstlay
      reqfg = 3
      tsnam = "MST   "
      DO j = 1, 5
         !THJ          MST(J)= PAD(MSTFP(J)+IVL1)
         CALL hreqts(MStfp(j), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, flgval, MSt(j))
      END DO

      tsnam = "FRAC  "
      DO j = 1, 8
         !THJ          FRAC(J)= PAD(FRACFP(J)+IVL1)
         CALL hreqts(FRacfp(j), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, flgval, FRac(j))
      END DO
      !       the above time series are available from mstlay or
      !       other agri-chemical sections

   END IF
   !THJ      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   !     get lateral inflows
   DO i = 1, 5
      IF (LItrsx(i) >= 1) THEN
         !         lateral inflow of solution phosphate
         LItrs(i) = PAd(LItrsx(i) + IVl1)
      ELSE
         LItrs(i) = 0.0
      END IF
   END DO

   !     compute atmospheric deposition influx
   DO i = 1, 2
      n = 2 * (i - 1) + 1
      !       dry deposition
      IF (TRadfg(n) <= -1) THEN
         !THJ          TRADDR(I)= PAD(TRAFFP(I)+IVL1)
         reqfg = 4
         opfgnm = "TRADFG"
         tsnam = "TRADFX"
         tssub(1) = i
         CALL hreqts(TRaffp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, TRadfg(n), tradfx)
         TRaddr(i) = tradfx
      ELSE IF (TRadfg(n) >= 1) THEN
         TRaddr(i) = dayval(TRafxm(MOn, i), TRafxm(NXtmon, i), DAy, NDays)
      ELSE
         TRaddr(i) = 0.0
      END IF
      !       wet deposition
      IF (TRadfg(n + 1) <= -1) THEN
         !THJ          TRADWT(I)= PREC*PAD(TRACFP(I)+IVL1)
         reqfg = 4
         opfgnm = "TRADFG"
         tsnam = "TRADWT"
         tssub(1) = i
         CALL hreqts(TRacfp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, TRadfg(n + 1), tradcn)
         TRadwt(i) = PRec * tradcn
      ELSE IF (TRadfg(n + 1) >= 1) THEN
         TRadwt(i) = PRec * dayval(TRacnm(MOn, i), TRacnm(NXtmon, i), DAy, NDays)
      ELSE
         TRadwt(i) = 0.0
      END IF
      TRadep(i) = TRaddr(i) + TRadwt(i)
   END DO
   tssub(1) = 1

   !     update storages for atmospheric deposition
   STrsu = STrsu + LItrs(1) + TRadep(1)
   UTrsu = UTrsu + LItrs(2) + TRadep(2)
   ITrsu = ITrsu + LItrs(3)

   !     move tracer with water in the topsoil layers
   CALL topmov(FRac, STrsu, UTrsu, ITrsu, TStrs)

   !     add lateral inflows
   LTrsu = LTrsu + LItrs(4)
   ATrsu = ATrsu + LItrs(5)

   !     transport tracer in the subsurface layers
   CALL submov(TStrs(3), FRac(6), FRac(7), FRac(8), LTrsu, ATrsu, SStrs)

   !     find total tracer outflow
   POtrs = TStrs(1) + TStrs(5) + SStrs(3)

   !     total tracer in storage
   TRsu = STrsu + UTrsu + ITrsu + LTrsu + ATrsu

END SUBROUTINE tracer


!     4.2(1).15.1.9

SUBROUTINE tracc(Frmrow, Torow)
   USE hspf_scratch_cpltr, ONLY: &
         trcfx1, &
         trcfx2, &
         trcfx3, &
         trcfx4, &
         trlif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section tracer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i3, i5

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i5 = 5

   CALL accvec(i5, TRlif(1, Frmrow), TRlif(1, Torow))

   CALL accvec(i5, TRcfx1(1, Frmrow), TRcfx1(1, Torow))

   CALL accvec(i3, TRcfx2(1, Frmrow), TRcfx2(1, Torow))

   DO i = 1, 2
      TRcfx3(i, Torow) = TRcfx3(i, Torow) + TRcfx3(i, Frmrow)
      TRcfx4(i, Torow) = TRcfx4(i, Torow) + TRcfx4(i, Frmrow)
   END DO

END SUBROUTINE tracc


!     4.2(1).14.9

SUBROUTINE tracpb
   USE hspf_scratch_cpltr, ONLY: &
         ivl1, &
         potrfp, &
         potrs, &
         sstrfp, &
         sstrs, &
         traddr, &
         traddx, &
         tradep, &
         tradpx, &
         tradwt, &
         tradwx, &
         tstrfp, &
         tstrs
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section TRACER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section tracer
   DO j = 1, 5
      IF (TStrfp(j) >= 1) PAd(TStrfp(j) + IVl1) = TStrs(j)
   END DO

   DO j = 1, 3
      IF (SStrfp(j) >= 1) PAd(SStrfp(j) + IVl1) = SStrs(j)
   END DO

   DO j = 1, 2
      IF (TRaddx(j) >= 1) PAd(TRaddx(j) + IVl1) = TRaddr(j)
      IF (TRadwx(j) >= 1) PAd(TRadwx(j) + IVl1) = TRadwt(j)
      IF (TRadpx(j) >= 1) PAd(TRadpx(j) + IVl1) = TRadep(j)
   END DO

   IF (POtrfp >= 1) PAd(POtrfp + IVl1) = POtrs

END SUBROUTINE tracpb


!     4.2(1).13.12

SUBROUTINE tracpt
   USE hspf_scratch_cpltr, ONLY: &
         atrsfp, &
         atrsu, &
         itrsfp, &
         itrsu, &
         ivl1, &
         ltrsfp, &
         ltrsu, &
         strsfp, &
         strsu, &
         trsu, &
         trsufp, &
         utrsfp, &
         utrsu
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section TRACER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section tracer
   IF (STrsfp >= 1) PAd(STrsfp + IVl1) = STrsu

   IF (UTrsfp >= 1) PAd(UTrsfp + IVl1) = UTrsu

   IF (ITrsfp >= 1) PAd(ITrsfp + IVl1) = ITrsu

   IF (LTrsfp >= 1) PAd(LTrsfp + IVl1) = LTrsu

   IF (ATrsfp >= 1) PAd(ATrsfp + IVl1) = ATrsu

   IF (TRsufp >= 1) PAd(TRsufp + IVl1) = TRsu

END SUBROUTINE tracpt


!     4.2(1).15.2.12

SUBROUTINE traprt(Lev, Printu, Agmaid, Mfacta, Mfactb, Unitfg, Binu)
   USE hspf_scratch_cpltr, ONLY: &
         bflag, &
         datim, &
         litrsx, &
         lsno, &
         messu, &
         msgfl, &
         pflag, &
         tottr, &
         tracid, &
         tradfg, &
         trcfx1, &
         trcfx2, &
         trcfx3, &
         trcfx4, &
         trlif, &
         trst1, &
         trwcnt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, and
   !     produce printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   CHARACTER(8), INTENT(IN) :: Agmaid
   REAL, INTENT(IN) :: Mfacta
   REAL, INTENT(IN) :: Mfactb
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     AGMAID - ???
   !     MFACTA - ???
   !     MFACTB - ???
   !     UNITFG - ???
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, adfg, i, i0, i1, i3, i5, latfg, n
   REAL, DIMENSION(21) :: aprint
   CHARACTER(8), DIMENSION(2) :: cadtot, ccflx3, ccflx4
   CHARACTER(8), DIMENSION(5) :: ccflx1, cstat
   CHARACTER(8), DIMENSION(3) :: ccflx2
   CHARACTER(256), DIMENSION(21) :: chead
   INTEGER, DIMENSION(21) :: clen
   INTEGER, DIMENSION(5) :: exdat
   REAL :: matdif, matin, padall, plitrs, ppotrs, pstor, pstors, total
   REAL, DIMENSION(2) :: padtot, pcflx3, pcflx4
   REAL, DIMENSION(5) :: pcflx1, plifx, pstat
   REAL, DIMENSION(3) :: pcflx2
   CHARACTER(20) :: tracname
   CHARACTER(8) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   99010 FORMAT("     LATERAL INFLOWS              SURFACE     UPPER", &
         &" INTERFLOW     LOWER ACTIVE GW     TOTAL")
   99011 FORMAT(31X, "    SLITRS    ULITRS    ILITRS    LLITRS", "    ALITRS    TLITRS")
   99012 FORMAT(31X, 1P6E10.3, /)

   EXTERNAL balchk, binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i5 = 5

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat(1) = " - SURFACE STORAGE"
   cstat(2) = " - UPPER PRINCIPAL STORAGE"
   cstat(3) = " - INTERFLOW STORAGE"
   cstat(4) = " - LOWER STORAGE"
   cstat(5) = " - ACTIVE GW STORAGE"
   ccflx3(1) = "ATMOSPHERIC DEPOSITION - SURFACE LAYER - DRY"
   ccflx3(2) = "ATMOSPHERIC DEPOSITION - UPPER LAYER - DRY"
   ccflx4(1) = "ATMOSPHERIC DEPOSITION - SURFACE LAYER - WET"
   ccflx4(2) = "ATMOSPHERIC DEPOSITION - UPPER LAYER - WET"
   cadtot(1) = "ATMOSPHERIC DEPOSITION - SURFACE LAYER - TOTAL"
   cadtot(2) = "ATMOSPHERIC DEPOSITION - UPPER LAYER - TOTAL"
   ccflx1(1) = "SOTRS"
   ccflx1(2) = "SPTRS"
   ccflx1(3) = "UPTRS"
   ccflx1(4) = "IITRS"
   ccflx1(5) = "IOTRS"
   ccflx2(1) = "LPTRS"
   ccflx2(2) = "LDPTRS"
   ccflx2(3) = "AOTRS"
   WRITE(tracname, 99005)(TRacid(i), i = 1, 5)
   99005 FORMAT(5A4)
   tracname = adjustl(tracname)

   IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", "*** TRACER ***")

      !       print headings on unit printu
      WRITE(Printu, 99002) Agmaid
      99002 FORMAT(/, " ", "  STATE VARIABLES   ", a8)
      WRITE(Printu, 99003)
      99003 FORMAT(" ", "    STORAGES BY LAYERS", 11X, "SURFACE", 5X, &
            &"UPPER PRINCIPAL  UPPER TRANS(INTER)     LOWER", "  ACTIVE GROUNDWATER", 15X, &
            &"TOTAL")
   END IF

   CALL trnvec(i5, TRst1, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5)
   IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
      WRITE(Printu, 99004) TRacid, pstat, total
      99004 FORMAT(" ", 6X, 5A4, 4X, f10.3, 10X, f10.3, 10X, 2F10.3, 2(10X, f10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(12)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(tracname) // cstat(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = trim(tracname) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
      WRITE(Printu, 99006) Agmaid
      99006 FORMAT(/, "   FLUXES", 12X, a8)
   END IF

   latfg = 0
   adfg = 0
   DO n = 1, 5
      IF (LItrsx(n) >= 1) latfg = 1
   END DO
   DO i = 1, 2
      n = 2 * (i - 1) + 1
      IF ((TRadfg(n)/=0) .OR. (TRadfg(n + 1)/=0)) adfg = 1
   END DO

   padall = 0.0
   IF (adfg == 1) THEN
      DO i = 1, 2
         n = 2 * (i - 1) + 1
         IF (TRadfg(n)/=0) THEN
            pcflx3(i) = TRcfx3(i, Lev) * Mfacta
         ELSE
            pcflx3(i) = 0.0
         END IF
         IF (TRadfg(n + 1)/=0) THEN
            pcflx4(i) = TRcfx4(i, Lev) * Mfacta
         ELSE
            pcflx4(i) = 0.0
         END IF
         padtot(i) = pcflx3(i) + pcflx4(i)
         padall = padall + padtot(i)
      END DO

      IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT("     ATMOSPHERIC DEPOSITION    <-------SURFACE", &
               &" LAYER--------><------UPPER LAYER PRIN------>")
         WRITE(Printu, 99008)
         99008 FORMAT(31X, "       DRY       WET     TOTAL       DRY", "       WET     TOTAL")
         WRITE(Printu, 99009) pcflx3(1), pcflx4(1), padtot(1), pcflx3(2), pcflx4(2), padtot(2)
         99009 FORMAT(31X, 6(1PE10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(12)) <= Lev) THEN
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx4(i)
            chead(acnt) = ccflx4(i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(i)
            chead(acnt) = cadtot(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

   END IF

   plitrs = 0.0
   IF (latfg == 1) THEN
      !       lateral inflows to print
      DO n = 1, 5
         plifx(n) = TRlif(n, Lev) * Mfacta
         plitrs = plitrs + plifx(n)
      END DO

   END IF
   IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
      WRITE(Printu, 99013)
      99013 FORMAT("     FLOWS (ALL IN SOLUTION)   <--SURFACE LAYER--->", &
            &"<-UPPER LAYER PRIN-> INTERFLOW<---LOWER LAYER----> GRNDWATER", 15X, "TOTAL")
      WRITE(Printu, 99014)
      99014 FORMAT(" ", 30X, "   OUTFLOW      PERC      PERC  TO TRANS   ", &
            &"OUTFLOW      PERC DEEP PERC   OUTFLOW", 13X, "OUTFLOW")
      WRITE(Printu, 99015) TRacid
      99015 FORMAT(" ", 6X, 5A4, 9X, "SOTRS     SPTRS     UPTRS     IITRS", 5X, &
            &"IOTRS     LPTRS    LDPTRS     AOTRS", 15X, "POTRS")
   END IF
   CALL trnvec(i5, TRcfx1(1, Lev), Mfacta, Mfactb, pcflx1)

   CALL trnvec(i3, TRcfx2(1, Lev), Mfacta, Mfactb, pcflx2)

   ppotrs = pcflx1(1) + pcflx1(5) + pcflx2(3)

   IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
      WRITE(Printu, 99016) pcflx1, pcflx2, ppotrs
      99016 FORMAT(" ", 30X, 8(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(12)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcflx2(i)
         chead(acnt) = ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = ppotrs
      chead(acnt) = "POTRS"
      clen(acnt) = 5
   END IF

   !     tracer balance check and report
   IF (Unitfg == 1) THEN
      !       english
      unitid = "   LB/AC"
   ELSE
      !       metric
      unitid = "   KG/HA"
   END IF

   !     convert storages to external units for balance
   pstors = TOttr(Lev) * Mfacta + Mfactb
   pstor = TOttr(1) * Mfacta + Mfactb

   !     find the net output of tracer from the pls
   matin = padall + plitrs
   matdif = matin - ppotrs - pcflx2(2)

   CALL balchk(i1, LSno, DAtim, MEssu, Printu, MSgfl, pstors, pstor, matin, matdif, unitid, i1, &
         & TRwcnt(1))

   IF (Binu > 0 .AND. abs(BFlag(12)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(12) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'TRACER  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "TRACER  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(12) = -BFlag(12)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'TRACER  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "TRACER  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE traprt


!     4.2(1).15.3.9

SUBROUTINE trrst(Lev)
   USE hspf_scratch_cpltr, ONLY: &
         tottr, &
         trcfx1, &
         trcfx2, &
         trcfx3, &
         trcfx4, &
         trlif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variablesc
   !     used in material balance check for section tracer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION TRACER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i3, i5

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i5 = 5
   !     set flux accumulators to zero

   CALL setvec(i5, 0.0, TRlif(1, Lev))

   CALL setvec(i5, 0.0, TRcfx1(1, Lev))

   CALL setvec(i3, 0.0, TRcfx2(1, Lev))

   DO i = 1, 2
      TRcfx3(i, Lev) = 0.0
      TRcfx4(i, Lev) = 0.0
   END DO

   !     keep storage in state variable used for
   !     material balance check

   TOttr(Lev) = TOttr(1)

END SUBROUTINE trrst
