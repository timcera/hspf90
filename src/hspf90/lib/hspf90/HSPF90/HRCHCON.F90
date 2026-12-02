SUBROUTINE pcons
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_crhco, ONLY: &
         cconcd, &
         cconv, &
         cncf3, &
         cncf4, &
         cnwcnt, &
         coacnm, &
         coadfg, &
         coafxm, &
         con, &
         conid, &
         cqtyid, &
         delt60, &
         messu, &
         mxcon2, &
         mxcons, &
         ncons, &
         rcon, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input to the cons section of the rchres module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4, j, n, retcod
   INTEGER, DIMENSION(1) :: ival
   REAL :: r0
   REAL, DIMENSION(11) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, mdatbl, rtable, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION CONS")
   END IF

   !     initialize month-data input
   i = 12 * MXCONS
   CALL zipr(i, r0, COafxm)
   CALL zipr(i, r0, COacnm)

   !     initialize atmospheric deposition fluxes
   i = 5 * MXCONS
   CALL zipr(i, r0, CNcf3)
   CALL zipr(i, r0, CNcf4)

   !     warning message counter initialization
   j = MXCONS
   n = 0
   CALL zipi(j, n, CNwcnt)

   !     process values in table-type ncons
   i2 = 17
   i4 = 1
   CALL itable(i2, i1, i4, UUnits, ival)
   NCons = ival(1)

   !     table-type cons-ad-flags
   i2 = 18
   i4 = MXCON2
   CALL itable(i2, i1, i4, UUnits, COadfg)

   !     read in month-data tables where necessary
   DO j = 1, NCons
      n = 2 * (j - 1) + 1
      IF (COadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(COadfg(n), COafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from qty/ac.day to qty/ft2.ivl
            DO i = 1, 12
               COafxm(i, j) = COafxm(i, j) * DElt60 / (24.0 * 43560.0)
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from qty/ha.day to qty/m2.ivl
            DO i = 1, 12
               COafxm(i, j) = COafxm(i, j) * DElt60 / (24.0 * 10000.0)
            END DO
         END IF
      END IF
      !         monthly ppn conc must be read, no conversion needed
      IF (COadfg(n + 1) > 0) CALL mdatbl(COadfg(n + 1), COacnm(1, j), retcod)
   END DO

   DO n = 1, NCons
      !       process values in table-type cons-data
      i2 = 19
      i4 = 11
      CALL rtable(i2, n, i4, UUnits, rval)
      DO j = 1, 5
         COnid(j, n) = rval(j)
      END DO
      COn(n) = rval(6)
      CConcd(1, n) = rval(7)
      CConcd(2, n) = rval(8)
      CConv(n) = rval(9)
      CQtyid(1, n) = rval(10)
      CQtyid(2, n) = rval(11)

      !       total storage of conservatives
      RCon(n) = COn(n) * VOl

   END DO
   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION CONS")
   END IF

END SUBROUTINE pcons


SUBROUTINE cons
   USE hspf_scratch_crhco, ONLY: &
         cconv, &
         coacfp, &
         coacnm, &
         coaddr, &
         coadep, &
         coadfg, &
         coadwt, &
         coaffp, &
         coafxm, &
         con, &
         datim, &
         day, &
         eovol, &
         erovol, &
         hydrfg, &
         icnfp, &
         icon, &
         ivl1, &
         messu, &
         mon, &
         msgfl, &
         ncons, &
         ndays, &
         nexits, &
         nxtmon, &
         ocon, &
         prec, &
         precfp, &
         rchno, &
         rcon, &
         rocon, &
         safp, &
         sarea, &
         sovol, &
         srovol, &
         vol, &
         vols
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate behavior of conservative constituents; calculate
   !     concentration of conservative constituents after advection

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: coadcn, coadfx, incon
   INTEGER :: flgval, fpt, i, n, reqfg
   CHARACTER(6) :: opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"RCHRES", "CONS  ", "HYDR  "/

   !  + + + EXTERNALS + + +
   EXTERNAL advect, hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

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
      CALL hreqts(SAfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SArea)
   END IF

   DO i = 1, NCons
      !       get inflowing material from pad
      fpt = ICnfp(i)

      IF (fpt > 0) THEN
         ICon(i) = PAd(fpt + IVl1)
         !         convert inflow to internal units
         ICon(i) = ICon(i) * CConv(i)
      ELSE
         ICon(i) = 0.0
      END IF

      !       compute atmospheric deposition influx
      n = 2 * (i - 1) + 1
      !       dry deposition
      IF (COadfg(n) <= -1) THEN
         !THJ          COADDR(I)= SAREA*CCONV(I)*PAD(COAFFP(I)+IVL1)
         reqfg = 4
         tsnam = "COADFX"
         opfgnm = "COADFG"
         CALL hreqts(COaffp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, COadfg(n), coadfx)
         COaddr(i) = SArea * CConv(i) * coadfx
      ELSE IF (COadfg(n) >= 1) THEN
         COaddr(i) = SArea * CConv(i) * dayval(COafxm(MOn, i), COafxm(NXtmon, i), DAy, NDays)
      ELSE
         COaddr(i) = 0.0
      END IF
      !       wet deposition
      IF (COadfg(n + 1) <= -1) THEN
         !THJ          COADWT(I)= PREC*SAREA*PAD(COACFP(I)+IVL1)
         reqfg = 4
         tsnam = "COADCN"
         opfgnm = "COADFG"
         CALL hreqts(COacfp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, COadfg(n + 1), coadcn)
         COadwt(i) = PRec * SArea * coadcn
      ELSE IF (COadfg(n + 1) >= 1) THEN
         COadwt(i) = PRec * SArea * dayval(COacnm(MOn, i), COacnm(NXtmon, i), DAy, NDays)
      ELSE
         COadwt(i) = 0.0
      END IF
      COadep(i) = COaddr(i) + COadwt(i)

      incon = ICon(i) + COadep(i)

      CALL advect(incon, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, COn(i), ROcon(i), &
            & OCon(1, i))
      RCon(i) = COn(i) * VOl
   END DO

END SUBROUTINE cons


SUBROUTINE conacc(Frmrow, Torow)
   USE hspf_scratch_crhco, ONLY: &
         cncf1, &
         cncf2, &
         cncf3, &
         cncf4, &
         cnif, &
         ncons, &
         nexits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module section cons for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle flux groups dealing with reach-wide variables
   CALL accvec(NCons, CNif(1, Frmrow), CNif(1, Torow))
   CALL accvec(NCons, CNcf1(1, Frmrow), CNcf1(1, Torow))
   CALL accvec(NCons, CNcf3(1, Frmrow), CNcf3(1, Torow))
   CALL accvec(NCons, CNcf4(1, Frmrow), CNcf4(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, NCons
         CALL accvec(NExits, CNcf2(1, i, Frmrow), CNcf2(1, i, Torow))
      END DO
   END IF

END SUBROUTINE conacc


SUBROUTINE conprt(Lev, Printu, Unitfg, Binu)
   USE hspf_scratch_crhco, ONLY: &
         bflag, &
         cconcd, &
         cconv, &
         cncf1, &
         cncf2, &
         cncf3, &
         cncf4, &
         cnif, &
         cnst, &
         cnwcnt, &
         coadfg, &
         con, &
         conid, &
         cqtyid, &
         datim, &
         messu, &
         msgfl, &
         ncons, &
         nexits, &
         pflag, &
         rchno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance and print out results
   !     Note: local arrays have same dimensions as corresponding arrays
   !       in osv, except for dropping of dimension lev, where applicable

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, ix, j, jlen, padfg
   REAL, DIMENSION((6 + NExits) * 10) :: aprint
   CHARACTER(256), DIMENSION((6 + NExits) * 10) :: chead
   INTEGER, DIMENSION((6 + NExits) * 10) :: clen
   REAL :: condif, conin, facta, padtot, pcflx1, pcflx3, pcflx4, piflx, prcon, prcons
   CHARACTER(20) :: conname
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(5) :: pcflx2
   CHARACTER(8) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** CONS ***")
   END IF

   i0 = 0
   i1 = 1
   i2 = 2
   padtot = 0.0
   acnt = 0

   DO i = 1, NCons
      WRITE(conname, 99005)(COnid(j, i), j = 1, 5)
      99005 FORMAT(5A4)
      conname = adjustl(conname)

      !       convert variables to external units
      facta = 1.0 / CConv(i)
      !       rchres-wide variables
      piflx = CNif(i, Lev) * facta
      !       storages
      prcon = REAL(CNst(i, 1) * facta, KIND=KIND(prcon))
      prcons = REAL(CNst(i, Lev) * facta, KIND=KIND(prcons))
      !       computed fluxes
      pcflx1 = CNcf1(i, Lev) * facta

      padfg = 0
      j = (i - 1) * 2 + 1
      IF ((COadfg(j)/=0) .OR. (COadfg(j + 1)/=0)) padfg = 1

      IF (padfg == 1) THEN
         IF (COadfg(j)/=0) THEN
            pcflx3 = CNcf3(i, Lev) * facta
         ELSE
            pcflx3 = 0.0
         END IF
         IF (COadfg(j + 1)/=0) THEN
            pcflx4 = CNcf4(i, Lev) * facta
         ELSE
            pcflx4 = 0.0
         END IF
         padtot = pcflx3 + pcflx4
      END IF

      !         exit-specific variables
      IF (NExits > 1) CALL trnvec(NExits, CNcf2(1, i, Lev), facta, 0.0, pcflx2)

      !       do printout on unit printu
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99002) i, (COnid(j, i), j = 1, 5)
         99002 FORMAT(/, "   CONSERVATIVE NO.", i3, 9X, 5A4)
         WRITE(Printu, 99003)
         99003 FORMAT(/, "   STATE VARIABLE")
         WRITE(Printu, 99004)(CConcd(j, i), j = 1, 2), COn(i)
         99004 FORMAT("     CONCENTRATION  ", "(", 2A4, ")", 1X, 1PE10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = REAL(COn(i), KIND=KIND(aprint(acnt)))
         chead(acnt) = conname
         chead(acnt) = trim(chead(acnt)) // "-CONC"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      IF (NExits > 1) THEN
         IF (padfg == 0) THEN
            IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
               WRITE(Printu, 99006)(CQtyid(j, i), j = 1, 2)
               99006 FORMAT(/, "   FLUXES  (", 2A4, ")", 15X, "TOTAL     TOTAL", 4X, &
                     &"INDIVIDUAL GATE OUTFLOWS (OCON)")
               WRITE(Printu, 99007)(j, j = 1, NExits)
               WRITE(Printu, 99008)
               99008 FORMAT(" ", 36X, "ICON     ROCON", 16X, "OCON")
               WRITE(Printu, 99009) piflx, pcflx1, (pcflx2(j), j = 1, NExits)
            END IF
            IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
               acnt = acnt + 1
               aprint(acnt) = piflx
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-ICON"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pcflx1
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-ROCON"
               clen(acnt) = len_trim(chead(acnt))
               DO j = 1, NExits
                  CALL intchr(j, i2, i1, jlen, cstr)
                  acnt = acnt + 1
                  aprint(acnt) = pcflx2(j)
                  chead(acnt) = conname
                  chead(acnt) = trim(chead(acnt)) // "-OCON-"
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END IF
         ELSE
            IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
               WRITE(Printu, 99010)(CQtyid(j, i), j = 1, 2)
               99010 FORMAT(/, "   FLUXES  (", 2A4, ")", 10X, "<---ATMOSPHERIC DEPOSITION", &
                     &"--->     OTHER     TOTAL    INDIVIDUAL GATE OUTFLOWS", " (OCON)")
               WRITE(Printu, 99011)(j, j = 1, NExits)
               WRITE(Printu, 99012)
               99012 FORMAT(" ", 34X, "COADDR    COADWT   ATM DEP      ICON", "     ROCON", 16X, &
                     & "OCON")
               WRITE(Printu, 99009) pcflx3, pcflx4, padtot, piflx, pcflx1, &
                     & (pcflx2(j), j = 1, NExits)
            END IF
            IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
               acnt = acnt + 1
               aprint(acnt) = pcflx3
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-COADDR"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pcflx4
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-COADWT"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = padtot
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-ATMDEP"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = piflx
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-ICON"
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pcflx1
               chead(acnt) = conname
               chead(acnt) = trim(chead(acnt)) // "-ROCON"
               clen(acnt) = len_trim(chead(acnt))
               DO j = 1, NExits
                  CALL intchr(j, i2, i1, jlen, cstr)
                  acnt = acnt + 1
                  aprint(acnt) = pcflx2(j)
                  chead(acnt) = conname
                  chead(acnt) = trim(chead(acnt)) // "-OCON-"
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END IF
         END IF
         !         single exit
      ELSE IF (padfg == 0) THEN
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99013)(CQtyid(j, i), j = 1, 2)
            99013 FORMAT(/, "   FLUXES  ", "(", 2A4, ")", 15X, "TOTAL     TOTAL")
            WRITE(Printu, 99007)
            WRITE(Printu, 99014)
            99014 FORMAT(" ", 36X, "ICON     ROCON")
            WRITE(Printu, 99009) piflx, pcflx1
         END IF
         IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = piflx
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ICON"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx1
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ROCON"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      ELSE
         IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
            WRITE(Printu, 99015)(CQtyid(j, i), j = 1, 2)
            99015 FORMAT(/, "   FLUXES  (", 2A4, ")", 10X, "<---ATMOSPHERIC DEPOSITION", &
                  &"--->     OTHER     TOTAL")
            WRITE(Printu, 99011)
            WRITE(Printu, 99016)
            99016 FORMAT(" ", 34X, "COADDR    COADWT   ATM DEP      ICON", "     ROCON")
            WRITE(Printu, 99009) pcflx3, pcflx4, padtot, piflx, pcflx1
         END IF
         IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
            acnt = acnt + 1
            aprint(acnt) = pcflx3
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-COADDR"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx4
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-COADWT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ATMDEP"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = piflx
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ICON"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcflx1
            chead(acnt) = conname
            chead(acnt) = trim(chead(acnt)) // "-ROCON"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF

      !       material balance check
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(unitid, 99017)(CQtyid(j, i), j = 1, 2)
         99017 FORMAT(2A4)
      END IF

      !       calculate net quantity of conservative entering rchres
      conin = piflx + padtot
      condif = conin - pcflx1

      j = 3
      CALL balchk(j, RChno, DAtim, MEssu, Printu, MSgfl, prcons, prcon, conin, condif, unitid, i1, &
            & CNwcnt(i))

   END DO

   IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
      !         write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(3) > 0) THEN
         !           at start of run, write the header
         !           WRITE (BINU) I0,'RCHRES  ',RCHNO,'CONS    ',
         !    1            (CLEN(J),(CHEAD(J)(K:K),K=1,CLEN(J)),J=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "CONS    ", acnt, clen, chead)
         !           set bflag to negative to not write headers anymore
         BFlag(3) = -BFlag(3)
      END IF
      !         WRITE (BINU) I1,'RCHRES  ',RCHNO,'CONS    ',UNITFG,
      !    1                 LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "CONS    ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99007 FORMAT(" ", 34X, "INFLOW   OUTFLOW", 5I10)
   99009 FORMAT(" ", 30X, 10(1PE10.3))
   99011 FORMAT(" ", 37X, "DRY       WET     TOTAL    INFLOW", "   OUTFLOW", 5I10)

END SUBROUTINE conprt


SUBROUTINE conrst(Lev)
   USE hspf_scratch_crhco, ONLY: &
         cncf1, &
         cncf2, &
         cncf3, &
         cncf4, &
         cnif, &
         cnst, &
         ncons, &
         nexits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for module section c1s

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle flux groups dealing with reach-wide variables
   CALL setvec(NCons, 0.0, CNif(1, Lev))
   CALL setvec(NCons, 0.0, CNcf1(1, Lev))
   CALL setvec(NCons, 0.0, CNcf3(1, Lev))
   CALL setvec(NCons, 0.0, CNcf4(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, NCons
         CALL setvec(NExits, 0.0, CNcf2(1, i, Lev))

      END DO
   END IF

   !     keep present conservative storages in state variable array
   !     used for material balance check
   DO i = 1, NCons
      CNst(i, Lev) = CNst(i, 1)
   END DO

END SUBROUTINE conrst


SUBROUTINE consrb
   USE hspf_scratch_crhco, ONLY: &
         cconv, &
         coaddr, &
         coaddx, &
         coadep, &
         coadpx, &
         coadwt, &
         coadwx, &
         icon, &
         ivl1, &
         ncons, &
         nexits, &
         ocnfp, &
         ocon, &
         rccnfp, &
         rocnfp, &
         rocon
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section cons

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO l = 1, NCons
      !         convert outflow to external units
      IF (ROcnfp(l) >= 1) PAd(ROcnfp(l) + IVl1) = ROcon(l) / CConv(l)
      !         convert inflow to external units
      IF (RCcnfp(l) >= 1) PAd(RCcnfp(l) + IVl1) = ICon(l) / CConv(l)
      IF (COaddx(l) >= 1) PAd(COaddx(l) + IVl1) = COaddr(l) / CConv(l)
      IF (COadwx(l) >= 1) PAd(COadwx(l) + IVl1) = COadwt(l) / CConv(l)
      IF (COadpx(l) >= 1) PAd(COadpx(l) + IVl1) = COadep(l) / CConv(l)

      IF (NExits > 1) THEN
         DO i = 1, NExits
            IF (OCnfp(i, l) >= 1) PAd(OCnfp(i, l) + IVl1) = OCon(i, l) / CConv(l)
         END DO
      END IF
   END DO

END SUBROUTINE consrb


SUBROUTINE consrp
   USE hspf_scratch_crhco, ONLY: &
         cnfp, &
         con, &
         ivl1, &
         ncons
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section cons

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION CONS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO l = 1, NCons
      IF (CNfp(l) >= 1) PAd(CNfp(l) + IVl1) = REAL(COn(l), KIND=KIND(PAd(CNfp(l) + IVl1)))
   END DO

END SUBROUTINE consrp
