SUBROUTINE psolid(Outlev)
   USE hspf_scratch_cilsl, ONLY: &
         accsdm, &
         accsdp, &
         drydfg, &
         jeim, &
         keim, &
         messu, &
         remsdm, &
         remsdp, &
         sldif, &
         sldpm1, &
         slds, &
         uunits, &
         vasdfg, &
         vrsdfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for section solids1

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interp output level

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, nval, tbno, tbsb
   REAL, DIMENSION(4) :: rval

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
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION SOLIDS")
   END IF

   !     initialize variables not set is SLDRST
   DO i = 1, 5
      SLdif(i) = 0.0
   END DO

   !     assume day is dry
   DRydfg = 1

   !     process values in table-type sld-parm1
   tbno = 20
   tbsb = 1
   nval = 3
   CALL itable(tbno, tbsb, nval, UUnits, SLdpm1)

   !     process values in table-type sld-parm2
   tbno = 21
   tbsb = 1
   nval = 4
   CALL rtable(tbno, tbsb, nval, UUnits, rval)

   KEim = rval(1)
   JEim = rval(2)
   ACcsdp = rval(3)
   REmsdp = rval(4)

   IF (VAsdfg == 1) THEN
      !       get monthly values of accumulation rate - table-type mon-accum
      tbno = 22
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, ACcsdm)
   END IF

   IF (VRsdfg == 1) THEN
      !       get monthly values of solids removal - table-type mon-remov
      tbno = 23
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, REmsdm)
   END IF

   !     initial solids storage - table-type sld-stor
   tbno = 24
   tbsb = 1
   nval = 1
   CALL rtable(tbno, tbsb, nval, UUnits, rval)
   SLds = rval(1)

   IF (Outlev > 1) THEN
      !       finished processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION SOLIDS")
   END IF

END SUBROUTINE psolid


SUBROUTINE solids
   USE hspf_scratch_cilsl, ONLY: &
         accsdm, &
         accsdp, &
         datim, &
         day, &
         dayfg, &
         delt60, &
         drydfg, &
         ivl1, &
         iwatfg, &
         jeim, &
         keim, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nxtmon, &
         prec, &
         precfp, &
         remsdm, &
         remsdp, &
         sdopfg, &
         slds, &
         slsdfp, &
         slsld, &
         sofp, &
         sosld, &
         ssfp, &
         suro, &
         surs, &
         vasdfg, &
         vrsdfg
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate and remove solids from the impervious land segment

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"IMPLND", "SOLIDS"/

   !  + + + EXTERNALS + + +
   EXTERNAL accum, hreqts, sosld1, sosld2

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get input time series
   !THJU      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   IF (SLsdfp > 0) THEN
      !       lateral input of solids is considered
      SLsld = PAd(SLsdfp + IVl1)
      SLds = SLds + SLsld
   ELSE
      SLsld = 0.0
   END IF

   IF (IWatfg == 0) THEN
      !       read time series supplied by iwater
      !THJ        SURO= PAD(SOFP+IVL1)
      msecnm = "IWATER"
      tsnam = "SURO  "
      CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUro)
      !THJ        SURS= PAD(SSFP+IVL1)
      tsnam = "SURS  "
      CALL hreqts(SSfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUrs)

      !       the above time series are available from iwater
   END IF

   !     washoff solids
   IF (SDopfg == 1) THEN
      !       use method 1
      CALL sosld1(SUro, SUrs, DElt60, KEim, JEim, SLds, SOsld)
   ELSE
      !       use method 2
      CALL sosld2(SUro, DElt60, KEim, JEim, SLds, SOsld)
   END IF

   !     accumulate and remove solids independent of runoff
   CALL accum(DAyfg, PRec, VAsdfg, ACcsdm, REmsdm, VRsdfg, MOn, NXtmon, DAy, NDays, DRydfg, &
         & ACcsdp, REmsdp, SLds)

END SUBROUTINE solids


SUBROUTINE accum(Dayfg, Prec, Vasdfg, Accsdm, Remsdm, Vrsdfg, Mon, Nxtmon, Day, Ndays, Drydfg, &
      & Accsdp, Remsdp, Slds)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate and remove solids independent of runoff.
   !     the calculation is done at the start of each day, if the
   !     previous day was dry

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   REAL, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Vasdfg
   REAL, INTENT(IN), DIMENSION(12) :: Accsdm
   REAL, INTENT(IN), DIMENSION(12) :: Remsdm
   INTEGER, INTENT(IN) :: Vrsdfg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(INOUT) :: Drydfg
   REAL, INTENT(INOUT) :: Accsdp
   REAL, INTENT(INOUT) :: Remsdp
   REAL, INTENT(INOUT) :: Slds

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     PREC   - ???
   !     VASDFG - ???
   !     ACCSDM - ???
   !     REMSDM - ???
   !     VRSDFG - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     DRYDFG - ???
   !     ACCSDP - ???
   !     REMSDP - ???
   !     SLDS   - ???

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

   IF (Dayfg/=0) THEN
      !       it is the first interval of a new day
      IF (Drydfg == 1) THEN
         !         precipitation did not occur during the previous day
         !           accumulation rate of solids is allowed to vary
         !           throughout the year
         !           interpolate for the daily value
         !           linearly interpolate accsdp between two values from the
         !           monthly array accsdm(12)
         !           the accumulation rate does not vary throughout the year.
         !           accsdp value has been supplied by the run interpreter
         IF (Vasdfg == 1) Accsdp = dayval(Accsdm(Mon), Accsdm(Nxtmon), Day, Ndays)

         !           unit-rate of solids removal is allowed
         !           to vary throughout the year
         !           interpolate for the daily value
         !           linearly interpolate remsdp between two values from the
         !           monthly array remsdm(12)
         !           the removal unit-rate does not vary throughout the year.
         !           remsdp value has been supplied by the run interpreter
         IF (Vrsdfg == 1) Remsdp = dayval(Remsdm(Mon), Remsdm(Nxtmon), Day, Ndays)

         !         update storage due to accumulation and removal which
         !         occurs independent of runoff - units are lbs/acre
         Slds = Accsdp + Slds * (1.0 - Remsdp)
         !         precipitation did occur during the previous day, so there
         !         is no accumulation or removal independent of runoff
      END IF

      IF (Prec > 0.0) THEN
         !         there is precipitation on the first interval of the new day
         Drydfg = 0
      ELSE
         !         day is dry so far
         Drydfg = 1
      END IF
      !       it is not the first interval of a new day
   ELSE IF (Prec > 0.0) THEN
      !         it is not a dry day
      Drydfg = 0
   END IF

END SUBROUTINE accum


SUBROUTINE sldacc(Frmrow, Torow)
   USE hspf_scratch_cilsl, ONLY: &
         sdcf1, &
         sldif, &
         slsdfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section solids

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       lateral input flux is being considered and printed
   IF (SLsdfp > 0) SLdif(Torow) = SLdif(Torow) + SLdif(Frmrow)

   SDcf1(Torow) = SDcf1(Torow) + SDcf1(Frmrow)

END SUBROUTINE sldacc


SUBROUTINE sldib
   USE hspf_scratch_cilsl, ONLY: &
         ivl1, &
         sosdfp, &
         sosld
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section solids

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SOsdfp >= 1) PAd(SOsdfp + IVl1) = SOsld

END SUBROUTINE sldib


SUBROUTINE sldip
   USE hspf_scratch_cilsl, ONLY: &
         ivl1, &
         slds, &
         sldsfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section solids

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SLdsfp >= 1) PAd(SLdsfp + IVl1) = SLds

END SUBROUTINE sldip


SUBROUTINE sldprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cilsl, ONLY: &
         bflag, &
         datim, &
         lsno, &
         pflag, &
         sdcf1, &
         sldif, &
         slds, &
         slsdfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units
   !     and print out results.
   !     Note: local arrays have identical sizes and structures to the
   !     corresponding arrays in the osv apart from dropping the
   !     dimension lev for fluxes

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i0, i1
   REAL, DIMENSION(3) :: aprint
   CHARACTER(256), DIMENSION(3) :: chead
   INTEGER, DIMENSION(3) :: clen
   INTEGER, DIMENSION(5) :: exdat
   REAL :: mfacta, pcflx1, psldif, pslds

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     initialize array counter for binary printout
   acnt = 0

   !     assign conversion constant for variables
   IF (Unitfg == 1) THEN
      !       english system
      mfacta = 1.0
   ELSE
      !       metric system
      mfacta = 2.241
   END IF

   !     convert dimensional variables to external units

   !     state variables
   pslds = SLds * mfacta

   !       lateral inflows are being handled
   IF (SLsdfp > 0) psldif = SLdif(Lev) * mfacta

   !     computed fluxes
   pcflx1 = SDcf1(Lev) * mfacta

   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** SOLIDS ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES", 19X, "SOLIDS STORAGE")
      WRITE(Printu, 99003)
      99003 FORMAT(41X, "      SLDS")

      IF (Unitfg == 1) THEN
         WRITE(Printu, 99004)
         99004 FORMAT(41X, "   TONS/AC")
      ELSE
         WRITE(Printu, 99005)
         99005 FORMAT(41X, " TONNES/HA")
      END IF

      WRITE(Printu, 99006) pslds
      99006 FORMAT(41X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      !       compile values for direct access printout
      acnt = acnt + 1
      aprint(acnt) = pslds
      chead(acnt) = "SLDS"
      clen(acnt) = 4
   END IF
   !     fluxes
   IF (SLsdfp > 0) THEN
      !       lateral inflow is considered
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT(/, "   FLUXES", 28X, "SOLIDS WASHOFF      LATERAL INFLOW")
         WRITE(Printu, 99008)
         99008 FORMAT(41X, "     SOSLD", 15X, "SLSLD")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99009)
            99009 FORMAT(31X, 2(10X, "   TONS/AC"))
         ELSE
            WRITE(Printu, 99010)
            99010 FORMAT(31X, 2(10X, " TONNES/HA"))
         END IF

         WRITE(Printu, 99011) pcflx1, psldif
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pcflx1
         chead(acnt) = "SOSLD"
         clen(acnt) = 5
         acnt = acnt + 1
         aprint(acnt) = psldif
         chead(acnt) = "SLSLD"
         clen(acnt) = 5
      END IF
   ELSE
      !       no lateral inflow considered
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99012)
         99012 FORMAT(/, "   FLUXES", 28X, "SOLIDS WASHOFF")
         WRITE(Printu, 99013)
         99013 FORMAT(41X, "     SOSLD")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99014)
            99014 FORMAT(41X, "   TONS/AC")
         ELSE
            WRITE(Printu, 99015)
            99015 FORMAT(41X, " TONNES/HA")
         END IF

         WRITE(Printu, 99011) pcflx1
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pcflx1
         chead(acnt) = "SOSLD"
         clen(acnt) = 5
      END IF
   END IF

   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(4) > 0) THEN
         !         at start of run, write the header
         !          WRITE (BINU) I0,'IMPLND  ',LSNO,'SOLIDS  ',
         !     1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "IMPLND  ", LSno, "SOLIDS  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(4) = -BFlag(4)
      END IF
      !       WRITE (BINU) I1,'IMPLND  ',LSNO,'SOLIDS  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "IMPLND  ", LSno, "SOLIDS  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99011 FORMAT(31X, 2(10X, f10.3))

END SUBROUTINE sldprt


SUBROUTINE sldrst(Lev)
   USE hspf_scratch_cilsl, ONLY: &
         sdcf1, &
         sldif, &
         slsdfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section solids

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SOLIDS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle flux groups containing segment-wide variables

   !       lateral input fluxes are being printed
   IF (SLsdfp > 0) SLdif(Lev) = 0.0

   SDcf1(Lev) = 0.0

END SUBROUTINE sldrst


SUBROUTINE sosld1(Suro, Surs, Delt60, Keim, Jeim, Slds, Sosld)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Warning: this method of computing solids washoff contains a
   !     dimensionally non-homogeneous term (surs + suro). this introduces
   !     additional dependence of the results on the simulation interval
   !     delt. so far, it has only been used with a delt of 15 minutes

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Surs
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Keim
   REAL, INTENT(IN) :: Jeim
   REAL, INTENT(INOUT) :: Slds
   REAL, INTENT(INOUT) :: Sosld

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURO   - surface output
   !     SURS   - ???
   !     DELT60 - simulation time interval in hours
   !     KEIM   - ???
   !     JEIM   - ???
   !     SLDS   - ???
   !     SOSLD  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: arg, stcap

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Washoff solids from the impervious segment using method 1
   IF (Suro > 0.0) THEN
      !       impervious surface runoff occurs, so solids may be removed;
      !       delt60= delt/60
      !       get argument used in transport equations
      arg = Surs + Suro

      !       calculate capacity for removing solids - units
      !       are tons/acre-ivl
      stcap = Delt60 * Keim * (arg / Delt60)**Jeim

      IF (stcap > Slds) THEN
         !         there is insufficient solids storage, base solids
         !         removal on that available, sosld is in tons/acre-ivl
         Sosld = Slds * Suro / arg
      ELSE
         !         there is sufficient solids storage, base solids
         !         removal on the calculated capacity
         Sosld = stcap * Suro / arg
      END IF

      Slds = Slds - Sosld
   ELSE
      !       no runoff occurs, so no removal by runoff
      Sosld = 0.0
   END IF

END SUBROUTINE sosld1


SUBROUTINE sosld2(Suro, Delt60, Keim, Jeim, Slds, Sosld)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Warning: this method of computing solids washoff has not
   !     been tested. but it is dimensionally homogeneous

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Keim
   REAL, INTENT(IN) :: Jeim
   REAL, INTENT(INOUT) :: Slds
   REAL, INTENT(INOUT) :: Sosld

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURO   - surface output
   !     DELT60 - simulation time interval in hours
   !     KEIM   - ???
   !     JEIM   - ???
   !     SLDS   - ???
   !     SOSLD  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: stcap

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Washoff solids from the impervious segment using method 2

   IF (Suro > 0.0) THEN
      !       impervious surface runoff occurs, so solids may be removed;

      !       calculate capacity for removing solids - units
      !       are tons/acre-ivl
      stcap = Delt60 * Keim * (Suro / Delt60)**Jeim

      IF (stcap > Slds) THEN
         !         there is insufficient solids storage, base solids
         !         removal on that available, sosld is in tons/acre-ivl
         Sosld = Slds
         Slds = 0.0
      ELSE
         !         there is sufficient solids storage, base solids
         !         removal on the calculated capacity
         Sosld = stcap
         Slds = Slds - Sosld
      END IF
   ELSE
      !       no runoff occurs, so no removal by runoff
      Sosld = 0.0
   END IF

END SUBROUTINE sosld2
