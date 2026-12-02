SUBROUTINE ppstmp
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cplst, ONLY: &
         asltm, &
         bsltm, &
         lgtp1, &
         lgtp1m, &
         lgtp2m, &
         lgtvfg, &
         messu, &
         ptpm1, &
         ptst1, &
         ptst2, &
         sltvfg, &
         tsopfg, &
         ultp1, &
         ultp1m, &
         ultp2, &
         ultp2m, &
         ultvfg, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section pstemp

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PSTEMP1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, i2, i4, j, rdflag

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: celsus

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PSTEMP")
   END IF

   !     process values in table-type pstemp-parm1
   i2 = 47
   i4 = 4
   CALL itable(i2, i1, i4, UUnits, PTpm1)

   !     check to see if we need to read pstemp-parm2
   rdflag = 0
   DO j = 1, 3
      !         parm is constant - need table
      IF (PTpm1(j) == 0) rdflag = 1
   END DO

   IF (rdflag == 1) THEN
      !       process values in table-type pstemp-parm2
      i2 = 48
      IF (TSopfg == 1) THEN
         !         lgtp2 not used - only get first 5 values
         i4 = 5
      ELSE
         !         need lgtp2
         i4 = 6
      END IF
      CALL rtable(i2, i1, i4, UUnits, PTst2)
   ELSE
      !       dummy values until dayval is called on first interval
      DO j = 1, 6
         PTst2(j) = 0.0
      END DO
   END IF

   !     convert to internal units
   IF (UUnits == 1) THEN
      !       aslt already converted
      IF (TSopfg == 1) THEN
         ULtp1 = celsus(ULtp1)
         LGtp1 = celsus(LGtp1)
      ELSE
         !         tspofg is 0 or 2 - only difference is lower/gw layer
         !         temperature is function of upper temperature instead of
         !         air temperature
         ULtp2 = 0.555 * ULtp2
         !         lgtp2 already converted
      END IF
   END IF

   IF (SLtvfg == 1) THEN
      !       get monthly values of surface layer temp. regression params -
      !       mon-aslt
      i2 = 49
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ASltm)

      !       table-type mon-bslt
      i2 = 50
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, BSltm)
   END IF

   IF (ULtvfg == 1) THEN
      !       get monthly values of upper layer temp.
      !       calculation parameters
      !       table-type mon-ultp1
      i2 = 51
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ULtp1m)

      !       table-type mon-ultp2
      i2 = 52
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, ULtp2m)

      IF (UUnits == 1) THEN
         !         convert to internal units
         IF (TSopfg == 1) THEN
            DO j = 1, 12
               ULtp1m(j) = celsus(ULtp1m(j))
            END DO
         ELSE
            DO j = 1, 12
               ULtp2m(j) = 0.555 * ULtp2m(j)
            END DO
         END IF
      END IF
   END IF

   IF (LGtvfg == 1) THEN
      !       get monthly values of lower and groundwater
      !       layer temp. calculation parameters
      !       table-type mon-lgtp1
      i2 = 53
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, LGtp1m)

      IF (TSopfg/=1) THEN
         !         table-type mon-lgtp2
         i2 = 54
         i4 = 12
         CALL rtable(i2, i1, i4, UUnits, LGtp2m)
      ELSE IF (UUnits == 1) THEN
         !           convert english to metric (internal)
         DO j = 1, 12
            LGtp1m(j) = celsus(LGtp1m(j))
         END DO
      END IF
   END IF

   !     initial values - table-type pstemp-temps
   i2 = 55
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, PTst1)

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PSTEMP")
   END IF

END SUBROUTINE ppstmp


SUBROUTINE pstemp
   USE hspf_scratch_cplst, ONLY: &
         airtc, &
         airtcs, &
         airtfg, &
         airtfp, &
         airtmp, &
         airts, &
         aslt, &
         asltm, &
         bslt, &
         bsltm, &
         datim, &
         day, &
         dayfg, &
         hrfg, &
         ivl1, &
         lgtmp, &
         lgtp1, &
         lgtp1m, &
         lgtp2, &
         lgtp2m, &
         lgtvfg, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nxtmon, &
         sltmp, &
         sltvfg, &
         stfg, &
         tsopfg, &
         ultmp, &
         ultp1, &
         ultp1m, &
         ultp2, &
         ultp2m, &
         ultvfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate soil temperatures in a pervious land segment

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PSTEMP2 + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: errcnt
   REAL, DIMENSION(2), SAVE :: fixtmp
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: ault, bult, lgsmo, lgtdif, lgtmps, ulsmo, ultdif, ultmps
   INTEGER :: errfg, flgval, i, i6, reqfg, sclu, sgrp
   CHARACTER(6), DIMENSION(3) :: lay
   CHARACTER(6) :: opfgnm, tsnam
   REAL, DIMENSION(3) :: tmp

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA fixtmp/ -100, 100/
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"PERLND", "PSTEMP", "ATEMP "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, omsg, omstc, omstd, omsti, omstr

   !     + + + HISTORY + + +
   !     8/6/2004 BRB added check of computed soil temperatures to avoid
   !     computational errors

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i6 = 6
   IF (STfg == 1) errcnt = 0

   !     obtain latest values for temperature calculation parameters
   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      IF (SLtvfg == 1) THEN
         !         surface layer temperature regression parameters are
         !         allowed to vary throughout the year
         !         interpolate for the daily values
         !         linearly interpolate aslt between two values from the
         !         monthly array asltm(12)
         ASlt = dayval(ASltm(MOn), ASltm(NXtmon), DAy, NDays)
         !         linearly interpolate bslt between two values from the
         !         monthly array bsltm(12)
         BSlt = dayval(BSltm(MOn), BSltm(NXtmon), DAy, NDays)
         !         surface temperature regression parameters do not vary
         !         throughout the year. values for aslt and bslt have been
         !         supplied by the run interpreter
      END IF

      IF (ULtvfg == 1) THEN
         !         upper layer temperature parameters are allowed to
         !         vary throughout the year
         !         interpolate for the daily values
         !         linearly interpolate ultp1 between two values from the
         !         monthly array ultp1m(12)
         ULtp1 = dayval(ULtp1m(MOn), ULtp1m(NXtmon), DAy, NDays)
         !         linearly interpolate ultp2 between two values from the
         !         monthly array ultp2m(12)
         ULtp2 = dayval(ULtp2m(MOn), ULtp2m(NXtmon), DAy, NDays)
         !         upper layer temperature parameters do not vary throughout
         !         the year. values for ultp1 and ultp2 have been supplied by
         !         the run interpreter
      END IF

      IF (LGtvfg == 1) THEN
         !         lower layer and groundwater temperature parameters are
         !         allowed to vary throughout the year
         !         interpolate for the daily value
         !         linearly interpolate lgtp1 between two values from the
         !         monthly array lgtp1m(12)
         LGtp1 = dayval(LGtp1m(MOn), LGtp1m(NXtmon), DAy, NDays)
         !           second parameter is needed
         !           linearly interpolate lgtp2 between two values from the
         !           monthly array lgtp2m(12)
         IF (TSopfg/=1) LGtp2 = dayval(LGtp2m(MOn), LGtp2m(NXtmon), DAy, NDays)

         !         lower layer and groundwater temperature parameters do not
         !         vary throughout the year. lgtp1 value and lgtp2 value if
         !         needed have been supplied by the run interpreter
      END IF

   END IF

   IF (AIrtfg == 0) THEN
      !       read from the inpad
      !       if start of run, set airts equal to airtmp
      !THJ        IF (STFG .EQ. 1) AIRTS= PAD(AIRTFP+IVL1)
      !THJ        AIRTMP= PAD(AIRTFP+IVL1)
      reqfg = 2
      tsnam = "AIRTMP"
      CALL hreqts(AIrtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AIrtmp)
      IF (STfg == 1) AIrts = AIrtmp
      !       air temperatures, in degrees f, are available from section
      !       atemp
   END IF

   !     convert to centigrade
   AIrtcs = (AIrts - 32.0) * 0.555
   AIrtc = (AIrtmp - 32.0) * 0.555

   !     determine soil temperatures - units are deg c
   !     temperature of surface layer is always estimated using a
   !     linear regression with air temperature

   !       it is time to update surface layer temperature
   IF (HRfg == 1) SLtmp = ASlt + BSlt * AIrtc

   IF (TSopfg/=1) THEN
      !       tsopfg is 0 or 2
      !       compute subsurface temperatures using a mean departure
      !       from air temperature plus a smoothing factor -
      !       if tsopfg is 2, the lower/gw layer temperature is
      !       a function of upper layer temperature instead of
      !       air temperature
      ulsmo = ULtp1
      ultdif = ULtp2
      ultmps = ULtmp
      ULtmp = ultmps + ulsmo * (AIrtcs + ultdif - ultmps)

      lgsmo = LGtp1
      lgtdif = LGtp2
      lgtmps = LGtmp
      IF (TSopfg == 0) THEN
         !         original method - lower/gw temp based on air temp
         LGtmp = lgtmps + lgsmo * (AIrtcs + lgtdif - lgtmps)
      ELSE
         !         new method for corps of engineers 10/93 -
         !         lower/gw temp based on upper temp
         LGtmp = lgtmps + lgsmo * (ULtmp + lgtdif - lgtmps)
      END IF
      !       compute subsurface temperature using regression and
      !       monthly values
   ELSE IF (HRfg == 1) THEN
      !         it is time to update subsurface temperatures
      !         temperature of upper layer is computed by regression
      !         with air temperature
      ault = ULtp1
      bult = ULtp2
      ULtmp = ault + bult * AIrtc

      !         temperature of lower layer and groundwater were
      !         interpolated from monthly values
      LGtmp = LGtp1

   END IF

   !     check temperatures for invalid results
   !     this error stops printing after 20 total occurrences
   !     it is not fatal, so that pre-existing models do not stop
   !     (note: this message is stored in the PEST seq file)
   sclu = 309
   lay(1) = "SLTMP "
   lay(2) = "ULTMP "
   lay(3) = "LGTMP "
   tmp(1) = SLtmp
   tmp(2) = ULtmp
   tmp(3) = LGtmp
   DO i = 1, 3
      errfg = 0
      IF (tmp(i) < -100.0) THEN
         errfg = 1
      ELSE IF (tmp(i) > 100.0) THEN
         errfg = 2
      END IF
      IF (errfg/=0) THEN
         CALL omstd(DAtim)
         CALL omsti(LSno)
         CALL omstc(i6, lay(i))
         CALL omstr(tmp(i))
         CALL omstr(fixtmp(errfg))
         sgrp = 3
         CALL omsg(MEssu, MSgfl, sclu, sgrp, errcnt)
         tmp(i) = fixtmp(errfg)
      END IF
   END DO
   SLtmp = tmp(1)
   ULtmp = tmp(2)
   LGtmp = tmp(3)

   !     update airts for next interval if section atemp not active
   IF (AIrtfg == 0) AIrts = AIrtmp

END SUBROUTINE pstemp


!     4.2(1).13.5

SUBROUTINE pstpt
   USE hspf_scratch_cplst, ONLY: &
         airtc, &
         airtcx, &
         ivl1, &
         lgtfp, &
         lgtmp, &
         sltfp, &
         sltmp, &
         ultfp, &
         ultmp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PSTEMP.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PSTEMP2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pstemp
   IF (AIrtcx >= 1) PAd(AIrtcx + IVl1) = AIrtc

   IF (SLtfp >= 1) PAd(SLtfp + IVl1) = SLtmp

   IF (ULtfp >= 1) PAd(ULtfp + IVl1) = ULtmp

   IF (LGtfp >= 1) PAd(LGtfp + IVl1) = LGtmp

END SUBROUTINE pstpt


!     4.2(1).15.2.5

SUBROUTINE ptprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplst, ONLY: &
         bflag, &
         datim, &
         lsno, &
         ptst1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quanities from internal to external units and print out
   !     results.  the array pstat1 has identical structure as pptst1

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PSTEMP2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i4
   REAL, DIMENSION(4) :: aprint, pstat1
   CHARACTER(256), DIMENSION(4) :: chead
   INTEGER, DIMENSION(4) :: clen
   CHARACTER(8), DIMENSION(4) :: cstat1
   INTEGER, DIMENSION(5) :: exdat
   REAL :: tfacta, tfactb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "AIRT"
   cstat1(2) = "SLTMP"
   cstat1(3) = "ULTMP"
   cstat1(4) = "LGTMP"

   !     pstemp has no fluxes only state variables

   IF (Unitfg/=1) THEN

      !       metric system
      tfacta = 1.0
      tfactb = 0.0
   ELSE
      !       english system
      tfacta = 1.8
      tfactb = 32.0
   END IF

   !     convert to external units
   CALL trnvec(i4, PTst1, tfacta, tfactb, pstat1)

   IF (Printu > 0) THEN
      !       write to unit printu
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PSTEMP ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")

      IF (Unitfg/=1) THEN
         WRITE(Printu, 99004)
         99004 FORMAT(/, "     TEMPERATURES (DEG C)", 13X, "AIR<--------SOIL LAYERS--------->")
      ELSE
         WRITE(Printu, 99003)
         99003 FORMAT(/, "     TEMPERATURES (DEG F)", 13X, "AIR<--------SOIL LAYERS--------->")
      END IF

      WRITE(Printu, 99005)
      99005 FORMAT(" ", 43X, "SURFACE     UPPER  LOWER/GW")
      WRITE(Printu, 99006)
      99006 FORMAT(" ", 36X, "AIRT     SLTMP     ULTMP     LGTMP")
      WRITE(Printu, 99007) pstat1
      99007 FORMAT(" ", 30X, 4F10.1)
   END IF

   IF (Binu > 0) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat1(i)
         chead(acnt) = cstat1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (Binu > 0) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(5) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'PSTEMP  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "PSTEMP  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(5) = -BFlag(5)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'PSTEMP  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "PSTEMP  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE ptprt
