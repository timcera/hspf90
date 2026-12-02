SUBROUTINE patemp
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cplat, ONLY: &
         airtmp, &
         eldat, &
         lapse, &
         messu, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input to the atemp section of module perlnd or implnd

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ATEMP1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nval, tbno, tbsb
   REAL, DIMENSION(2) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION ATEMP")
   END IF

   !     set values of variables not controlled by user
   !     hourly values of assumed dry air lapse rate (degF/ft)
   LApse(1) = 0.0035
   LApse(2) = 0.0035
   LApse(3) = 0.0035
   LApse(4) = 0.0035
   LApse(5) = 0.0035
   LApse(6) = 0.0035
   LApse(7) = 0.0037
   LApse(8) = 0.0040
   LApse(9) = 0.0041
   LApse(10) = 0.0043
   LApse(11) = 0.0046
   LApse(12) = 0.0047
   LApse(13) = 0.0048
   LApse(14) = 0.0049
   LApse(15) = 0.0050
   LApse(16) = 0.0050
   LApse(17) = 0.0048
   LApse(18) = 0.0046
   LApse(19) = 0.0044
   LApse(20) = 0.0042
   LApse(21) = 0.0040
   LApse(22) = 0.0038
   LApse(23) = 0.0037
   LApse(24) = 0.0036

   !     process value in table - type elev-diff
   tbno = 5
   tbsb = 1
   nval = 2
   CALL rtable(tbno, tbsb, nval, UUnits, rval)

   ELdat = rval(1)
   AIrtmp = rval(2)

   IF (OUtlev > 1) THEN
      !       end processing section message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION ATEMP")
   END IF

END SUBROUTINE patemp


SUBROUTINE atemp(Optyp)
   USE hspf_scratch_cplat, ONLY: &
         airtmp, &
         airts, &
         datim, &
         delt, &
         eldat, &
         gatfp, &
         gatmp, &
         hr, &
         hrfg, &
         ivl1, &
         lapse, &
         lsno, &
         messu, &
         msgfl, &
         preca, &
         precfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Correct air temperature for elevation difference.
   !     This is done here because the temperatureis required by more
   !     than one section of the PERLND or IMPLND modules.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(6), INTENT(IN) :: Optyp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type ("PERLND" or "IMPLND")

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ATEMP2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, reqfg
   REAL :: laps, prrat
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA secnam/"ATEMP "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     save air temperature at the start of the current interval -
   !     units are deg F
   AIrts = AIrtmp

   IF (HRfg == 1) THEN
      !       it is time to update air temperature
      !       find the precipitation rate during the interval - in./min
      !       read precipitation from inpad
      !thj        PRECA= PAD(PRECFP + IVL1)
      reqfg = 2
      tsnam = "PREC  "
      CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, PReca)
      prrat = PReca / DElt

      IF (prrat > 0.000833) THEN
         !         use rain period lapse rate.
         laps = 3.5E-03
      ELSE
         !         use dry period lapse rate
         laps = LApse(HR)
      END IF

      !       read air temperature at the gage from inpad
      !thj        GATMP= PAD(GATFP + IVL1)
      reqfg = 2
      tsnam = "GATMP "
      CALL hreqts(GAtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, GAtmp)

      !       compute corrected air temperature for end of current interval -
      !       units are deg f
      AIrtmp = GAtmp - laps * ELdat

   END IF

END SUBROUTINE atemp


SUBROUTINE airprt(Unitfg, Lev, Printu, Operfg, Binu)
   USE hspf_scratch_cplat, ONLY: &
         airtmp, &
         bflag, &
         datim, &
         gatmp, &
         lsno, &
         pflag
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, and produce
   !     printout.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Operfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     OPERFG - operation flag   1-perlnd, 2-implnd
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ATEMP2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i0, i1
   REAL, DIMENSION(2) :: aprint
   CHARACTER(256), DIMENSION(2) :: chead
   INTEGER, DIMENSION(2) :: clen
   INTEGER, DIMENSION(5) :: exdat
   REAL :: ptemp1, ptemp2

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: celsus

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0

   !     convert to external units
   IF (Unitfg == 1) THEN
      !       english system
      ptemp1 = GAtmp
      ptemp2 = AIrtmp
   ELSE
      !       metric system - celsus is a function subprogram
      ptemp1 = celsus(GAtmp)
      ptemp2 = celsus(AIrtmp)
   END IF

   IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
      !       write, to unit PRINTU
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** ATEMP ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES")

      IF (Unitfg == 1) THEN
         WRITE(Printu, 99003)
         99003 FORMAT(/, "     AIR TEMPERATURES (DEG F)        GAGE   SEGMENT")
      ELSE
         WRITE(Printu, 99004)
         99004 FORMAT(/, "     AIR TEMPERATURES (DEG C)        GAGE   SEGMENT")
      END IF

      WRITE(Printu, 99005) ptemp1, ptemp2
      99005 FORMAT(" ", 30X, 2F10.1)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      !       compile values for binary printout
      acnt = acnt + 1
      aprint(acnt) = ptemp1
      chead(acnt) = "GAGE"
      clen(acnt) = 4
      acnt = acnt + 1
      aprint(acnt) = ptemp2
      chead(acnt) = "SEGMENT"
      clen(acnt) = 7
   END IF

   IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(1) > 0) THEN
         !         at start of run, write the header
         IF (Operfg == 1) THEN
            !           WRITE (BINU) I0,'PERLND  ',LSNO,'ATEMP   ',
            !    1            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
            CALL binhed(Binu, "PERLND  ", LSno, "ATEMP   ", acnt, clen, chead)
         ELSE IF (Unitfg == 2) THEN
            !           WRITE (BINU) I0,'IMPLND  ',LSNO,'ATEMP   ',
            !    1            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
            CALL binhed(Binu, "IMPLND  ", LSno, "ATEMP   ", acnt, clen, chead)
         END IF
         !         set bflag to negative to not write headers anymore
         BFlag(1) = -BFlag(1)
      END IF
      IF (Operfg == 1) THEN
         !         WRITE (BINU) I1,'PERLND  ', LSNO,'ATEMP   ',UNITFG,
         !    1                 LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
         CALL binrec(Binu, "PERLND  ", LSno, "ATEMP   ", Unitfg, Lev, exdat, acnt, aprint)
      ELSE IF (Unitfg == 2) THEN
         !         WRITE (BINU) I1,'IMPLND  ', LSNO,'ATEMP   ',UNITFG,
         !    1                 LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
         CALL binrec(Binu, "IMPLND  ", LSno, "ATEMP   ", Unitfg, Lev, exdat, acnt, aprint)
      END IF
   END IF

END SUBROUTINE airprt


SUBROUTINE airtpt
   USE hspf_scratch_cplat, ONLY: &
         airtfp, &
         airtmp, &
         ivl1
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section ATEMP.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ATEMP2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (AIrtfp >= 1) PAd(AIrtfp + IVl1) = AIrtmp

END SUBROUTINE airtpt
