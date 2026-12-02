SUBROUTINE crtp(Start, Endr, Messu, Outlev, Begyr, Fmin, Lpyrfg, Inpstr, Stime, Tyrend, Tendr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute critical time values for the tsget/tsput
   !     instructions - these time points are a function of
   !     start and endr and do not depend on the source/target

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Start
   INTEGER, INTENT(IN), DIMENSION(5) :: Endr
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Begyr
   INTEGER, INTENT(INOUT) :: Fmin
   INTEGER, INTENT(INOUT) :: Lpyrfg
   INTEGER, INTENT(INOUT) :: Inpstr
   INTEGER, INTENT(INOUT) :: Stime
   INTEGER, INTENT(INOUT) :: Tyrend
   INTEGER, INTENT(INOUT) :: Tendr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     START  - ???
   !     ENDR   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     OUTLEV - run interpreter output level
   !     BEGYR  - year at start of run
   !     FMIN   - ???
   !     LPYRFG - ???
   !     INPSTR - ???
   !     STIME  - ???
   !     TYREND - ???
   !     TENDR  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: diff, i1, year
   INTEGER, DIMENSION(5) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL firint, lpyear, tdif, yroff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (Outlev > 5) THEN
      !       begin message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" BEGIN COMPUTATION OF CRITICAL TIME VALUES")
   END IF

   !     compute date/time of the first minute of the run
   CALL firint(i1, Start, temp)

   !     compute time of first minute relative to start of
   !     year containing the first minute
   CALL yroff(temp, Fmin)

   !     compute start time of run relative to year containing
   !     first minute of the run
   Stime = Fmin - 1
   Inpstr = Stime
   !     year containing first minute of the run
   Begyr = temp(1)
   year = Begyr
   !     set the leap year flag
   CALL lpyear(year, Lpyrfg)
   !     set time of year end
   IF (Lpyrfg == 1) THEN
      !       leap year
      Tyrend = 527040
   ELSE
      !       not leap year
      Tyrend = 525600
   END IF

   !     compute time of end of run
   CALL tdif(Begyr, Endr(1), Endr(2), Endr(3), diff)
   !     add in the time offset within the last day of the run
   Tendr = diff + (Endr(4) - 1) * 60 + Endr(5)

   IF (Outlev > 5) THEN
      !       end message
      WRITE(Messu, 99002) Begyr, Fmin, Lpyrfg, Inpstr, Stime, Tyrend, Tendr
      99002 FORMAT(" CRITICAL TIME VALUES:", 8I10)
      WRITE(Messu, 99003)
      99003 FORMAT(" END COMPUTATION OF CRITICAL TIME VALUES")
   END IF

END SUBROUTINE crtp


SUBROUTINE tinout(Inkey, Getf)
   USE hspf_crintp_storage, ONLY: &
         a => crinv4_a, &
         amode => crinv4_amode, &
         aratio => crinv4_aratio, &
         b => crinv4_b, &
         bcwbti => crinv4_bcwbti, &
         bcwnov => crinv4_bcwnov, &
         begyr => crinv4_begyr, &
         compr => crinv4_compr, &
         ctypi => crinv4_ctypi, &
         day => crinv4_day, &
         deltat => crinv4_deltat, &
         file => crinv4_file, &
         fmtcls => crinv4_fmtcls, &
         frec => crinv4_frec, &
         frmtim => crinv4_frmtim, &
         gapval => crinv4_gapval, &
         inmode => crinv4_inmode, &
         inpstr => crinv4_inpstr, &
         lgap => crinv4_lgap, &
         lpyrfg => crinv4_lpyrfg, &
         lrec => crinv4_lrec, &
         ltrnfg => crinv4_ltrnfg, &
         messu => crinv4_messu, &
         mo => crinv4_mo, &
         ncomps => crinv4_ncomps, &
         nrem => crinv4_nrem, &
         offset => crinv4_offset, &
         pvar => crinv4_pvar, &
         sgrpnx => crinv4_sgrpnx, &
         smemn => crinv4_smemn, &
         smemsb => crinv4_smemsb, &
         snumx => crinv4_snumx, &
         stkind => crinv4_stkind, &
         sttran => crinv4_sttran, &
         svolx => crinv4_svolx, &
         tendr => crinv4_tendr, &
         tgap => crinv4_tgap, &
         tgrpnx => crinv4_tgrpnx, &
         tlast => crinv4_tlast, &
         tmemn => crinv4_tmemn, &
         tmemsb => crinv4_tmemsb, &
         tnumx => crinv4_tnumx, &
         totcom => crinv4_totcom, &
         tvolx => crinv4_tvolx, &
         tyrend => crinv4_tyrend, &
         tzero => crinv4_tzero, &
         ucnt => crinv4_ucnt, &
         volcod => crinv4_volcod, &
         volfrm => crinv4_volfrm, &
         vopadr => crinv4_vopadr, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb, &
         year => crinv4_year, &
         zcnt => crinv4_zcnt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Output a tsget/tsput instruction to echo file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inkey
   INTEGER, INTENT(IN) :: Getf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INKEY  - ???
   !     GETF   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     jlk&pbd 12/7/2004 - added new info for changing an
   !                         mfact during a run

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Getf == 1) THEN
      !       get instruction
      WRITE(MEssu, 99001) Inkey

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" TSGET INSTRUCTION AT KEY=", i5)
   ELSE
      !       put instruction
      WRITE(MEssu, 99002) Inkey
      99002 FORMAT(" TSPUT INSTRUCTION AT KEY=", i5)
   END IF

   IF (VOlcod == 6) THEN
      WRITE(MEssu, 99003) AMode, NComps, VOlcod, FIle, DEltat, (CTypi(j), j = 1, 2), GApval, LTrnfg
      99003 FORMAT(1X, 5I10, 2X, 2A4, 1PE10.3, i10)
   ELSE
      WRITE(MEssu, 99004) AMode, NComps, VOlcod, FIle, DEltat, FRec, LRec, COmpr, TOtcom, FMtcls, &
            & BEgyr, TEndr, LGap, TGap, GApval, LTrnfg, VOtsb, VOlfrm, VOtfrm, &
            & BCwbti, BCwnov, INpstr, YEar, MO, DAy, LPyrfg, NRem, TYrend, FRmtim, &
            & TZero, TLast, UCnt, ZCnt
      99004 FORMAT(1X, 10I10, /1X, 4I10, 1PE10.3, 5I10, /1X, 10I10, /1X, 3I10)
   END IF

   WRITE(MEssu, 99005)(VOpadr(j), j = 1, NComps)
   99005 FORMAT(" VOPADR", 20I6)
   WRITE(MEssu, 99006)(OFfset(j), j = 1, NComps)
   99006 FORMAT(" OFFSET", 20I6)
   WRITE(MEssu, 99007)(STkind(j), j = 1, NComps)
   99007 FORMAT(" STKIND", 20I6)
   WRITE(MEssu, 99008)(STtran(j), j = 1, NComps)
   99008 FORMAT(" STTRAN", 20I6)
   WRITE(MEssu, 99009)(INmode(j), j = 1, NComps)
   99009 FORMAT(" INMODE", 20I6)
   WRITE(MEssu, 99010)(A(j), j = 1, NComps)
   99010 FORMAT(" A     ", 10(1PE12.5), /1X, 6X, 10(1PE12.5))
   WRITE(MEssu, 99011)(B(j), j = 1, NComps)
   99011 FORMAT(" B     ", 10(1PE12.5), /1X, 6X, 10(1PE12.5))

   IF (VOlcod == 1) THEN
      WRITE(MEssu, 99015)(PVar(j), j = 1, 19)
      99015 FORMAT(" FORMAT", 19A4)
   ELSE IF (VOlcod == 6) THEN
      WRITE(MEssu, 99016)(PVar(j), j = 1, 16)
      99016 FORMAT(" PATH  ", 16A4)
   ELSE
      WRITE(MEssu, 99012)(PVar(j), j = 1, NComps)
      99012 FORMAT(" PVAR  ", 10(1PE12.5), /1X, 6X, 10(1PE12.5))
   END IF

   IF (SNumx/=0 .OR. TNumx/=0) THEN
      !       supplemental info available
      WRITE(MEssu, 99013) ARatio
      99013 FORMAT(" ARATIO", 1PE12.5)
      WRITE(MEssu, 99014) "SRC:", SVolx, SNumx, SGrpnx, SMemn, SMemsb
      WRITE(MEssu, 99014) "TAR:", TVolx, TNumx, TGrpnx, TMemn, TMemsb
   END IF
   99014 FORMAT(1X, a4, 1X, a4, a2, i5, 2(1X, a4, a2), 2I5)

END SUBROUTINE tinout


SUBROUTINE tinstr(Start, Endr, Opst, Opnd, Gpkey)
   USE hspf_crintp_storage, ONLY: &
         begyr => crinv4_begyr, &
         blen => crinv4_blen, &
         filet => crinv4_filet, &
         grptab => crinv4_grptab, &
         inpstr => crinv4_inpstr, &
         instr => crinv4_instr, &
         lpyrfg => crinv4_lpyrfg, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         opntab => crinv4_opntab, &
         outlev => crinv4_outlev, &
         tendr => crinv4_tendr, &
         tssfl => crinv4_tssfl, &
         tyrend => crinv4_tyrend, &
         year => crinv4_year
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Generate the tsget/tsput instructions

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Start
   INTEGER, INTENT(IN), DIMENSION(5) :: Endr
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(INOUT) :: Gpkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     START  - ???
   !     ENDR   - ???
   !     OPST   - ???
   !     OPND   - ???
   !     GPKEY  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, eky, fmin, getf, i, igrp, sky, stime, vopad, width

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL crtp, finstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set file numbers. filet is used to avoid conflict with
   !     file in the instruction
   MEssu = FIlet(1)
   TSsfl = FIlet(10)
   MSgfl = FIlet(15)

   !     set max length for buffer--tbuff
   BLen = 545

   IF (OUtlev > 4) THEN
      !       begin generation message
      WRITE(MEssu, 99001) Opst, Opnd

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" BEGIN GENERATION OF TSGET/TSPUT INSTRUCTIONS", " FOR OPERATIONS ", i3, &
            & " THROUGH ", i3)
   END IF

   !     initialize instr to avoid undefined values during debug
   DO i = 1, 200
      INstr(i) = 0
   END DO

   !     compute critical time points
   CALL crtp(Start, Endr, MEssu, OUtlev, BEgyr, fmin, LPyrfg, INpstr, stime, TYrend, TEndr)
   YEar = BEgyr

   DO i = Opst, Opnd
      !       get the inpad characteristics for this operation
      igrp = OPntab(6, i)
      delt = GRptab(3, igrp)
      vopad = GRptab(4, igrp)
      width = GRptab(5, igrp)

      !       get starting and ending keys in the tsget for
      !       the primitive tsget instructions for this operation
      sky = OPntab(17, i)
      eky = OPntab(18, i)
      getf = 1
      IF (sky > 0) THEN
         OPntab(17, i) = Gpkey + 1
         CALL finstr(sky, eky, getf, vopad, width, Start, Endr, stime, fmin, delt, Gpkey)
         OPntab(18, i) = Gpkey
      END IF

      !       get starting and ending keys in the tsput for
      !       the primitive tsput instructions for this operation
      sky = OPntab(19, i)
      eky = OPntab(20, i)
      getf = 0
      IF (sky > 0) THEN
         OPntab(19, i) = Gpkey + 1
         CALL finstr(sky, eky, getf, vopad, width, Start, Endr, stime, fmin, delt, Gpkey)
         OPntab(20, i) = Gpkey
      END IF
   END DO

   IF (OUtlev > 4) THEN
      !       done message
      WRITE(MEssu, 99002) Opst, Opnd
      99002 FORMAT(" END GENERATION OF TSGET/TSPUT INSTRUCTIONS", " FOR OPERATIONS ", i3, &
            " THROUGH ", &
            & i3)
   END IF

END SUBROUTINE tinstr
