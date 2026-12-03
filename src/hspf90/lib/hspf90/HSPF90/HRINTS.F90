SUBROUTINE hritsi(Msgfl)
   USE hspf_crintp_storage, ONLY: &
         fmtinf => crinv3_fmtinf, &
         trntab => crinv3_trntab
   USE hspf_run_interpreter_character_state, ONLY: extkwl, &
         amdkwl, &
         syskwl, &
         gapkwl, &
         trnkwl, &
         fmtkwl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read in general timseries data from message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - message file unit number

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: case, clen, cont, initfg, j, n, sclu, sgrp, stkind
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(inbuf1, inbuff)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 215

   !     external sources/targets keyword library
   sgrp = 12
   initfg = 1
   clen = 80
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99001) EXtkwl

   !     access mode keyword library
   sgrp = 13
   initfg = 1
   clen = 80
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99001) AMdkwl

   !     unit system keyword library
   sgrp = 14
   initfg = 1
   clen = 80
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99001) SYskwl

   !     gap code keyword library
   sgrp = 15
   initfg = 1
   clen = 80
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99001) GApkwl

   !     format class keyword library
   sgrp = 16
   initfg = 1
   n = 0
   Loop_1_1: DO
      clen = 80
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
      initfg = 0
      n = n + 1
      READ(inbuff, 99002) FMtkwl(n), (FMtinf(j, n), j = 1, 2)
      99002 FORMAT(a6, 4X, 2I10)
      IF (cont/=1) THEN

         !     transformation keyword library
         sgrp = 17
         initfg = 1
         clen = 80
         CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
         READ(inbuff, 99001) TRnkwl

         !     transformation code table
         sgrp = 18
         initfg = 1
         DO
            clen = 80
            CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
            initfg = 0
            READ(inbuff, 99003) case, stkind, (TRntab(j, stkind, case), j = 1, 9)
            99003 FORMAT(11I5)
            IF (cont/=1) EXIT Loop_1_1
         END DO
      END IF
   END DO Loop_1_1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(8(a4, 6X))

END SUBROUTINE hritsi


SUBROUTINE gpfint(Reclt, File, Gpkey)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize the instruction files for tsget/tsput by
   !     placing the appropriate error offsets plus other data
   !     in the initial record of each instruction file.
   !     note: several scalars and EOFFST share storage with INSTR.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Reclt
   INTEGER, INTENT(IN), DIMENSION(15) :: File
   INTEGER, INTENT(OUT) :: Gpkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECLT  - record length of the time series store
   !     FILE   - array of file unit numbers
   !     GPKEY  - key in tsget file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: clen, cont, i3, initfg, k, msgfl, recl, sclu, sgrp, testfg
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff
   INTEGER, DIMENSION(3) :: instr
   REAL :: undef

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL puttsi, wmsgtt

   !     + + + EQIVALENCES + + +
   EQUIVALENCE(instr(1), testfg), (instr(2), recl), (instr(3), undef)
   EQUIVALENCE(inbuf1, inbuff)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   msgfl = File(15)
   sclu = 215
   !     define record length and undefined value.
   recl = Reclt
   undef = -1.0E30

   DO k = 1, 2
      !       read info for tsget and tsput errors (temp)
      sgrp = k + 30
      initfg = 1
      clen = 80
      CALL wmsgtt(msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
      READ(inbuff, 99001) testfg

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(20X, i10)

      CALL puttsi(i3, k, instr)

   END DO

   !     set key for tsgetf/tsputf
   Gpkey = 2

END SUBROUTINE gpfint


SUBROUTINE hrimsi(Msgfl, Area, Sttyp, Maxcnx, Sgpnam, Smmnam, Smmsub, Transf, Numcon, Mfct, Conv, &
      Tgpnam, Tmmnam, Tmmsub)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read in mass link default data from information file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Msgfl
   REAL, INTENT(IN) :: Area
   INTEGER, INTENT(IN) :: Sttyp
   INTEGER, INTENT(IN) :: Maxcnx
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Sgpnam
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Smmnam
   INTEGER, INTENT(OUT), DIMENSION(2, Maxcnx) :: Smmsub
   CHARACTER(4), INTENT(OUT), DIMENSION(Maxcnx) :: Transf
   INTEGER, INTENT(INOUT) :: Numcon
   REAL, INTENT(OUT), DIMENSION(Maxcnx) :: Mfct
   REAL, INTENT(INOUT), DIMENSION(Maxcnx) :: Conv
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Tgpnam
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Tmmnam
   INTEGER, INTENT(OUT), DIMENSION(2, Maxcnx) :: Tmmsub

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - information file
   !     AREA   - ???
   !     STTYP  - source to target type, 1-per to rch, 2-imp to rch
   !     SGPNAM - ???
   !     SMNNAM - ???
   !     SMNSUB - ???
   !     TRANSF - ???
   !     NUMCON - ???
   !     MFACT  - ???
   !     CONV   - ???
   !     TGPNAM - ???
   !     TMNNAM - ???
   !     TMNSUB - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     REAL         CONV

   INTEGER :: clen, cont, i, initfg, sclu, sgrp
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(inbuf1, inbuff)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 215
   sgrp = Sttyp + 40

   initfg = 1
   Numcon = 0
   Loop_1_1: DO
      clen = 80
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
      initfg = 0
      Numcon = Numcon + 1
      READ(inbuff, 99001) Sgpnam(Numcon), Smmnam(Numcon), (Smmsub(i, Numcon), i = 1, 2), &
            Conv(Numcon), Tgpnam(Numcon), Tmmnam(Numcon), &
            (Tmmsub(i, Numcon), i = 1, 2)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a6, 2X, a6, 2I2, 4X, f10.0, 4X, a6, 2X, a6, 2I2, 26X, i4)

      Mfct(Numcon) = Area * Conv(Numcon)
      Transf(Numcon) = "    "
      IF (cont/=1 .OR. Numcon >= Maxcnx) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE hrimsi


SUBROUTINE finstr(Sky, Eky, Getf, Vopad, Width, Start, Endr, Stime, Fmin, Delt, Inkey)
   USE hspf_crintp_storage, ONLY: &
         a => crinv4_a, &
         aggrfg => crinv4_aggrfg, &
         amode => crinv4_amode, &
         aratio => crinv4_aratio, &
         b => crinv4_b, &
         badr => crinv4_badr, &
         begyr => crinv4_begyr, &
         bmtflg => crinv4_bmtflg, &
         compr => crinv4_compr, &
         crdno => crinv4_crdno, &
         crdseq => crinv4_crdseq, &
         ctypi => crinv4_ctypi, &
         deltat => crinv4_deltat, &
         dscmpr => crinv4_dscmpr, &
         dsdelt => crinv4_dsdelt, &
         dsfrec => crinv4_dsfrec, &
         dslrec => crinv4_dslrec, &
         ecount => crinv4_ecount, &
         endf => crinv4_endf, &
         file => crinv4_file, &
         fmtcls => crinv4_fmtcls, &
         frec => crinv4_frec, &
         gapval => crinv4_gapval, &
         inmode => crinv4_inmode, &
         inpdat => crinv4_inpdat, &
         instr => crinv4_instr, &
         lrec => crinv4_lrec, &
         ltrnfg => crinv4_ltrnfg, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         msub => crinv4_msub, &
         ncomps => crinv4_ncomps, &
         nmems => crinv4_nmems, &
         nrem => crinv4_nrem, &
         offset => crinv4_offset, &
         oldoff => crinv4_oldoff, &
         outlev => crinv4_outlev, &
         pvar => crinv4_pvar, &
         qlfg => crinv4_qlfg, &
         reclt => crinv4_reclt, &
         sgrpnx => crinv4_sgrpnx, &
         smemn => crinv4_smemn, &
         smemsb => crinv4_smemsb, &
         snumx => crinv4_snumx, &
         stkind => crinv4_stkind, &
         sttran => crinv4_sttran, &
         svolx => crinv4_svolx, &
         tbuff => crinv4_tbuff, &
         tgrpnx => crinv4_tgrpnx, &
         tmemn => crinv4_tmemn, &
         tmemsb => crinv4_tmemsb, &
         tnumx => crinv4_tnumx, &
         totcom => crinv4_totcom, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         tvolx => crinv4_tvolx, &
         ucnt => crinv4_ucnt, &
         vobuff => crinv4_vobuff, &
         volcod => crinv4_volcod, &
         vopadr => crinv4_vopadr, &
         zcnt => crinv4_zcnt
   USE hspf_pathname_state, ONLY: &
         npath, &
         dssdsn, &
         dssfl, &
         cpath, &
         ctype
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Finish the tsget/tsput instruction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sky
   INTEGER, INTENT(IN) :: Eky
   INTEGER, INTENT(IN) :: Getf
   INTEGER, INTENT(IN) :: Vopad
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN), DIMENSION(5) :: Start
   INTEGER, INTENT(IN), DIMENSION(5) :: Endr
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Fmin
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(INOUT) :: Inkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SKY    - ???
   !     EKY    - ???
   !     GETF   - get(1)/put(0) flag
   !     VOPAD  - ???
   !     WIDTH  - inpad width
   !     START  - ???
   !     ENDR   - ???
   !     STIME  - ???
   !     FMIN   - ???
   !     DELT   - simulation time interval in minutes
   !     INKEY  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +
   CHARACTER(4), SAVE :: cblnk
   REAL, DIMENSION(8), SAVE :: initpv

   !  + + + LOCAL VARIABLES + + +
   REAL :: aorigt, at, bt
   INTEGER :: blnk, clen, cont, fiflg, frc, i, i0, i2, i220, i35, imatch, initfg, j, key, nts, &
         row, sclu, sgrp, tkey, trec
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff, ucibf
   INTEGER, DIMENSION(35) :: veca, vecb, vect

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(veca(4), row), (veca(9), at), (veca(10), bt), (veca(15), frc), &
         (veca(25), aorigt)
   EQUIVALENCE(inbuf1, inbuff)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA initpv/ -999.0, -999.0, 0.0, 0.0, -1.0E30, 1.0E30, -999.0, 0.0/
   DATA cblnk/"    "/

   !  + + + EXTERNALS + + +
   EXTERNAL gettsi, getuci, ginit, omsg, omsti, pinit, puttsi, rbuff, timbak, timhtw, tinout, &
         wmsgtt

   !     + + + HISTORY + + +
   !     12/6/2004 - jlk&pbd - changed I200 to I220 for new
   !       TSGET/TSPUT file length, updated to use enhanced
   !       primitive instruction

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 215
   i0 = 0
   i2 = 2
   i35 = 35
   i220 = 220

   READ(cblnk, "(A4)") blnk

   IF (OUtlev > 5) THEN
      !       finishing message
      WRITE(MEssu, 99004)

      !     + + + OUTPUT FORMATS + + +
      99004 FORMAT(" BEGIN FINISHING TSGET/TSPUT INSTRUCTION")
   END IF

   IF (Sky/=0) THEN
      !       something to finish
      CALL gettsi(i35, Sky, veca)
      nts = 0
      LTrnfg = 0
      key = Sky
      Loop_1_3: DO
         !       dountil key > eky
         !         process the component
         nts = nts + 1
         VOpadr(nts) = Vopad + (row - 1) * (Width + 1)
         OFfset(nts) = veca(5)
         STkind(nts) = veca(6)
         STtran(nts) = veca(7)
         INmode(nts) = veca(8)
         A(nts) = at
         B(nts) = bt
         !         if (at .ne. 1.0 .or. bt .ne. 0.0) then
         IF ((abs(at - 1.0)) > 1.0E-5 .OR. (abs(bt)) > 0.0) LTrnfg = 1

         key = key + 1
         fiflg = 0
         IF (key > Eky) THEN
            !           done with this operation - therefore finish instruction
            fiflg = 1
         ELSE
            !           get next primitive instruction
            CALL gettsi(i35, key, vecb)
            IF (nts == 20) THEN
               !             instruction is filled - set finish flag
               fiflg = 1
            ELSE IF (veca(1)/=4 .OR. vecb(1)/=4 .OR. veca(2)/=vecb(2)) THEN
               !               new group of components encountered - set flag
               fiflg = 1
            END IF
         END IF

         IF (fiflg == 1) THEN
            !           finish the instruction, process information from veca
            !           some values not needed by tsget but supplied anyway
            VOlcod = veca(1)
            FIle = veca(2)
            DEltat = veca(3)
            AMode = veca(13)

            !           check subsequent primitive instructions for this same source/target pair
            tkey = key
            Loop_2_2: DO
               !           loop thru timser instrctions for this operation
               !             assume a match exists
               imatch = 1
               !             get a temp copy of later instruction
               CALL gettsi(i35, tkey, vect)
               tkey = tkey + 1
               !             check for matching source
               DO i = 16, 24
                  IF (veca(i)/=vect(i)) imatch = 0
               END DO
               !             check for matching target
               DO i = 26, 34
                  IF (veca(i)/=vect(i)) imatch = 0
               END DO

               !               found another occurance of this source/target pair
               !               force exit
               IF (imatch == 1) tkey = Eky + 1
               IF (tkey > Eky) THEN

                  IF (imatch == 0) THEN
                     !             variables in veca below needed for ability to modify mfactr
                     ! during
                     ! execution
                     SVolx(1) = veca(16)
                     SVolx(2) = veca(17)
                     SNumx = veca(18)
                     SGrpnx(1) = veca(19)
                     SGrpnx(2) = veca(20)
                     SMemn(1) = veca(21)
                     SMemn(2) = veca(22)
                     SMemsb(1) = veca(23)
                     SMemsb(2) = veca(24)
                     TVolx(1) = veca(26)
                     TVolx(2) = veca(27)
                     TNumx = veca(28)
                     TGrpnx(1) = veca(29)
                     TGrpnx(2) = veca(30)
                     TMemn(1) = veca(31)
                     TMemn(2) = veca(32)
                     TMemsb(1) = veca(33)
                     TMemsb(2) = veca(34)
                     ARatio = veca(35)
                  ELSE
                     !             not the last occurance of this source/target pair,
                     !             instruction modify not allowed
                     SVolx(1) = blnk
                     SVolx(2) = blnk
                     SNumx = 0
                     SGrpnx(1) = blnk
                     SGrpnx(2) = blnk
                     SMemn(1) = blnk
                     SMemn(2) = blnk
                     SMemsb(1) = 0
                     SMemsb(2) = 0
                     TVolx(1) = blnk
                     TVolx(2) = blnk
                     TNumx = 0
                     TGrpnx(1) = blnk
                     TGrpnx(2) = blnk
                     TMemn(1) = blnk
                     TMemn(2) = blnk
                     TMemsb(1) = 0
                     TMemsb(2) = 0
                     ARatio = 0
                  END IF

                  NComps = nts
                  ENdf = 0

                  IF (VOlcod == 1) THEN
                     !             sequential file - read format from proper source
                     FMtcls = veca(11)
                     IF (veca(12)/=0) THEN
                        !               get format from ucifl
                        trec = -veca(12)
                        CALL getuci(i0, trec, ucibf)
                        READ(ucibf, 99001)(PVar(j), j = 1, 19)

                        !     + + + INPUT FORMATS + + +
                        99001 FORMAT(4X, 19A4)
                        READ(cblnk, 99003) PVar(20)
                     ELSE
                        !               get format from message file using fmtcls
                        sgrp = FMtcls + 20
                        initfg = 1
                        clen = 80
                        CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
                        READ(inbuff, 99002)(PVar(j), j = 1, 19)
                        READ(cblnk, 99003) PVar(20)
                     END IF
                     IF (veca(14) == 0) THEN
                        GApval = 0.0
                     ELSE
                        GApval = -1.0E30
                     END IF

                     !             initialize card sequence information
                     CRdseq(1) = BEgyr - 1
                     CRdseq(2) = 12
                     CRdseq(3) = 31
                     CRdno = 1
                     OLdoff = -1440

                  ELSE IF (VOlcod == 2) THEN
                     !             expad - not yet implemented
                     !             program bug - report error
                     sgrp = 123
                     CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)

                  ELSE IF (VOlcod == 3) THEN
                     !             inpad
                     !             convert row number in file to virtual origin of inpad row
                     FIle = Vopad + (FIle - 1) * (Width + 1)
                  ELSE IF (VOlcod == 4) THEN
                     !             tss
                     !             input the dataset label
                     CALL rbuff(frc, REclt, TSsfl, TBuff)
                     TRcno = frc
                     VObuff = 0
                     BMtflg = 0
                     BAdr = 1
                     !             set up values dependent on label info only
                     DEltat = DSdelt
                     FRec = DSfrec
                     LRec = DSlrec
                     COmpr = DScmpr
                     TOtcom = 0
                     DO i = 1, NMems
                        TOtcom = TOtcom + MSub(i)
                     END DO
                     !             set up values already known
                     UCnt = 0
                     ZCnt = 0
                     IF (Getf == 1) THEN
                        !               processing tsget instructions
                        CALL ginit(Start)
                     ELSE
                        !               processing tsput instructions
                        CALL pinit(Start, Endr, Stime, Fmin, Delt)
                        DO i = 1, TOtcom
                           PVar(i) = 0.0
                        END DO
                     END IF
                  ELSE IF (VOlcod < 0) THEN
                     !             wdms
                     !             set gap value for get
                     IF (Getf/=1) THEN
                        !               set aggregation flag for put
                        AGgrfg = veca(14)
                     ELSE IF (veca(14) == 0) THEN
                        GApval = 0.0
                     ELSE
                        GApval = -1.0E30
                     END IF

                     !             set data quality code
                     QLfg = veca(11)

                     !             initialize nrem and pvar for put
                     NRem = 0
                     PVar(1) = initpv(STtran(1))

                     !             set time at start of run, convert to wdms time,
                     DO i = 1, 5
                        INpdat(i) = Start(i)
                     END DO
                     INpdat(6) = 0

                     CALL timhtw(MEssu, MSgfl, INpdat)

                     IF (Getf == 1) THEN
                        DO i = 1, Delt
                           CALL timbak(i2, INpdat)
                        END DO
                     END IF
                  ELSE IF (VOlcod == 6) THEN
                     !             dss
                     !             set gap value for get
                     IF (Getf == 1) THEN
                        IF (veca(14) == 0) THEN
                           GApval = 0.0
                        ELSE
                           GApval = -1.0E30
                        END IF
                     END IF

                     !             get info from pathname block
                     i = 0
                     Loop_3_1: DO
                        !             dountil found (i= -1)
                        i = i + 1
                        IF (i > NPath) THEN
                           !                 error - program bug - missing dss record id number
                           !                 should be checked and stopped in DSSDS
                           CALL omsti(veca(2))
                           sgrp = 124
                           CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
                           !                 check for dss record id number
                        ELSE IF (DSsdsn(i) == veca(2)) THEN
                           FIle = DSsfl(i)
                           READ(CType(i), 99002)(CTypi(j), j = 1, 2)
                           READ(CPath(i), 99002)(PVar(j), j = 1, 16)
                           DO j = 17, 20
                              READ(cblnk, 99003) PVar(j)
                           END DO
                           i = -1
                        END IF
                        IF (i <= 0) THEN

                           IF (Getf/=1) THEN
                              !               set nrem and aggrfg to indicate pvar(20) is empty
                              !               initialize accumulator for aggregation on put
                              NRem = 0
                              AGgrfg = 0
                              PVar(20) = initpv(STtran(1))
                           END IF

                           !             set time at start of run
                           DO i = 1, 5
                              INpdat(i) = Start(i)
                           END DO
                           INpdat(6) = 0
                           EXIT Loop_3_1
                        END IF
                     END DO Loop_3_1

                  END IF

                  Inkey = Inkey + 1
                  CALL puttsi(i220, Inkey, INstr)
                  IF (OUtlev > 5) CALL tinout(Inkey, Getf)
                  !           set up for next instruction
                  nts = 0
                  LTrnfg = 0
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF
         DO i = 1, 35
            veca(i) = vecb(i)
         END DO
         IF (key > Eky) EXIT Loop_1_3
      END DO Loop_1_3
   END IF

   IF (OUtlev > 5) THEN
      WRITE(MEssu, 99005)
      99005 FORMAT(" END FINISHING TSGET/TSPUT INSTRUCTION")
   END IF
   99002 FORMAT(19A4)
   99003 FORMAT(a4)

END SUBROUTINE finstr


SUBROUTINE netblk(Opst, Opnd, Keyst, Keynd, Wkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         samdcd => crinv3_samdcd, &
         sdelt => crinv3_sdelt, &
         sfrc => crinv3_sfrc, &
         sgapcd => crinv3_sgapcd, &
         snts => crinv3_snts, &
         snum => crinv3_snum, &
         stabl => crinv3_stabl, &
         stablr => crinv3_stablr, &
         svolno => crinv3_svolno, &
         tamdcd => crinv3_tamdcd, &
         tdelt => crinv3_tdelt, &
         tfrc => crinv3_tfrc, &
         tgapcd => crinv3_tgapcd, &
         tnts => crinv3_tnts, &
         tnum => crinv3_tnum, &
         ttabl => crinv3_ttabl, &
         ttablr => crinv3_ttablr, &
         tvolno => crinv3_tvolno
   USE hspf_crintp_parameters, ONLY: maxopn, &
         maxttb
   USE hspf_run_interpreter_character_state, ONLY: svolc, &
         sgrpn, &
         tvolc, &
         tgrpn, &
         svolc1, &
         tvolc1
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Expand and check any entries for a given exgrp, in the network
   !     block.  chain entries by source and target opn sequence
   !     order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(INOUT) :: Wkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPST   - ???
   !     OPND   - ???
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     WKEY   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3, OSV + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bgrp, dumtvn, eunits, grp, gtcod, i6, itsr, messu, msgfl, rwfg, sclu, sgrp, start, &
         sxgrp, tgrp, topfst, toplst, tsbkcd, txgrp
   CHARACTER(4) :: dumamd, dumtgp, dumtsy, sgapst, ssyst, tran
   REAL :: mfactr
   CHARACTER(6) :: smemn, tmemn
   INTEGER, DIMENSION(2) :: smemsb, tmemsb

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gttmrc, omsg, omstc, omsti, opnts, pairs, toptno

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   messu = FIle(1)
   msgfl = FIle(15)

   sclu = 215

   i6 = 6

   IF (OUtlev > 4) THEN
      !       processing message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING ANY ENTRIES IN NETWORK BLOCK")
   END IF

   tsbkcd = 2
   itsr = Keyst
   bgrp = 52

   !       get a network entry (first network entry if first time through)
   100 CALL gttmrc(tsbkcd, Keynd, messu, msgfl, sclu, bgrp, itsr, ECount, SVolc, SVolno, SGrpn, &
         smemn, smemsb, ssyst, sgapst, mfactr, tran, TVolc, dumtvn, topfst, toplst, &
         TGrpn, tmemn, tmemsb, dumtsy, dumtgp, dumamd, gtcod)

   IF (gtcod == 2) THEN
      !         network entry, process, check the source opn-id
      SNum = opnno(SVolc, SVolno, SVolno, MAXOPN, OPntab, Opst, Opnd)

      IF (SNum > 0) THEN
         !           something in this exgrp matches the spec
         sxgrp = OPntab(5, SNum)
         sgrp = OPntab(6, SNum)
         SDelt = GRptab(3, sgrp)
         !           dummy values
         SAmdcd = 0
         SGapcd = 0
         SFrc = 0
         !           check and expand the supplied group and member-ids
         eunits = 0
         !           reading timseries
         rwfg = 2
         CALL opnts(SNum, MAXOPN, OPntab, msgfl, messu, SGrpn, rwfg, smemn, smemsb, MAXOSV, &
               MAXTTB, ECount, eunits, OSv, SNts, STabl, STablr)

         !           check the supplied target opn-ids
         !           check that the opn-type numbers are valid
         CALL toptno(messu, msgfl, topfst, toplst, ECount)

         !           look for 1st operation which fits supplied target opn-id spec
         TNum = opnno(TVolc, topfst, toplst, MAXOPN, OPntab, Opst, Opnd)

         IF (TNum == 0) THEN
            !             nothing in this exgroup matches spec
            IF (OUtlev >= 3) THEN
               !               skip info message
               WRITE(messu, 99002)
               99002 FORMAT(/, " THE FOLLOWING TARGET OPN-ID SPECIFICATION ", &
                     "IMPLIES NO OPERATION WHICH IS IN THE")
               WRITE(messu, 99003) TVolc, topfst, toplst
               99003 FORMAT(" SAME EXGRP AS THE SOURCE OPN - ENTRY IGNORED    ", a6, 2I4)
            END IF
            !             process each target
            !             whiledo tnum not=0
         ELSE IF (TNum/=0) THEN
            Loop_1_1: DO
               TVolno = OPntab(3, TNum)
               tgrp = OPntab(6, TNum)
               TDelt = GRptab(3, tgrp)
               !                 dummy values
               TAmdcd = 0
               TGapcd = 0
               TFrc = 0
               !                 writing timeseries
               rwfg = 1
               !                 check and expand supplied group and member ids
               CALL opnts(TNum, MAXOPN, OPntab, msgfl, messu, TGrpn, rwfg, tmemn, tmemsb, MAXOSV, &
                     MAXTTB, ECount, eunits, OSv, TNts, TTabl, TTablr)

               !                 check that source/target relationship is valid
               txgrp = OPntab(6, TNum)
               IF (SNum >= TNum .OR. sxgrp/=txgrp) THEN
                  !                   error - source/target operations are incompatible;
                  !                   will be ignored
                  CALL omstc(i6, SVolc1)
                  CALL omsti(SVolno)
                  CALL omstc(i6, TVolc1)
                  CALL omsti(TVolno)
                  grp = 119
                  CALL omsg(messu, msgfl, sclu, grp, ECount)
               ELSE
                  !                   match individual time series now situated in
                  !                   source and target tables.  write matched entries
                  !                   to workfl
                  CALL pairs(tran, -999.0, 1.0, mfactr, Wkey)
               END IF

               !                 find next target operation for this entry
               start = TNum + 1
               TNum = opnno(TVolc, topfst, toplst, MAXOPN, OPntab, start, Opnd)
               IF (TNum == 0) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      END IF
   END IF
   IF (gtcod == 2) GOTO 100

   IF (OUtlev > 4) THEN
      !       done processing message
      WRITE(messu, 99004)
      99004 FORMAT(/, " FINISHED PROCESSING ANY ENTRIES IN NETWORK BLOCK")
   END IF

END SUBROUTINE netblk


SUBROUTINE opnts(Opno, Maxopn, Opntab, Msgfl, Messu, Grpn, Rwfg, Memn, Memsb, Maxosv, Mxttb, &
      Ecount, Eunits, Osv, Nts, Tabl, Tablr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTTB.INC'
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXTT6 = MAXTTB * 6

   !  + + + PURPOSE + + +
   !     Process a reference to time series pertaining to operation opno,
   !     which were specified in, or implied by, a user's instruction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opno
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   CHARACTER(6), INTENT(IN) :: Grpn
   INTEGER, INTENT(IN) :: Rwfg
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Memsb
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(IN) :: Mxttb
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Eunits
   INTEGER, INTENT(INOUT), DIMENSION(Maxosv) :: Osv
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(OUT), DIMENSION(10, Mxttb) :: Tabl
   REAL, INTENT(OUT), DIMENSION(10, Mxttb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPNO   - ???
   !     MAXOPN - ???
   !     OPNTAB - ???
   !     MSGFL  - fortran unit number of message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     GRPN   - ???
   !     RWFG   - read/write flag, 1-write, 2-read
   !     MEMN   - ???
   !     MEMSB  - ???
   !     MAXOSV - ???
   !     MXTTB -  ???
   !     ECOUNT - count(s) of specific errors
   !     EUNITS - ???
   !     OSV    - operation status vector for current operation
   !     NTS    - ???
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: gcur
   INTEGER, DIMENSION(MAXTTB), SAVE :: ggrp
   CHARACTER(6), DIMENSION(MAXTTB), SAVE :: gkywds, mkywds
   INTEGER, SAVE :: gmax, mcur, mmax, sclu

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: chstr, optyp
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER :: clen, clu, cont, grpno, i6, initfg, j, n, omcode, optno, osvknd, osvkst, sgrp, &
         uunits
   CHARACTER(1), DIMENSION(MAXTT6) :: gkywd1, mkywd1
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(gkywds, gkywd1), (mkywds, mkywd1)

   EQUIVALENCE(inbuff, inbuf1), (chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getosv, memts, omsg, omstc, omsti, wmsgtt

   !     + + + INITIALIZATIONS + + +
   DATA gcur/0/

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i6 = 6

   !     initialize number of time series in result table
   Nts = 0

   WRITE(optyp, 99002)(Opntab(j, Opno), j = 1, 2)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(a4, a2)
   optno = Opntab(3, Opno)
   omcode = Opntab(4, Opno)

   !     read in the osv
   osvkst = Opntab(7, Opno)
   osvknd = Opntab(8, Opno)
   CALL getosv(osvkst, osvknd, Maxosv, Osv)

   !     get internal unit system
   IF (omcode == 1 .OR. omcode == 2) THEN
      !       perlnd or implnd operation
      uunits = Osv(44)
   ELSE IF (omcode == 3) THEN
      !       rchres operation
      uunits = Osv(43)
   ELSE IF (omcode == 10) THEN
      !       bmprac operation
      uunits = Osv(42)
   ELSE
      !       utility operation
      uunits = Osv(29)
   END IF

   !     determine the external unit system appropriate to this reference
   IF (Eunits == 0) THEN
      !       use internal units of this opn as external units if the
      !       opn is a utility opn; use ounits if the opn is a process opn
      IF (omcode >= 4) THEN
         !         utility operation
         Eunits = uunits
      ELSE IF (omcode == 3) THEN
         !         rchres operation
         Eunits = Osv(45)
      ELSE
         !         perlnd or implnd operation
         Eunits = Osv(46)
      END IF
      !       valid value was supplied in argument list
   END IF

   IF (omcode/=gcur) THEN
      !       need new group keys, get ready to read msgfl
      sclu = 140 + omcode
      sgrp = 1
      initfg = 1
      gmax = 0
      Loop_1_1: DO
         clen = 80
         CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
         initfg = 0
         gmax = gmax + 1
         READ(inbuff, 99001) gkywds(gmax), ggrp(gmax)
         IF (cont/=1 .OR. gmax >= 50) THEN
            gcur = omcode
            mcur = 0
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     check the group name supplied by the user
   chstr = Grpn
   grpno = chkstr(i6, gmax, chstr1, gkywd1)

   IF (grpno == 0) THEN
      !       error - group name is invalid
      chstr = Grpn
      CALL omstc(i6, chstr1)
      chstr = optyp
      CALL omstc(i6, chstr1)
      CALL omsti(optno)
      clu = 215
      sgrp = 111
      CALL omsg(Messu, Msgfl, clu, sgrp, Ecount)
   ELSE
      !       group valid, check the member name/subscript reference
      IF (mcur/=grpno) THEN
         !         need to know whats valid and how many there are
         sgrp = grpno + 1
         initfg = 1
         mmax = 0
         Loop_1_2: DO
            clen = 80
            CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, inbuf1, cont)
            initfg = 0
            mmax = mmax + 1
            READ(inbuff, 99001) mkywds(mmax)
            IF (cont/=1 .OR. mmax >= 50) THEN
               mcur = grpno
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF

      IF (Memn == "      ") THEN
         !         all members are implied
         DO n = 1, mmax
            sgrp = n + ggrp(grpno)
            CALL memts(Messu, Msgfl, sclu, sgrp, Memsb, optyp, optno, Grpn, Eunits, uunits, &
                  Maxosv, Osv, Rwfg, Mxttb, Nts, Ecount, Tabl, Tablr)
         END DO
      ELSE
         !         only one member is involved, check the name
         chstr = Memn
         n = chkstr(i6, mmax, chstr1, mkywd1)

         IF (n == 0) THEN
            !           error - invalid member name
            chstr = optyp
            CALL omstc(i6, chstr1)
            CALL omsti(optno)
            chstr = Grpn
            CALL omstc(i6, chstr1)
            chstr = Memn
            CALL omstc(i6, chstr1)
            clu = 215
            sgrp = 112
            CALL omsg(Messu, Msgfl, clu, sgrp, Ecount)
         ELSE
            !           ok - process this member
            sgrp = n + ggrp(grpno)
            CALL memts(Messu, Msgfl, sclu, sgrp, Memsb, optyp, optno, Grpn, Eunits, uunits, &
                  Maxosv, Osv, Rwfg, Mxttb, Nts, Ecount, Tabl, Tablr)
         END IF
      END IF
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a6, i4)

END SUBROUTINE opnts


SUBROUTINE memts(Messu, Msgfl, Sclu, Sgrp, Memsb, Optyp, Optno, Grpn, Eunits, Uunits, Maxosv, Osv, &
      Rwfg, Maxttb, Nts, Ecount, Tabl, Tablr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a single member (n)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(INOUT) :: Sgrp
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Memsb
   CHARACTER(6), INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Optno
   CHARACTER(6), INTENT(IN) :: Grpn
   INTEGER, INTENT(IN) :: Eunits
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(IN), DIMENSION(Maxosv) :: Osv
   INTEGER, INTENT(IN) :: Rwfg
   INTEGER, INTENT(IN) :: Maxttb
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT), DIMENSION(10, Maxttb) :: Tabl
   REAL, INTENT(OUT), DIMENSION(10, Maxttb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of message file
   !     SCLU   - current cluster in message file
   !     SGRP   - current group in message file
   !     MEMSB  - ???
   !     OPTYP  - operation type
   !     OPTNO  - ???
   !     GRPN   - ???
   !     EUNITS - ???
   !     UUNITS - system of units   1-english, 2-metric
   !     OSV    - ???
   !     RWFG   - read write flag, 1-write, 2-read
   !     NTS    - ???
   !     ECOUNT - count(s) of specific errors
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(3, 2, 2), SAVE :: proarr

   !  + + + LOCAL VARIABLES + + +
   REAL :: add, mult
   CHARACTER(6) :: chstr, memn
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER :: clen, clu, cont, errfg, grp, i6, initfg, j, k, k1, l, maxsb1, maxsb2, mdim1, mio, &
         mkind, msect, ofonfg, osvbas, osvoff, procfg, sptrn, sub1, sub1hi, sub1lo, sub2, &
         sub2hi, sub2lo
   CHARACTER(1), DIMENSION(80) :: inbuf1
   CHARACTER(80) :: inbuff
   REAL, DIMENSION(2, 2, 2) :: ltval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(inbuf1, inbuff)
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: ivalue

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA proarr/0, 1, 0, 3, 0, 1, 0, 0, 0, 1, 1, 2/

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i6 = 6

   !     get info about this member from message file
   initfg = 1
   clen = 80
   CALL wmsgtt(Msgfl, Sclu, Sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99001) memn, mdim1, maxsb1, maxsb2, mkind, sptrn, msect, mio, osvbas, osvoff, &
         ((ltval(k, l, 1), k = 1, 2), l = 1, 2)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a6, i3, 3X, 2I6, 4I2, i5, i6, 13X, 2(f4.0, f8.0))
   initfg = 0
   clen = 80
   CALL wmsgtt(Msgfl, Sclu, Sgrp, initfg, clen, inbuf1, cont)
   READ(inbuff, 99002)((ltval(k, l, 2), k = 1, 2), l = 1, 2)
   99002 FORMAT(56X, 2(f4.0, f8.0))

   !     section off(1) or on(2)

   IF (msect > 0) THEN
      !       timseries associated with module section,
      !       section may not be active - check active sections vector
      ofonfg = Osv(msect) + 1
   ELSE
      !       section always on
      ofonfg = 2
   END IF

   !       can happen for hydr dynamic wave, set to 2
   IF (ofonfg == 3) ofonfg = 2

   k1 = mio + 1
   procfg = proarr(k1, ofonfg, Rwfg)

   IF (procfg == 0) THEN
      !       dont process, not active
   ELSE IF (procfg == 1) THEN
      !       check subscripts to make sure this member is used
      errfg = 0
      !       some data which have come from message file may be pointers to
      !       osv locations containing the actual information - process these
      !       max values for subscripts
      maxsb1 = ivalue(maxsb1, Maxosv, Osv)
      maxsb2 = ivalue(maxsb2, Maxosv, Osv)

      IF ((maxsb1 > 0) .AND. (maxsb2 > 0)) THEN
         !         dont process, maximum subscript is zero - treat like procfg=0
         !         process the member, assume no problem with subscripts

         IF ((Memsb(2) < 0) .OR. (Memsb(2) > maxsb2)) THEN
            !           error - subscript out of range
            errfg = 1
            chstr = Optyp
            CALL omstc(i6, chstr1)
            CALL omsti(Optno)
            chstr = Grpn
            CALL omstc(i6, chstr1)
            chstr = memn
            CALL omstc(i6, chstr1)
            CALL omsti(Memsb(2))
            clu = 215
            grp = 115
            CALL omsg(Messu, Msgfl, clu, grp, Ecount)
            Memsb(2) = 1
         END IF

         IF (Memsb(2) == 0) THEN
            !           whole possible range
            sub2lo = 1
            sub2hi = maxsb2
         ELSE
            !           just specified value
            sub2lo = Memsb(2)
            sub2hi = Memsb(2)
         END IF

         !         look at first subscript
         IF ((Memsb(1) < 0) .OR. (Memsb(1) > maxsb1)) THEN
            !           error - subscript out of range
            errfg = 1
            chstr = Optyp
            CALL omstc(i6, chstr1)
            CALL omsti(Optno)
            chstr = Grpn
            CALL omstc(i6, chstr1)
            chstr = memn
            CALL omstc(i6, chstr1)
            CALL omsti(Memsb(1))
            clu = 215
            grp = 115
            CALL omsg(Messu, Msgfl, clu, grp, Ecount)
            Memsb(1) = 1
         ELSE IF (Memsb(1) == 0) THEN
            !           whole possible range
            sub1lo = 1
            sub1hi = maxsb1
         ELSE
            !           just specified value
            sub1lo = Memsb(1)
            sub1hi = Memsb(1)
         END IF

         IF (errfg == 0) THEN
            !           unit system conversion constants
            IF ((Eunits == 1) .OR. (Eunits == 2)) THEN
               add = ltval(1, Eunits, Uunits)
               mult = ltval(2, Eunits, Uunits)
            ELSE
               add = 0.0
               mult = 1.0
            END IF
            !           built output table
            DO sub2 = sub2lo, sub2hi
               DO sub1 = sub1lo, sub1hi
                  !               enter this time series in the results table
                  Nts = Nts + 1
                  !               member name
                  !               write(messu,*) 'in hrints with memn ',memn,nts
                  READ(memn, 99003)(Tabl(j, Nts), j = 1, 2)
                  99003 FORMAT(a4, a2)
                  !               subscripts
                  Tabl(3, Nts) = sub1
                  Tabl(4, Nts) = sub2

                  !               osv offset
                  Tabl(5, Nts) = osvbas + osvoff + (sub2 - 1) * mdim1 + sub1 - 1
                  Tabl(6, Nts) = mkind
                  Tabl(7, Nts) = sptrn
                  Tablr(8, Nts) = add
                  Tablr(9, Nts) = mult
               END DO
            END DO
         END IF
      END IF
   ELSE IF (procfg == 2) THEN
      !       trying to output an input only timeseries
      errfg = 1
      chstr = Optyp
      CALL omstc(i6, chstr1)
      CALL omsti(Optno)
      chstr = Grpn
      CALL omstc(i6, chstr1)
      chstr = memn
      CALL omstc(i6, chstr1)
      clu = 215
      grp = 96
      CALL omsg(Messu, Msgfl, clu, grp, Ecount)
   ELSE IF (procfg == 3) THEN
      !       trying to input an output only timeseries
      errfg = 1
      chstr = Optyp
      CALL omstc(i6, chstr1)
      CALL omsti(Optno)
      chstr = Grpn
      CALL omstc(i6, chstr1)
      chstr = memn
      CALL omstc(i6, chstr1)
      clu = 215
      grp = 97
      CALL omsg(Messu, Msgfl, clu, grp, Ecount)
   END IF

END SUBROUTINE memts


FUNCTION ivalue(Ival, Maxosv, Osv)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Look at a supplied integer value.  if it's positive, return the
   !     value, if negative return the value in the osv with a virtual
   !     origin equal to its absolute value.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(IN) :: Ival
   INTEGER, INTENT(IN), DIMENSION(Maxosv) :: Osv

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IVAL   - value supplied
   !     MAXOSV - maximum size of osv
   !     OSV    - operation status vector

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addr

   !  + + + FUNCTIONS + + +
   INTEGER :: ivalue

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Ival >= 0) THEN
      !       positive, return the value
      ivalue = Ival
   ELSE
      !       negative, return value from osv at position value
      addr = iabs(Ival)
      ivalue = Osv(addr)
   END IF

END FUNCTION ivalue


SUBROUTINE pairs(Tran, Area, Mlfact, Mfactr, Wkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         samdcd => crinv3_samdcd, &
         sdelt => crinv3_sdelt, &
         sfrc => crinv3_sfrc, &
         sgapcd => crinv3_sgapcd, &
         snts => crinv3_snts, &
         snum => crinv3_snum, &
         stabl => crinv3_stabl, &
         stablr => crinv3_stablr, &
         svolno => crinv3_svolno, &
         tamdcd => crinv3_tamdcd, &
         tdelt => crinv3_tdelt, &
         tfrc => crinv3_tfrc, &
         tgapcd => crinv3_tgapcd, &
         tnts => crinv3_tnts, &
         tnum => crinv3_tnum, &
         trntab => crinv3_trntab, &
         ttabl => crinv3_ttabl, &
         ttablr => crinv3_ttablr, &
         tvolno => crinv3_tvolno
   USE hspf_run_interpreter_character_state, ONLY: extkwl, &
         svolc, &
         sgrpn, &
         tvolc, &
         tgrpn, &
         trnkw1, &
         svolc1, &
         tvolc1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check pairs of entries in source and target tables and write
   !     paired entries to workfl

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(4), INTENT(IN) :: Tran
   REAL, INTENT(IN) :: Area
   REAL, INTENT(IN) :: Mlfact
   REAL, INTENT(IN) :: Mfactr
   INTEGER, INTENT(INOUT) :: Wkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TRAN   - ???
   !     AREA   - area term for pair, -999 for ignore
   !     MLFACT - mass-link conversion factor if SCHEM-ML, else 1.0
   !     MFACTR - ???
   !     WKEY   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, b, sadd, smult, tadd, tmult
   INTEGER :: case, diff, errfg, i0, i4, i6, i8, j, len, messu, msgfl, mxky, n, numbr, rwfg, sclu, &
         sgrp, skind, sptrn, stkind, sttran, tkind
   CHARACTER(6) :: chstr
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER, DIMENSION(8) :: idum1
   INTEGER, DIMENSION(10) :: idum2
   INTEGER, DIMENSION(50) :: rec
   REAL, DIMENSION(50) :: rrec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)
   EQUIVALENCE(rec(1), rrec(1))

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, workio, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i4 = 4
   i6 = 6
   i8 = 8
   sclu = 215

   CALL zipi(i8, i0, idum1)
   j = 10
   CALL zipi(j, i0, idum2)

   messu = FIle(1)
   msgfl = FIle(15)

   diff = SNts - TNts
   IF (diff > 0) THEN
      numbr = TNts
   ELSE
      numbr = SNts
   END IF

   IF (SNts == 0 .OR. TNts == 0) numbr = 0

   IF (numbr > 0) THEN
      !       there are 1 or more pairs to process
      errfg = 0

      !       check time step relationship for aggregation to wdm dataset;
      !       set wdm target time step to inpad time step of source if
      !       aggregation not being performed
      IF (TVolc(1:3) == EXtkwl(3)(1:3)) THEN
         !         target is wdm dataset
         IF (TDelt > SDelt .AND. (TGapcd == 1 .OR. TGapcd == 3)) THEN
            !           wdm dataset timestep > opn timestep and aggregation is on
            IF (mod(TDelt, SDelt)/=0) THEN
               !             error - wdm time step not even multiple of opn timestep
               sgrp = 150
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
            END IF
            IF (TGapcd == 3) TGapcd = 1
         ELSE
            !           aggregation not being performed
            IF (TGapcd == 2 .OR. TGapcd == 3) THEN
               !             vbtime is 1, check time step
               IF (SDelt/=TDelt) THEN
                  !               error, time step of dataset and run dont match
                  sgrp = 150
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               END IF
            END IF
            TGapcd = 0
            TDelt = SDelt
         END IF
      END IF

      !       now check for compatibility of time intervals
      IF (SDelt == TDelt) THEN
         case = 1
      ELSE
         IF (mod(SDelt, TDelt)/=0) THEN
            IF (mod(TDelt, SDelt)/=0) THEN
               !             error - source and target time intervals not
               !             compatible
               CALL omstc(i6, SVolc1)
               CALL omsti(SVolno)
               CALL omstc(i6, TVolc1)
               CALL omsti(TVolno)
               sgrp = 116
               CALL omsg(messu, msgfl, sclu, sgrp, ECount)
               errfg = 1
            END IF
         END IF

         IF (SDelt > TDelt) THEN
            case = 2
         ELSE
            case = 3
         END IF
      END IF

      IF (errfg == 0) THEN
         !         process the entries
         DO n = 1, numbr
            !           check the next source/target pair
            skind = STabl(6, n)
            tkind = TTabl(6, n)

            IF (skind == 1) THEN
               !             source timeseries is point
               IF (tkind == 1 .OR. tkind == 3) THEN
                  !               point to point (since target is point or undefined)
                  stkind = 1
               ELSE
                  !               point to mean
                  stkind = 3
               END IF
            ELSE IF (skind == 2) THEN
               !             source timeseries is mean
               IF (tkind == 1) THEN
                  !               mean to point - error
                  errfg = 1
                  stkind = 0
                  CALL omstc(i6, SVolc1)
                  CALL omsti(SVolno)
                  chstr = SGrpn
                  CALL omstc(i6, chstr1)
                  WRITE(chstr, 99002)(STabl(j, n), j = 1, 2)
                  CALL omstc(i6, chstr1)
                  CALL omsti(STabl(3, n))
                  CALL omsti(STabl(4, n))
                  CALL omstc(i6, TVolc1)
                  CALL omsti(TVolno)
                  chstr = TGrpn
                  CALL omstc(i6, chstr1)
                  WRITE(chstr, 99002)(TTabl(j, n), j = 1, 2)
                  CALL omstc(i6, chstr1)
                  CALL omsti(TTabl(3, n))
                  CALL omsti(TTabl(4, n))
                  sgrp = 117
                  CALL omsg(messu, msgfl, sclu, sgrp, ECount)

               ELSE
                  !               mean to mean  (target is either mean or undefined)
                  stkind = 2
               END IF
            ELSE IF (skind == 3) THEN
               !             skind is undefined so base stkind on tkind
               !             this is for sequential input
               IF (tkind == 1) THEN
                  stkind = 1
               ELSE IF (tkind == 2) THEN
                  stkind = 2
               END IF
            END IF

            IF (errfg/=1) THEN
               !             ok - continue
               IF (Tran == "    ") THEN
                  !               use default source/target transformation functional
                  sptrn = TTabl(7, n)
                  IF (sptrn > 0 .AND. SDelt == 1440) THEN
                     !                 a special disaggregation functional is to be used
                     sttran = sptrn
                  ELSE
                     !                 default functional to be used
                     sttran = TRntab(9, stkind, case)
                     !                 change default intp or last to aver if wdm or dss
                     !                 source, or dss target
                     IF ((SVolc(1:3) == EXtkwl(3)(1:3)) .OR. (SVolc(1:4) == EXtkwl(4)) .OR. &
                           (TVolc(1:4) == EXtkwl(4))) THEN
                        IF (sttran == 7 .OR. sttran == 8) sttran = 3
                     END IF
                  END IF
               ELSE
                  !               check supplied transformation functional
                  chstr(1:4) = Tran
                  sttran = chkstr(i4, i8, chstr1, TRnkw1)
                  IF (sttran == 0) THEN
                     !                 invalid functional keyword
                     errfg = 1
                  ELSE
                     !                 valid keyword so far, but must check wdm source
                     !                 and other sources separately
                     errfg = 0
                     !                 sources other than wdm - regular functionals are used;
                     !                 this is ok since disagg to a wdm target is not allowed,
                     !                 and intp is not implemented for wdm put;
                     !                 sdelt <= tdelt for wdm put
                     !                   transformation not allowed
                     IF (TRntab(sttran, stkind, case) == 0) errfg = 1
                     !                 check wdm and dss source, and dss target separately
                     IF ((SVolc(1:3) == EXtkwl(3)(1:3)) .OR. (SVolc(1:4) == EXtkwl(4)) .OR. &
                           (TVolc(1:4) == EXtkwl(4))) THEN
                        IF ((sttran == 7) .OR. (sttran == 8)) THEN
                           !                     intp/last not valid
                           errfg = 1
                        ELSE IF ((sttran == 1) .OR. (sttran == 3)) THEN
                           !                     same/aver is valid
                           errfg = 0
                        END IF
                     END IF
                  END IF

                  IF (errfg == 1) THEN
                     !                 error - invalid source/target transformation
                     !                 functional
                     CALL omstc(i6, SVolc1)
                     CALL omsti(SVolno)
                     chstr = SGrpn
                     CALL omstc(i6, chstr1)
                     WRITE(chstr, 99002)(STabl(j, n), j = 1, 2)
                     CALL omstc(i6, chstr1)
                     CALL omsti(STabl(3, n))
                     CALL omsti(STabl(4, n))
                     chstr(1:4) = Tran
                     CALL omstc(i4, chstr1)
                     CALL omsti(stkind)
                     CALL omsti(case)
                     CALL omstc(i6, TVolc1)
                     CALL omsti(TVolno)
                     chstr = TGrpn
                     CALL omstc(i6, chstr1)
                     WRITE(chstr, 99002)(TTabl(j, n), j = 1, 2)
                     CALL omstc(i6, chstr1)
                     CALL omsti(TTabl(3, n))
                     CALL omsti(TTabl(4, n))
                     sgrp = 118
                     CALL omsg(messu, msgfl, sclu, sgrp, ECount)
                  END IF
               END IF

               IF (errfg == 0) THEN
                  !               derive composite pair of constants for linear transform
                  smult = STablr(9, n)
                  sadd = STablr(8, n)
                  tmult = TTablr(9, n)
                  tadd = TTablr(8, n)
                  !C
                  !C               mfactr is user-supplied factor, check for default value
                  !                IF ((ABS(MFACTR)) .LE. 0.0) THEN
                  !                  MFACTR= 1.0
                  !                END IF

                  a = (tmult / smult) * Mfactr
                  IF (abs(a - 1.0) < 0.001) a = 1.0

                  b = (tadd - Mfactr * sadd) * tmult
                  IF (abs(b - 0.0) < 0.0001) b = 0.0

                  !               put this pair in workfl
                  Wkey = Wkey + 1
                  !               make up rec
                  READ(SVolc, 99001)(rec(j), j = 1, 2)
                  rec(3) = SNum
                  rec(4) = SDelt
                  READ(SGrpn, 99001)(rec(j), j = 5, 6)
                  DO j = 1, 5
                     rec(j + 6) = STabl(j, n)
                     rec(j + 32) = TTabl(j, n)
                  END DO
                  rec(12) = SAmdcd
                  rec(13) = SGapcd
                  rec(14) = SFrc
                  DO j = 1, 8
                     rec(j + 14) = idum1(j)
                  END DO
                  !               addition for enhanced timser output
                  rec(19) = SDelt
                  rec(20) = sttran
                  IF (abs(Area + 999.0) > 1.0E-5) THEN
                     !                 area term specified, primary for update during run
                     rrec(21) = Area
                     !thj              changed from MFACTR/AREA to handle case if AREA=0
                     !thj              this version preserves intent "everything but SCHEMATIC area"
                     rrec(22) = (tmult / smult) * Mlfact
                  ELSE
                     rrec(21) = Mfactr
                     rrec(22) = 1.0
                  END IF
                  !               end addition
                  rec(23) = stkind
                  rec(24) = sttran
                  rrec(25) = a
                  rrec(26) = b
                  READ(TVolc, 99001)(rec(j), j = 27, 28)
                  rec(29) = TNum
                  rec(30) = TDelt
                  READ(TGrpn, 99001)(rec(j), j = 31, 32)
                  rec(38) = TAmdcd
                  rec(39) = TGapcd
                  rec(40) = TFrc
                  DO j = 1, 10
                     rec(j + 40) = idum2(1)
                  END DO
                  rrec(45) = (tmult / smult)

                  rwfg = 1
                  len = 50
                  mxky = 0
                  CALL workio(rwfg, len, Wkey, rec, mxky)
               END IF
            END IF
         END DO
      END IF
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4, a2)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(a4, a2)

END SUBROUTINE pairs


SUBROUTINE schblk(Opst, Opnd, Keyst, Keynd, Maxmlk, Mslinx, Nmltbs, Wkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         samdcd => crinv3_samdcd, &
         sdelt => crinv3_sdelt, &
         sfrc => crinv3_sfrc, &
         sgapcd => crinv3_sgapcd, &
         snts => crinv3_snts, &
         snum => crinv3_snum, &
         stabl => crinv3_stabl, &
         stablr => crinv3_stablr, &
         svolno => crinv3_svolno, &
         tamdcd => crinv3_tamdcd, &
         tdelt => crinv3_tdelt, &
         tfrc => crinv3_tfrc, &
         tgapcd => crinv3_tgapcd, &
         tnts => crinv3_tnts, &
         tnum => crinv3_tnum, &
         ttabl => crinv3_ttabl, &
         ttablr => crinv3_ttablr, &
         tvolno => crinv3_tvolno
   USE hspf_crintp_parameters, ONLY: maxopn, &
         maxttb
   USE hspf_run_interpreter_character_state, ONLY: svolc, &
         sgrpn, &
         tvolc, &
         tgrpn, &
         svolc1, &
         tvolc1
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXCNX = 250

   !  + + + PURPOSE + + +
   !     Expand and check any entries for a given exgrp, in the schematics
   !     block.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Maxmlk
   INTEGER, INTENT(IN), DIMENSION(Maxmlk, 3) :: Mslinx
   INTEGER, INTENT(IN) :: Nmltbs
   INTEGER, INTENT(INOUT) :: Wkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPST   - ???
   !     OPND   - ???
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     MAXMLK - maximum number of mass-link tables
   !     MSLINX - ???
   !     NMLTBS - ???
   !     WKEY   - ???

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3, OSV + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: area, mfactr, mlfact
   INTEGER :: bgrp, cnnxn, dumtpl, eunits, grp, gtcod, i, i6, itsr, messu, msgfl, mslktb, numcon, &
         rwfg, sclu, sgrp, sxgrp, tgrp, tsbkcd, txgrp
   REAL, DIMENSION(MAXCNX) :: conv, mfct
   INTEGER, DIMENSION(2) :: dtmsub, dumsms, smemsb, tmemsb
   CHARACTER(4) :: dumamd, dumsgp, dumssy, dumtgp, dumtrn, dumtsy, tran
   CHARACTER(6) :: dumsgn, dumsmb, dumtgn, dumtmb, smemn, tmemn
   CHARACTER(6), DIMENSION(MAXCNX) :: sgpnam, smmnam, tgpnam, tmmnam
   INTEGER, DIMENSION(2, MAXCNX) :: smmsub, tmmsub
   CHARACTER(4), DIMENSION(MAXCNX) :: transf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gttmrc, omsg, omstc, omsti, opnts, pairs, pschem, toptno

   !     + + + HISTORY + + +
   !     12/7/2004  jlk&pbd added area

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 215
   messu = FIle(1)
   msgfl = FIle(15)
   i6 = 6

   IF (OUtlev > 4) THEN
      !       processing message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING ANY ENTRIES IN SCHEMATICS BLOCK")
   END IF

   tsbkcd = 4
   itsr = Keyst
   bgrp = 54
   Loop_1_1: DO

      !       get a schematic entry (first schematic entry if first time through)
      CALL gttmrc(tsbkcd, Keynd, messu, msgfl, sclu, bgrp, itsr, ECount, SVolc, SVolno, dumsgn, &
            dumsmb, dumsms, dumssy, dumsgp, area, dumtrn, TVolc, TVolno, mslktb, dumtpl, &
            dumtgn, dumtmb, dtmsub, dumtsy, dumtgp, dumamd, gtcod)

      IF (gtcod == 4) THEN
         !         schematic entry, expand it
         CALL pschem(msgfl, messu, MAXOPN, OPntab, Opst, Opnd, SVolc, SVolno, TVolc, TVolno, area, &
               Maxmlk, Mslinx, Nmltbs, mslktb, MAXCNX, ECount, sgpnam, smmnam, smmsub, mfct, &
               conv, transf, tgpnam, tmmnam, tmmsub, numcon)
         IF (numcon > 0) THEN
            !           process each connection implied by the schematic entry
            DO cnnxn = 1, numcon
               !             assign necessary variables for subroutines opnts and pairs
               mfactr = mfct(cnnxn)
               mlfact = conv(cnnxn)
               tran = transf(cnnxn)
               SGrpn = sgpnam(cnnxn)
               smemn = smmnam(cnnxn)
               TGrpn = tgpnam(cnnxn)
               tmemn = tmmnam(cnnxn)
               DO i = 1, 2
                  smemsb(i) = smmsub(i, cnnxn)
                  IF (tmmsub(i, cnnxn) >= 1) THEN
                     !                 mass-link specified subscript overrides schematic default
                     tmemsb(i) = tmmsub(i, cnnxn)
                  ELSE
                     !                 use default
                     tmemsb(i) = dtmsub(i)
                  END IF
               END DO

               !             check the source opn-id
               SNum = opnno(SVolc, SVolno, SVolno, MAXOPN, OPntab, Opst, Opnd)

               IF (SNum > 0) THEN
                  !               entry in this exgrp matches the source spec
                  sxgrp = OPntab(5, SNum)
                  sgrp = OPntab(6, SNum)
                  SDelt = GRptab(3, sgrp)
                  !               dummy values
                  SAmdcd = 0
                  SGapcd = 0
                  SFrc = 0
                  !               check the supplied group and member-ids
                  eunits = 0
                  !               reading timseries
                  rwfg = 2
                  CALL opnts(SNum, MAXOPN, OPntab, msgfl, messu, SGrpn, rwfg, smemn, smemsb, &
                        MAXOSV, MAXTTB, ECount, eunits, OSv, SNts, STabl, STablr)

                  !               check the supplied target opn-id
                  !               check that the opn-type number is valid
                  CALL toptno(messu, msgfl, TVolno, TVolno, ECount)

                  !               check the target opn-id
                  TNum = opnno(TVolc, TVolno, TVolno, MAXOPN, OPntab, Opst, Opnd)

                  IF (TNum/=0) THEN
                     !                 process the target
                     tgrp = OPntab(6, TNum)
                     TDelt = GRptab(3, tgrp)
                     !                 dummy values
                     TAmdcd = 0
                     TGapcd = 0
                     TFrc = 0
                     !                 writing timseries
                     rwfg = 1
                     !                 check and expand supplied group and member ids
                     CALL opnts(TNum, MAXOPN, OPntab, msgfl, messu, TGrpn, rwfg, tmemn, tmemsb, &
                           MAXOSV, MAXTTB, ECount, eunits, OSv, TNts, TTabl, TTablr)

                     !                 check that source/target relationship is valid
                     txgrp = OPntab(6, TNum)
                     IF (SNum >= TNum .OR. sxgrp/=txgrp) THEN
                        !                   error - source/target operations are incompatible;
                        !                   will be ignored
                        CALL omstc(i6, SVolc1)
                        CALL omsti(SVolno)
                        CALL omstc(i6, TVolc1)
                        CALL omsti(TVolno)
                        grp = 119
                        CALL omsg(messu, msgfl, sclu, grp, ECount)
                     ELSE
                        !                   match individual time series now situated in
                        !                   source and target tables.  write matched entries
                        !                   to workfl
                        CALL pairs(tran, area, mlfact, mfactr, Wkey)
                     END IF
                     !                 nothing in this exin group matches target
                  ELSE IF (OUtlev > 4) THEN
                     WRITE(messu, 99002)
                     99002 FORMAT(/, " THE FOLLOWING TARGET OPN-ID SPECIFICATION ", &
                           "IS NOT IN THE")
                     WRITE(messu, 99003) TVolc, TVolno
                     99003 FORMAT(" SAME INGRP AS THE SOURCE OPN - ENTRY IGNORED    ", a6, i4)
                  END IF
               END IF
            END DO
         END IF
      END IF

      IF (gtcod/=4) THEN

         IF (OUtlev > 4) THEN
            !       end processing message
            WRITE(messu, 99004)
            99004 FORMAT(/, " FINISHED PROCESSING ANY ENTRIES IN SCHEMATICS BLOCK")
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE schblk


SUBROUTINE srcblk(Opst, Opnd, Keyst, Keynd, Sdatim, Edatim, Sftkst, Sftknd, Ihmfg, Wkey, Wkstes, &
      Wkndes)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         samdcd => crinv3_samdcd, &
         sdelt => crinv3_sdelt, &
         sfrc => crinv3_sfrc, &
         sgapcd => crinv3_sgapcd, &
         snts => crinv3_snts, &
         snum => crinv3_snum, &
         stabl => crinv3_stabl, &
         stablr => crinv3_stablr, &
         sunits => crinv3_sunits, &
         svolno => crinv3_svolno, &
         tamdcd => crinv3_tamdcd, &
         tdelt => crinv3_tdelt, &
         tfrc => crinv3_tfrc, &
         tgapcd => crinv3_tgapcd, &
         tnts => crinv3_tnts, &
         tnum => crinv3_tnum, &
         ttabl => crinv3_ttabl, &
         ttablr => crinv3_ttablr, &
         tvolno => crinv3_tvolno
   USE hspf_crintp_parameters, ONLY: maxopn, &
         maxttb
   USE hspf_run_interpreter_character_state, ONLY: svolc, &
         sgrpn, &
         tvolc, &
         tgrpn
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     expand and check entries in ext sources block, for a given range
   !     of operations, and chain by target opn sequence order

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Sftkst
   INTEGER, INTENT(IN) :: Sftknd
   INTEGER, INTENT(IN) :: Ihmfg
   INTEGER, INTENT(INOUT) :: Wkey
   INTEGER, INTENT(OUT) :: Wkstes
   INTEGER, INTENT(OUT) :: Wkndes

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPST   - ???
   !     OPND   - ???
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     SDATIM - ???
   !     EDATIM - ???
   !     SFTKST - ???
   !     SFTKND - ???
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     WKEY   - ???
   !     WKSTES - ???
   !     WKNDES - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3, OSV + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: amdst, dumamd, dumtgp, dumtsy, sgapst, ssyst, tran
   INTEGER :: bgrp, dumtvn, gtcod, i1, i2, i3, i4, itsr, messu, msgfl, rwfg, sclu, start, tgrp, &
         topfst, toplst, tsbkcd, wknd, wkst
   REAL :: mfactr
   CHARACTER(6) :: smemn, tmemn
   INTEGER, DIMENSION(2) :: smemsb, tmemsb

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chain, extts, gttmrc, opnts, pairs, toptno, wkdmp1

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets
   !     12/7/2004   jlk&pbd added dummy area

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   messu = FIle(1)
   msgfl = FIle(15)

   sclu = 215

   !     wkst is key at which first record will be written to workfl,
   !     if any are written
   wkst = Wkey + 1

   IF (OUtlev > 4) THEN
      !       processing message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING ANY ENTRIES IN EXT SOURCES BLOCK")
   END IF

   tsbkcd = 1
   itsr = Keyst
   bgrp = 50

   !       get an ext sources entry (first entry if first time through)
   100 CALL gttmrc(tsbkcd, Keynd, messu, msgfl, sclu, bgrp, itsr, ECount, SVolc, SVolno, SGrpn, &
         smemn, smemsb, ssyst, sgapst, mfactr, tran, TVolc, dumtvn, topfst, toplst, &
         TGrpn, tmemn, tmemsb, dumtsy, dumtgp, dumamd, gtcod)
   IF (gtcod == 1) THEN
      !         ext sources entry, process

      !         check whether target reference is valid and if it covers
      !         any time series in this exgroup
      CALL toptno(messu, msgfl, topfst, toplst, ECount)
      TNum = opnno(TVolc, topfst, toplst, MAXOPN, OPntab, Opst, Opnd)

      IF (TNum > 0) THEN
         !           at least one operation in this exgroup is included in this
         !           entry - check entry in detail and expand it if necessary

         !           source reference
         !           for ext sources, access mode is not meaningful
         amdst = "    "
         i1 = 0
         CALL extts(smemn, smemsb, ssyst, amdst, sgapst, Sdatim, Edatim, SVolc, SVolno, Sftkst, &
               Sftknd, i1, MAXTTB, Ihmfg, SNum, SDelt, SUnits, SGrpn, SNts, SAmdcd, SFrc, &
               SGapcd, STabl, STablr)
         Loop_1_1: DO

            !           whiledo tnum not= 0
            IF (TNum/=0) THEN
               TVolno = OPntab(3, TNum)
               tgrp = OPntab(6, TNum)
               TDelt = GRptab(3, tgrp)
               !               dummy values
               TAmdcd = 0
               TGapcd = 0
               TFrc = 0
               !               writing timeseries
               rwfg = 1
               !               check target reference
               CALL opnts(TNum, MAXOPN, OPntab, msgfl, messu, TGrpn, rwfg, tmemn, tmemsb, MAXOSV, &
                     MAXTTB, ECount, SUnits, OSv, TNts, TTabl, TTablr)

               !               match source and target entries,
               !               write matched pairs to workfl
               CALL pairs(tran, -999.0, 1.0, mfactr, Wkey)

               !               find the next target opn for this entry
               start = TNum + 1
               TNum = opnno(TVolc, topfst, toplst, MAXOPN, OPntab, start, Opnd)
            END IF
            IF (TNum == 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF
   !       loop back if more entries
   IF (gtcod == 1) GOTO 100

   IF (Wkey >= wkst) THEN
      !       something was written to workfl
      wknd = Wkey

      !       sort, using pointers, in target opn seq order and keep workfl
      !       keys in opntab
      i1 = 29
      i2 = 41
      i3 = 9
      i4 = 10
      CALL chain(Opst, Opnd, wkst, wknd, i1, i2, i3, i4, MAXOPN, OPntab, Wkstes, Wkndes)

      !         dump records written to workfl
      IF (OUtlev > 5) CALL wkdmp1(wkst, wknd, messu)
   END IF

   IF (OUtlev > 4) THEN
      !       done processing message
      WRITE(messu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING ANY ENTRIES IN EXT SOURCES BLOCK")
   END IF

END SUBROUTINE srcblk


SUBROUTINE tarblk(Opst, Opnd, Keyst, Keynd, Sdatim, Edatim, Tftkst, Tftknd, Ihmfg, Wkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         samdcd => crinv3_samdcd, &
         sdelt => crinv3_sdelt, &
         sfrc => crinv3_sfrc, &
         sgapcd => crinv3_sgapcd, &
         snts => crinv3_snts, &
         snum => crinv3_snum, &
         stabl => crinv3_stabl, &
         stablr => crinv3_stablr, &
         svolno => crinv3_svolno, &
         tamdcd => crinv3_tamdcd, &
         tdelt => crinv3_tdelt, &
         tfrc => crinv3_tfrc, &
         tgapcd => crinv3_tgapcd, &
         tnts => crinv3_tnts, &
         tnum => crinv3_tnum, &
         ttabl => crinv3_ttabl, &
         ttablr => crinv3_ttablr, &
         tunits => crinv3_tunits, &
         tvolno => crinv3_tvolno
   USE hspf_crintp_parameters, ONLY: maxopn, &
         maxttb
   USE hspf_run_interpreter_character_state, ONLY: svolc, &
         sgrpn, &
         tvolc, &
         tgrpn
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Expand and check any entries in the ext targets block for this
   !     exgrp.  chain entries by source opn sequence order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Tftkst
   INTEGER, INTENT(IN) :: Tftknd
   INTEGER, INTENT(IN) :: Ihmfg
   INTEGER, INTENT(INOUT) :: Wkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPST   - ???
   !     OPND   - ???
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TFTKST - ???
   !     TFTKND - ???
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     WKEY   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3, OSV + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: amdst, sgapst, ssyst, tgapst, tran, tsyst
   CHARACTER(8) :: atval
   CHARACTER(1), DIMENSION(8) :: atval1
   INTEGER :: bgrp, gtcod, i1, i2, i3, i4, idum1, idum2, itsr, l, messu, msgfl, n, retcod, rwfg, &
         sclu, sgrp, topfst, toplst, tsbkcd, urec, wdmfl, wknd, wkst
   REAL :: mfactr
   CHARACTER(6) :: smemn, tmemn
   INTEGER, DIMENSION(2) :: smemsb, tmemsb
   CHARACTER(80) :: ucirec
   INTEGER, DIMENSION(4) :: wdmsfl

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(atval, atval1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chain, extts, getuci, gttmrc, intchr, opnts, pairs, wdbsac, wdbsgc, wkdmp1

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets
   !     12/7/2004   jlk&pbd added dummy area

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   sclu = 215

   messu = FIle(1)
   DO n = 1, 4
      wdmsfl(n) = FIle(10 + n)
   END DO
   msgfl = FIle(15)

   !     wkst is key at which first record will be written to
   !     workfl, if any are written
   wkst = Wkey + 1

   IF (OUtlev > 4) THEN
      !       processing message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING ANY ENTRIES IN EXT TARGETS BLOCK")
   END IF

   tsbkcd = 3
   itsr = Keyst
   bgrp = 56
   Loop_1_1: DO

      !       get an ext targets entry (first entry if first time through)
      CALL gttmrc(tsbkcd, Keynd, messu, msgfl, sclu, bgrp, itsr, ECount, SVolc, SVolno, SGrpn, &
            smemn, smemsb, ssyst, sgapst, mfactr, tran, TVolc, TVolno, topfst, toplst, &
            TGrpn, tmemn, tmemsb, tsyst, tgapst, amdst, gtcod)

      IF (gtcod == 3) THEN
         !         ext targets entry, process

         !         check the source opn-id
         SNum = opnno(SVolc, SVolno, SVolno, MAXOPN, OPntab, Opst, Opnd)

         IF (SNum > 0) THEN
            !           check and expand the supplied target reference
            CALL extts(tmemn, tmemsb, tsyst, amdst, tgapst, Sdatim, Edatim, TVolc, TVolno, Tftkst, &
                  Tftknd, i1, MAXTTB, Ihmfg, TNum, TDelt, TUnits, TGrpn, TNts, TAmdcd, TFrc, &
                  TGapcd, TTabl, TTablr)

            IF (TVolc(1:3) == "WDM") THEN
               !             need to update scenario/location?
               wdmfl = wdmsfl(tmemsb(2))
               IF (wdmfl/=0) THEN
                  !               WRITE(MESSU,*) 'wdmfl ',WDMFL
                  !               wdm file is available - check attributes
                  n = 290
                  l = 8
                  CALL wdbsgc(wdmfl, TVolno, n, l, atval1, retcod)
                  !               WRITE(MESSU,*) 'dsn location>' // ATVAL // '<'
                  IF (lenstr(8, atval1) == 0) THEN
                     !                 update location
                     atval = SVolc(1:1) // ":"
                     CALL intchr(SVolno, 5, 1, retcod, atval1(3))
                     !                 WRITE(MESSU,*) 'source - ',SVOLC, SVOLNO,'>',ATVAL
                     CALL wdbsac(wdmfl, TVolno, msgfl, n, l, atval1, retcod)
                     WRITE(messu, 99003) TVolno, "LOCATION", atval
                  END IF

                  n = 288
                  l = 8
                  CALL wdbsgc(wdmfl, TVolno, n, l, atval1, retcod)
                  IF (lenstr(8, atval1) == 0) THEN
                     !                 update scenario
                     urec = -1
                     CALL getuci(-1, urec, ucirec)
                     atval = ucirec(5:12)
                     CALL wdbsac(wdmfl, TVolno, msgfl, n, l, atval1, retcod)
                     WRITE(messu, 99003) TVolno, "SCENARIO", atval

                  END IF
               END IF
            END IF

            !           check and expand the supplied source reference
            sgrp = OPntab(6, SNum)
            SDelt = GRptab(3, sgrp)
            !           dummy values
            SAmdcd = 0
            SGapcd = 0
            SFrc = 0
            !           reading timeseries
            rwfg = 2
            CALL opnts(SNum, MAXOPN, OPntab, msgfl, messu, SGrpn, rwfg, smemn, smemsb, MAXOSV, &
                  MAXTTB, ECount, TUnits, OSv, SNts, STabl, STablr)

            !           match any individual time series references situated
            !           in the source and target tables.  write matched
            !           references to workfl.
            CALL pairs(tran, -999.0, 1.0, mfactr, Wkey)
         END IF
      END IF
      IF (gtcod/=3) THEN

         IF (Wkey >= wkst) THEN
            !       something was written to workfl
            wknd = Wkey

            !       chain in source opn sequence order, and keep keys in opntab
            i1 = 3
            i2 = 15
            i3 = 15
            i4 = 16
            CALL chain(Opst, Opnd, wkst, wknd, i1, i2, i3, i4, MAXOPN, OPntab, idum1, idum2)

            !         dump records written to workfl
            IF (OUtlev > 5) CALL wkdmp1(wkst, wknd, messu)
         END IF

         IF (OUtlev > 4) THEN
            !       done processing message
            WRITE(messu, 99002)
            99002 FORMAT(/, " FINISHED PROCESSING ANY ENTRIES IN EXT TARGETS BLOCK")
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1
   99003 FORMAT("   DSN ", i6, " ", a8, " UPDATED TO <", a8, ">")

END SUBROUTINE tarblk
