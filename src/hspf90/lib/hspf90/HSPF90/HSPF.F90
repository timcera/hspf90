SUBROUTINE hspf(Files, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Main routine for HSPF without file management or system dep stuff.
   !     Copies Data Set from User's Control Input to memory, finds start
   !     and end of the Data Set and hands control to appropriate part
   !     of HSPF software for execution of user's instructions.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(15) :: Files
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILES  - unit numbers of files from files block in uci or application
   !     RETCOD - return code - 0:run completed
   !                            1:interp only
   !                            2:errors in interp
   !                            3:no run keyword found

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(20) :: chstr, versn
   CHARACTER(1), DIMENSION(20) :: chstr1
   INTEGER :: clen, cont, ecount, emfg, i0, i1, initfg, iopt, itim, kcnt, messu, mkfils, msgfl, &
         & sclu, sgrp, vercod
   CHARACTER(80) :: cmsg
   INTEGER, DIMENSION(1) :: kwddim, kwdtyp
   CHARACTER(1), DIMENSION(12) :: kwdlib

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dmpkey, filclo, hdmes3, hdmest, inikey, interp, keyuci, osuper, pmxtft, sdelay, &
         & wmsgtt, wmsqck

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'HSPFVER.INC'

   !  + + + END SPECIFICATIONS + + +

   !     WRITE(*,*) 'HSPF:HSPF:entry'
   iopt = 10
   CALL hdmes3(iopt, "HSPF")
   i1 = 1
   i0 = 0
   !     no errors yet
   ecount = 0

   messu = Files(1)
   msgfl = Files(15)

   sclu = 201

   !     title block to output file
   sgrp = 1
   CALL pmxtft(msgfl, messu, sclu, sgrp)

   !     start of job message
   sgrp = 2
   CALL pmxtft(msgfl, messu, sclu, sgrp)

   !     first pre-process input for a data set message
   sgrp = 3
   CALL pmxtft(msgfl, messu, sclu, sgrp)

   !     check hspfmsg.wdm version for compatibility
   sgrp = 6
   !     check existence of version info in hspfmsg.wdm
   CALL wmsqck(msgfl, sclu, sgrp, vercod)
   IF (vercod == 1) THEN
      !       do check
      initfg = 1
      clen = 20
      CALL wmsgtt(msgfl, sclu, sgrp, initfg, [clen], chstr1, cont)
      !       compare CHSTR with version info
      !         message file incompatible, throw up warning
      IF (versn/=chstr) vercod = 0
   END IF
   IF (vercod == 0) THEN
      cmsg = "Warning: incompatible msg file for HSPF version " // versn
      WRITE(*, *) cmsg
      WRITE(messu, *) cmsg
      WRITE(messu, *)
      WRITE(messu, *) "RRRR"
      WRITE(messu, *) chstr
      WRITE(messu, *) versn
      WRITE(messu, *) "RRRR"
   END IF

   !     get major keywords (RUN)
   sgrp = 21
   initfg = 1
   clen = 20
   CALL wmsgtt(msgfl, sclu, sgrp, initfg, [clen], chstr1, cont)
   READ(chstr, 99001) kwdlib, kwddim, kwdtyp

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12A1, 2I4)

   !     look for a fresh set of keywords
   CALL inikey

   !     look for major keywords
   clen = 4
   CALL keyuci(i1, clen, i0, i0, i1, kwdlib, kwddim, kwdtyp, ecount, kcnt)
   CALL dmpkey
   IF (ecount == 0) THEN
      !       a clean run data set was found, interpret it
      iopt = 1
      sgrp = 58
      CALL hdmest(iopt, msgfl, sclu, sgrp)
      mkfils = 1
      CALL interp(i1, mkfils, Files, emfg, Retcod)

      IF (Retcod == 0) THEN
         !         run data set interpreted without error - run it
         iopt = 1
         sgrp = 59
         CALL hdmest(iopt, msgfl, sclu, sgrp)
         itim = 20
         CALL sdelay(itim)
         CALL osuper(Files, Retcod)
         !         all done - end of job
         sgrp = 4
         CALL pmxtft(msgfl, messu, sclu, sgrp)
         itim = 40
         CALL sdelay(itim)
      END IF
   ELSE
      !       no run keyword found
      Retcod = 3
   END IF
   !     close all files but wdm
   CALL filclo

   !     get rid of status display window
   iopt = 10
   CALL hdmes3(iopt, "HSPF Done")
   iopt = 99
   CALL hdmes3(iopt, "HSPF Done")

END SUBROUTINE hspf


SUBROUTINE interp(Uclofg, Mkfils, Files, Emfg, Retcod)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv1_ecount, &
         exgtab => crinv1_exgtab, &
         file => crinv1_file, &
         grptab => crinv1_grptab, &
         ivllib => crinv1_ivllib, &
         mdtinx => crinv1_mdtinx, &
         nftabs => crinv1_nftabs, &
         ngrps => crinv1_ngrps, &
         nivls => crinv1_nivls, &
         nmdats => crinv1_nmdats, &
         nopns => crinv1_nopns, &
         nxgrps => crinv1_nxgrps, &
         opntab => crinv1_opntab, &
         outlev => crinv1_outlev, &
         resmfg => crinv1_resmfg, &
         tabinx => crinv1_tabinx, &
         wcount => crinv1_wcount
   USE hspf_crintp_parameters, ONLY: maxftb, &
         maxmdt, &
         maxopn
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXBLK = 30, MAXMLK = 1000

   !  + + + PURPOSE + + +
   !     Read and process a run data set in the user's control input

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uclofg
   INTEGER, INTENT(IN) :: Mkfils
   INTEGER, INTENT(IN), DIMENSION(15) :: Files
   INTEGER, INTENT(INOUT) :: Emfg
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCLOFG - uci may be closed flag - 0 - leave open
   !     MKFILS - flag to indicate if instruction files should be written,
   !                0-no,1-yes
   !     FILES  - array of file unit numbers
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     RETCOD - return code 0:interp ok
   !                          1:no execution desired
   !                          2:errors found
   !                         -1:user interrupt

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION INTERP1 + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(12), SAVE :: ndamon

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: blnk12
   CHARACTER(80) :: chstr, dumchr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: condfg, i, i0, i1, ihmfg, iopt, keynd, keyst, ktyp, lkwopr, messu, msgfl, nkwopr, &
         & nmltbs, runfg, runmin, runwid, sclu, sgrp, spout, stfil
   INTEGER, DIMENSION(5) :: edatim, sdatim
   CHARACTER(1), DIMENSION(8, MAXBLK) :: kwdopr
   INTEGER, DIMENSION(MAXMLK, 3) :: mslinx
   INTEGER, DIMENSION(10) :: sedat

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (sedat, sdatim), (sedat(6), edatim)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ndamon/31, 0, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31/

   !  + + + EXTERNALS + + +
   EXTERNAL clouci, dumper, getse, gstvfl, hdmes3, mdatbk, mslkbk, opnblk, osup, pmxtft, pspecl, &
         & pthblk, setpst, tabblk, timser, ucigen, zipi

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     WRITE(*,*) 'HSPF:INTERP:entry'
   Retcod = 0

   i0 = 0
   i1 = 1

   messu = Files(1)
   msgfl = Files(15)
   stfil = Files(9)

   sclu = 201

   !     put file unit numbers in common block
   DO i = 1, 15
      FIle(i) = Files(i)
   END DO

   !     interp message to output file
   sgrp = 5
   CALL pmxtft(msgfl, messu, sclu, sgrp)
   !     warning info
   i = 10
   CALL zipi(i, i0, WCount)

   !     error info
   ECount = 0

   CALL ucigen(msgfl, messu, Files(8), Mkfils, MAXOPN, MAXBLK, ECount, WCount, sedat, sdatim, &
         & edatim, runmin, OUtlev, REsmfg, runfg, Emfg, ihmfg, dumchr, NIvls, IVllib, EXgtab, &
         & GRptab, OPntab, NXgrps, NGrps, NOpns, lkwopr, nkwopr, kwdopr, spout)

   !       pest supplemental file
   IF (FIle(7) > 0) CALL setpst(messu, msgfl, FIle(7), OUtlev, ECount)

   !     ftables block
   ktyp = 4
   CALL getse(ktyp, i1, keyst, keynd)
   CALL tabblk(keyst, keynd, OUtlev, messu, msgfl, MAXFTB, ECount, TAbinx, NFtabs)

   !     mass-link block
   CALL mslkbk(OUtlev, messu, msgfl, MAXMLK, ECount, mslinx, nmltbs)

   !     month-data block
   ktyp = 14
   CALL getse(ktyp, i1, keyst, keynd)
   CALL mdatbk(keyst, keynd, OUtlev, messu, msgfl, MAXMDT, ECount, MDtinx, NMdats)

   !     pathnames block
   ktyp = 15
   CALL getse(ktyp, i1, keyst, keynd)
   CALL pthblk(keyst, keynd, OUtlev, messu, msgfl, ECount)

   !     process the operation-type blocks
   CALL opnblk(sdatim, edatim, ndamon, Emfg, sclu, lkwopr, nkwopr, kwdopr, runwid, Retcod)
   !     black out table name on screen
   blnk12 = "            "
   iopt = 3
   CALL hdmes3(iopt, blnk12)
   iopt = 4
   CALL hdmes3(iopt, blnk12)

   !     process any special action instructions
   ktyp = 9
   CALL getse(ktyp, i1, keyst, keynd)
   CALL pspecl(keyst, keynd, ndamon, sdatim, edatim, spout, stfil, runwid, condfg)
   !thj  added next 7 lines so special action variable names still in
   !thj  common block crintp when status file is read - moved from osuper

   !     status file read
   !      WRITE(99,*) 'HSPF:status file unit:',STFIL
   !        WRITE(99,*) 'HSPF:read status file'
   IF ((Mkfils == 1) .AND. (stfil/=0)) CALL gstvfl(messu, msgfl, stfil, sdatim)

   !     look for formats block
   ktyp = 6
   CALL getse(ktyp, i1, keyst, keynd)
   IF ((keyst/=0) .AND. (OUtlev > 2)) THEN
      !       formats block is present, processing message
      sgrp = 10
      CALL pmxtft(msgfl, messu, sclu, sgrp)
      !       dump formats block
      CALL dumper(keyst, keynd, messu)
      !       end processing message
      sgrp = 11
      CALL pmxtft(msgfl, messu, sclu, sgrp)
   END IF

   !     process blocks dealing with time series linkages -
   !     ext sources, network, and ext targets
   CALL timser(sdatim, edatim, MAXMLK, mslinx, nmltbs, runwid, ihmfg)

   !       write the operations supervisor instruction file
   IF (Mkfils == 1) CALL osup(sdatim, edatim, runmin, runwid)

   !     interp complete message
   sgrp = 12
   CALL pmxtft(msgfl, messu, sclu, sgrp)

   IF (runfg == 0) THEN
      !       user did not want to execute
      sgrp = 14
      CALL pmxtft(msgfl, messu, sclu, sgrp)
      Retcod = 1
   END IF

   IF (ECount > 0) THEN
      !       errors found in uci
      sgrp = 13
      CALL pmxtft(msgfl, messu, sclu, sgrp)
      Retcod = 2
   END IF

   !       free up space for keywords and uci recs
   IF (condfg == 0 .AND. Uclofg/=0) CALL clouci

END SUBROUTINE interp


SUBROUTINE opnblk(Sdatim, Edatim, Ndamon, Emfg, Sclu, Lkwopr, Nkwopr, Kwdopr, Runwid, Retcod)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         grptab => crinv2_grptab, &
         kyst => crinv2_kyst, &
         ltabts => crinv2_ltabts, &
         nopns => crinv2_nopns, &
         ntabts => crinv2_ntabts, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg, &
         tabdim => crinv2_tabdim, &
         tabknd => crinv2_tabknd, &
         tabkst => crinv2_tabkst
   USE hspf_crintp_parameters, ONLY: maxopn, &
         maxtbl, &
         maxttp
   USE hspf_interpreter_table_state, ONLY: &
         optyp, &
         tabnam, &
         tabnm1
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXOSV.INC'

   !  + + + PURPOSE + + +
   !     Process each <operation - type> block in the run data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Lkwopr
   INTEGER, INTENT(IN) :: Nkwopr
   CHARACTER(1), INTENT(IN), DIMENSION(Lkwopr, Nkwopr) :: Kwdopr
   INTEGER, INTENT(INOUT) :: Runwid
   INTEGER, INTENT(IN) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     NDAMON - no. of days in each month of calendar year
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     SCLU   - cluster containing general info
   !     LKWOPR - length of operation name keywords
   !     NKWOPR - number of operation name keywords
   !     KWDOPR - operation name keywords
   !     RUNWID - maximum run span width allowed - 0 if no restrictions
   !     RETCOD - return code -1 for user interupt

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: blnk12, optnam
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER, DIMENSION(1) :: clen
   INTEGER :: cnum, cont, grp, i, i0, i1, i12, i2, initfg, iopt, ix, j, k, kcnt, keynd, keyst, &
         & ktyp, lclu, ltabt, messu, msgfl, ndelt, ntabt, omcnt, omcode, osvkey, sgrp, start, &
         & tabbas, tkeynd, tkeyst
   CHARACTER(1), DIMENSION(12) :: optnm1
   INTEGER, DIMENSION(MAXTTP) :: tabxxx

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (optnam, optnm1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getknm, getse, hdmes2, hdmes3, hdmesn, keyuci, pbmprc, pcopy, pdispl, pduran, &
         & pgener, pimpln, pirgtf, pirstf, pmutsn, pmxtfc, pperln, ppirrg, ppltgn, prchre, &
         & preprt, wmsgtt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i12 = 12
   ix = 32767
   messu = FIle(1)
   msgfl = FIle(15)

   osvkey = 0

   !     initialize global reach irrigation flag
   CALL pirstf(i0)

   !     loop thru all operations by type
   omcnt = 0
   Loop_1_3: DO
      !       put blank operation number to screen
      blnk12 = "            "
      iopt = 3
      CALL hdmes3(iopt, blnk12)
      iopt = 4
      CALL hdmes3(iopt, blnk12)
      omcnt = omcnt + 1
      ktyp = 100
      CALL getse(ktyp, omcnt, keyst, keynd)

      IF (keyst == 0) THEN
         !         we are done
         optnam = " "
         iopt = 3
         CALL hdmes3(iopt, optnam)
      ELSE
         iopt = 2
         CALL hdmes2(iopt, ktyp, omcnt)
         !         block for what operation-type was supplied?
         CALL getknm(ktyp, omcnt, optnam)
         !         WRITE(*,*) 'HSPF:OPNBLK:proc',OPTNAM
         OPtyp = optnam(1:8)
         omcode = chkstr(Lkwopr, Nkwopr, optnm1, Kwdopr)
         !         get keyword info about tables
         lclu = omcode + 120
         ltabt = 3
         sgrp = 1
         initfg = 1
         ntabt = 1
         tabbas = omcode * 1000
         Loop_2_1: DO

            clen(1) = 80
            CALL wmsgtt(msgfl, lclu, sgrp, initfg, clen, chstr1, cont)
            READ(chstr, 99001) TAbdim(ntabt), TAbnam(ntabt)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(3X, i3, 2X, a12)
            tabxxx(ntabt) = tabbas + ntabt
            ntabt = ntabt + 1
            initfg = 0
            IF (cont/=1) THEN

               IF (OUtlev > 0) THEN
                  !           doing this type
                  cnum = 1
                  clen(1) = 8
                  sgrp = 41
                  CALL pmxtfc(msgfl, messu, Sclu, sgrp, cnum, clen, optnm1)
                  !             dump user's control input
                  IF (OUtlev > 5) CALL dumper(keyst, keynd, messu)
               END IF

               !         find and validate the keys to each table of information
               !         contained in this operation-type block
               CALL keyuci(ntabt, i12, i2, ktyp, omcnt, TAbnm1, TAbdim, tabxxx, ECount, kcnt)
               KYst(1) = 1
               IF (ntabt > 1) THEN
                  DO j = 2, ntabt
                     KYst(j) = KYst(j - 1) + TAbdim(j - 1)
                  END DO
               END IF

               CALL zipi(MAXTBL, i0, TAbkst)
               CALL zipi(MAXTBL, i0, TAbknd)

               !         loop thru all tables
               i = 0
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
         !           loop thru all occurances
         20 i = i + 1
         k = 0
         Loop_2_2: DO
            k = k + 1
            CALL getse(tabxxx(i), k, tkeyst, tkeynd)
            IF (tkeyst > 0) THEN
               !               save it
               j = KYst(i) + k - 1
               TAbkst(j) = tkeyst
               TAbknd(j) = tkeynd
            END IF
            IF (tkeyst <= 0) THEN
               IF (i < ntabt) GOTO 20

               LTabts = ltabt
               NTabts = ntabt

               !         find the first operation of this type, in opntab
               OPno = opnno(OPtyp, i0, ix, MAXOPN, OPntab, i1, NOpns)
               DO

                  !         whiledo opno> 0
                  IF (OPno/=0) THEN
                     !             process the input to an operation of this type
                     grp = OPntab(6, OPno)
                     ndelt = GRptab(3, grp)
                     OPtno = OPntab(3, OPno)
                     !             put operation number to screen
                     iopt = 3
                     CALL hdmesn(iopt, OPtno)

                     IF (omcode == 1) THEN
                        !               perlnd module
                        CALL pperln(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 2) THEN
                        !               implnd module
                        CALL pimpln(OUtlev, messu, msgfl, REsmfg, ndelt, Sdatim, Ndamon, OPno, &
                              & Emfg, MAXOPN, MAXOSV, osvkey, OPntab, ECount)

                     ELSE IF (omcode == 3) THEN
                        !               rchres module
                        CALL prchre(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 4) THEN
                        !               copy module
                        CALL pcopy(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 5) THEN
                        !               pltgen module
                        CALL ppltgn(ndelt, Sdatim, Edatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 6) THEN
                        !               disply module
                        CALL pdispl(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 7) THEN
                        !               duranl module
                        CALL pduran(ndelt, Sdatim, Edatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 8) THEN
                        !               gener module
                        CALL pgener(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 9) THEN
                        !               mutsin module
                        CALL pmutsn(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 10) THEN
                        !               bmprac module
                        CALL pbmprc(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     ELSE IF (omcode == 11) THEN
                        !               report module
                        CALL preprt(ndelt, Sdatim, Ndamon, Emfg, MAXOSV, osvkey)

                     END IF

                     !             find the next operation of this type
                     start = OPno + 1
                     OPno = opnno(OPtyp, i0, ix, MAXOPN, OPntab, start, NOpns)
                  END IF
                  IF (OPno <= 0 .OR. Retcod/=0) THEN
                     !         end whiledo

                     IF (OUtlev > 0) THEN
                        !           done this type
                        cnum = 1
                        clen(1) = 8
                        sgrp = 42
                        CALL pmxtfc(msgfl, messu, Sclu, sgrp, cnum, clen, optnm1)
                     END IF
                     EXIT Loop_2_2
                  END IF
               END DO
            END IF
         END DO Loop_2_2
      END IF
      IF (optnam == " " .OR. Retcod/=0) THEN
         !     set run width equal to global reach irrigation withdrawal flag
         CALL pirgtf(Runwid)
         !       reach irrigation withdrawals needed - initialize keys and addresses
         IF (Runwid == 1) CALL ppirrg(msgfl, NOpns, OPntab)
         EXIT Loop_1_3
      END IF
   END DO Loop_1_3

END SUBROUTINE opnblk
