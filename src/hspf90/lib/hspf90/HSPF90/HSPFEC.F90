SUBROUTINE timser(Sdatim, Edatim, Maxmlk, Mslinx, Nmltbs, Runwid, Ihmfg)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         exgtab => crinv3_exgtab, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         nxgrps => crinv3_nxgrps, &
         opno => crinv3_opno, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         reclt => crinv3_reclt, &
         tdds => crinv3_tdds, &
         tdfrec => crinv3_tdfrec, &
         tdsize => crinv3_tdsize, &
         totds => crinv3_totds
   USE hspf_crintp_parameters, ONLY: maxopn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the blocks which deal with time series

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Maxmlk
   INTEGER, INTENT(IN), DIMENSION(Maxmlk, 3) :: Mslinx
   INTEGER, INTENT(IN) :: Nmltbs
   INTEGER, INTENT(IN) :: Runwid
   INTEGER, INTENT(IN) :: Ihmfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     MAXMLK - ???
   !     MSLINX - ???
   !     NMLTBS - ???
   !     RUNWID - ???
   !     IHMFG  - IHM flag (normal-0,IHM control-1)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: drec
   INTEGER :: fmtknd, fmtkst, gpkey, grpnd, grpst, i0, i1, i2, i3, i4, i5, idum1, idum2, iopt, &
         ityp, j, messu, msgfl, mxky, netknd, netkst, opnd, opst, optno, pgpkey, schknd, &
         schkst, srcknd, srckst, tarknd, tarkst, tssfl, wkey, wknd, wknd1, wknd2, wkndes, &
         wkndnt, wkndx, wkst, wkst1, wkst2, wkstes, wkstnt, wkstx, xgrp
   INTEGER, DIMENSION(2) :: optypi
   INTEGER, DIMENSION(4) :: wdmsfl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL alloc, chain, chkdss, chktss, chkwdm, dumper, getse, gpfint, hdmes2, hritsi, netblk, &
         osvfpt, same, schblk, srcblk, tarblk, tinstr, wkdmp1, wkdmp2, workio

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   messu = FIle(1)
   tssfl = FIle(10)
   DO j = 1, 4
      wdmsfl(j) = FIle(10 + j)
   END DO
   msgfl = FIle(15)

   IF (OUtlev > 0) THEN
      !       processing message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("="), /, " PROCESSING BLOCKS CONTAINING TIME SERIES LINKAGES")
   END IF

   !     initialize keyworks, etc for timeseries
   CALL hritsi(msgfl)

   !       tssfl is being used in this run, look at tss descriptor
   IF (tssfl > 0) CALL chktss(tssfl, messu, msgfl, ECount, TDfrec, TDds, TOtds, REclt, TDsize)

   DO j = 1, 4
      !         wdmsfl is being used in this run, initialize wdms file
      IF (wdmsfl(j) > 0) CALL chkwdm(wdmsfl(j), messu, msgfl, ECount)
   END DO

   !     check open dss files
   CALL chkdss(messu, msgfl, ECount)

   !     initialize the tsget/tsput files
   CALL gpfint(REclt, FIle, gpkey)
   pgpkey = gpkey

   !     get keys to users ext sour block
   ityp = 5
   CALL getse(ityp, i1, srckst, srcknd)
   !       echo user's control input
   IF (srckst > 0 .AND. OUtlev > 3) CALL dumper(srckst, srcknd, messu)

   !     get keys to users formats block
   ityp = 6
   CALL getse(ityp, i1, fmtkst, fmtknd)
   !       echo user's control input
   IF (fmtkst > 0 .AND. OUtlev > 3) CALL dumper(fmtkst, fmtknd, messu)

   !     get keys to users schematic block
   ityp = 10
   CALL getse(ityp, i1, schkst, schknd)
   !       echo user's control input
   IF (schkst > 0 .AND. OUtlev > 3) CALL dumper(schkst, schknd, messu)

   !     get keys to users network block
   ityp = 7
   CALL getse(ityp, i1, netkst, netknd)
   !       echo user's control input
   IF (netkst > 0 .AND. OUtlev > 3) CALL dumper(netkst, netknd, messu)

   !     get keys to users external targets block
   ityp = 8
   CALL getse(ityp, i1, tarkst, tarknd)
   !       echo user's control input
   IF (tarkst > 0 .AND. OUtlev > 3) CALL dumper(tarkst, tarknd, messu)

   !     exgroup loop
   DO xgrp = 1, NXgrps
      !       find the starting and ending operations
      grpst = EXgtab(1, xgrp)
      opst = GRptab(1, grpst)
      grpnd = EXgtab(2, xgrp)
      opnd = GRptab(2, grpnd)

      !       call workio to initialize max key
      mxky = -1
      drec(1) = 0
      CALL workio(i0, i1, i1, drec, mxky)

      IF (OUtlev > 3) THEN
         !         processing xgrp message
         WRITE(messu, 99002) xgrp
         99002 FORMAT(/, " PROCESSING ENTRIES FOR EXGROUP NO.", i4)
      END IF

      !       initialize keys to entries which may be written to workfl
      wkey = 0
      DO OPno = opst, opnd
         DO j = 9, 20
            OPntab(j, OPno) = 0
         END DO
      END DO

      wkstes = 0
      wkndes = 0
      wkstnt = 0
      wkndnt = 0

      IF (srckst > 0) THEN
         !         ext sources block is present - process it
         iopt = 2
         ityp = 5
         CALL hdmes2(iopt, ityp, i1)
         CALL srcblk(opst, opnd, srckst, srcknd, Sdatim, Edatim, fmtkst, fmtknd, Ihmfg, wkey, &
               wkstes, wkndes)
      END IF

      IF (schkst > 0 .OR. netkst > 0) THEN
         !         schematic block or network block is present
         wkstx = wkey + 1

         IF (schkst > 0) THEN
            !           schematics block is present - process it
            iopt = 2
            ityp = 10
            CALL hdmes2(iopt, ityp, i1)
            CALL schblk(opst, opnd, schkst, schknd, Maxmlk, Mslinx, Nmltbs, wkey)
         END IF

         IF (netkst > 0) THEN
            !           network block is present - process it
            iopt = 2
            ityp = 7
            CALL hdmes2(iopt, ityp, i1)
            CALL netblk(opst, opnd, netkst, netknd, wkey)
         END IF

         !         the following chaining has been moved up to timser from netblk
         !         because this process needs to be performed for all entries
         !         originating from both schematic and network blocks
         IF (wkey >= wkstx) THEN
            !           network/schematic entries were written to workfl
            wkndx = wkey

            !           chain them in source opn sequence order and keep workfl
            !           keys in opntab
            i1 = 3
            i2 = 15
            i3 = 11
            i4 = 12
            CALL chain(opst, opnd, wkstx, wkndx, i1, i2, i3, i4, MAXOPN, OPntab, idum1, idum2)

            !           chain in target opn sequence order
            i1 = 29
            i2 = 41
            i3 = 13
            i4 = 14
            CALL chain(opst, opnd, wkstx, wkndx, i1, i2, i3, i4, MAXOPN, OPntab, wkstnt, wkndnt)

            !             dump records written to workfl
            IF (OUtlev > 5) CALL wkdmp1(wkstx, wkndx, messu)
         END IF
      END IF

      IF (tarkst > 0) THEN
         !         ext targets block is present - process it
         iopt = 2
         ityp = 8
         i1 = 1
         CALL hdmes2(iopt, ityp, i1)
         CALL tarblk(opst, opnd, tarkst, tarknd, Sdatim, Edatim, fmtkst, fmtknd, Ihmfg, wkey)
      END IF

      !       chain all occurrences of the same source/stkind/sttran
      !       combination, in ext sources block, considering entries in
      !       target opn sequence order
      wkst1 = wkstes
      wknd1 = wkndes

      wkst2 = 0
      wknd2 = 0

      i1 = 1
      i2 = 41
      i3 = 16
      i4 = 3
      i5 = 11
      CALL same(i1, i2, i3, i4, i5, wkst1, wknd1, wkst2, wknd2, messu, msgfl, ECount)

      !       chain all occurrences of the same source in the network
      !       block, considering entries in target opn sequence order
      wkst1 = wkstnt
      wknd1 = wkndnt

      wkst2 = 0
      wknd2 = 0

      i1 = 0
      i2 = 41
      i3 = 16
      i4 = 3
      i5 = 11
      CALL same(i1, i2, i3, i4, i5, wkst1, wknd1, wkst2, wknd2, messu, msgfl, ECount)

      DO OPno = opst, opnd
         !         chain all occurrences of the same source in ext targets
         !         and network blocks, considering entries in source opn'
         !         sequence order
         wkst1 = OPntab(15, OPno)
         wknd1 = OPntab(16, OPno)

         wkst2 = OPntab(11, OPno)
         wknd2 = OPntab(12, OPno)

         i1 = 0
         i2 = 15
         i3 = 17
         i4 = 3
         i5 = 11
         CALL same(i1, i2, i3, i4, i5, wkst1, wknd1, wkst2, wknd2, messu, msgfl, ECount)

         !         chain all occurrences of the same internal target in
         !         network and ext sources blocks, considering entries in
         !         target opn sequence order
         wkst1 = OPntab(13, OPno)
         wknd1 = OPntab(14, OPno)

         wkst2 = OPntab(9, OPno)
         wknd2 = OPntab(10, OPno)

         i1 = -1
         i2 = 41
         i3 = 42
         i4 = 29
         i5 = 37
         CALL same(i1, i2, i3, i4, i5, wkst1, wknd1, wkst2, wknd2, messu, msgfl, ECount)

      END DO

      IF (OUtlev > 5) THEN
         !         dump contents of workfl
         WRITE(messu, 99003)
         99003 FORMAT(/, " SITUATION AFTER OCCURRENCES OF IDENTICAL SOURCES ", &
               "AND TARGETS HAVE BEEN CHAINED:")
         i1 = 1
         CALL wkdmp1(i1, wkey, messu)
      END IF

      !       allocate rows in the inpad and generate primitive
      !       tsget/tsput instructions
      CALL alloc(pgpkey, grpst, grpnd, Runwid)

      IF (OUtlev > 5) THEN
         !         dump workfl
         WRITE(messu, 99004)
         99004 FORMAT(/, " SITUATION AFTER ALLOCATION OF INPAD ROWS:")
         i1 = 1
         CALL wkdmp1(i1, wkey, messu)
      END IF

      !       assign values to the flag pointers in each osv for this
      !       exgroup
      CALL osvfpt(grpst, grpnd)

      IF (OUtlev > 5) THEN
         !         dump primitive tsget and tsput instructions
         WRITE(messu, 99005)
         99005 FORMAT(/, " DUMPING PRIMITIVE TSGET/TSPUT INSTRUCTIONS")
         DO OPno = opst, opnd
            DO j = 1, 2
               optypi(j) = OPntab(j, OPno)
            END DO
            optno = OPntab(3, OPno)
            WRITE(messu, 99006) optypi, optno
            99006 FORMAT(/, " OPNTAB for ", 2A4, i4)

            !           opntab for this operation
            WRITE(messu, 99007) OPntab(7, OPno), OPntab(8, OPno), (OPntab(j, OPno), j = 17, 20)
            99007 FORMAT("  OSVF", i4, " L", i4, " TSGF", i4, " L", i4, " TSPF", i4, " L", i4)

            !           tsget instructions
            WRITE(messu, 99008)
            99008 FORMAT(/, " TSGET INSTRUCTIONS")
            wkst = OPntab(17, OPno)
            wknd = OPntab(18, OPno)
            !             dump instructions
            IF (wkst > 0) CALL wkdmp2(wkst, wknd, messu)

            !           tsput instructions
            WRITE(messu, 99009)
            99009 FORMAT(/, " TSPUT INSTRUCTIONS")
            wkst = OPntab(19, OPno)
            wknd = OPntab(20, OPno)
            !             dump instructions
            IF (wkst > 0) CALL wkdmp2(wkst, wknd, messu)
         END DO
      END IF

      !       generate final tsget/tsput instructions from primitive
      !       instructions
      CALL tinstr(Sdatim, Edatim, opst, opnd, gpkey)

      !       call workio to get max key
      i0 = 0
      i1 = 1
      mxky = 0
      drec(1) = 0
      CALL workio(i0, i1, i1, drec, mxky)

      IF (OUtlev > 3) THEN
         !         end processing xgrp message
         WRITE(messu, 99010) xgrp, mxky
         99010 FORMAT(/, " FINISHED PROCESSING ENTRIES FOR EXGROUP NO.", i4, &
               "                MAXIMUM WRKSPA RECORD = ", i5)
      END IF
   END DO

   IF (OUtlev > 0) THEN
      !       end processing timeseries message
      WRITE(messu, 99011)
      99011 FORMAT(/, " FINISHED PROCESSING BLOCKS CONTAINING TIME ", "SERIES LINKAGES", /, " ", &
            132("="))
   END IF

END SUBROUTINE timser


SUBROUTINE gttmrc(Tsbkcd, Keynd, Messu, Msgfl, Sclu, Bgrp, Key, Ecount, Svol, Svolno, Sgrpn, &
      Smemn, Smemsb, Ssyst, Sgapst, Mfactr, Tran, Tvol, Tvolno, Topfst, Toplst, Tgrpn, &
      Tmemn, Tmemsb, Tsyst, Agg, Amdst, Gtcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get an entry from time series blocks data structure.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tsbkcd
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Bgrp
   INTEGER, INTENT(INOUT) :: Key
   INTEGER, INTENT(INOUT) :: Ecount
   CHARACTER(6), INTENT(INOUT) :: Svol
   INTEGER, INTENT(OUT) :: Svolno
   CHARACTER(6), INTENT(OUT) :: Sgrpn
   CHARACTER(6), INTENT(OUT) :: Smemn
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Smemsb
   CHARACTER(4), INTENT(OUT) :: Ssyst
   CHARACTER(4), INTENT(OUT) :: Sgapst
   REAL, INTENT(INOUT) :: Mfactr
   CHARACTER(4), INTENT(OUT) :: Tran
   CHARACTER(6), INTENT(INOUT) :: Tvol
   INTEGER, INTENT(OUT) :: Tvolno
   INTEGER, INTENT(OUT) :: Topfst
   INTEGER, INTENT(OUT) :: Toplst
   CHARACTER(6), INTENT(OUT) :: Tgrpn
   CHARACTER(6), INTENT(OUT) :: Tmemn
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Tmemsb
   CHARACTER(4), INTENT(OUT) :: Tsyst
   CHARACTER(4), INTENT(OUT) :: Agg
   CHARACTER(4), INTENT(OUT) :: Amdst
   INTEGER, INTENT(OUT) :: Gtcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TSBKCD - time-series type code,
   !              1 - Ext Sources
   !              2 - Network
   !              3 - Ext Targets
   !              4 - Schematic
   !     KEYND  - UCI key of last line in time-series block
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of message file
   !     SCLU   -
   !     BGRP   -
   !     KEY    - UCI key of current line in time-series block
   !     ECOUNT -
   !     SVOL   - source volume
   !     SVOLNO - source volume number
   !     SGRPN  -
   !     SMEMN  -
   !     SMEMSB - ???
   !     SSYST  - ???
   !     SGAPST - ???
   !     MFACTR - ???
   !     TRAN   - ???
   !     TVOL   - ???
   !     TVOLNO - ???
   !     TOPFST - ???
   !     TOPLST - ???
   !     TGRPN  - ???
   !     TMEMN  - ???
   !     TMEMSB - ???
   !     TSYST  - ???
   !     AGG    - ???
   !     AMDST  - ???
   !     GTCOD  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cmfact
   CHARACTER(2), DIMENSION(2) :: csmsub, ctmsub
   INTEGER :: i0, i80, sgrp, tclu
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, omsg, omstc, rdmfac, tagval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i80 = 80

   tclu = 202

   CALL getuci(i0, Key, ucibf)

   IF (Key == Keynd) THEN
      !       at end of block
      Gtcod = -1
      !       not done yet
   ELSE IF (Tsbkcd == 1) THEN
      !         external sources
      READ(ucibf, 99001, ERR=50) Svol, Svolno, Smemn, csmsub(1), Ssyst, Sgapst, cmfact, Tran, &
            Tvol, Topfst, Toplst, Tgrpn, Tmemn, ctmsub

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a6, i4, 1X, a6, a2, 1X, 2A4, a10, a4, 1X, a6, 2(1X, i3), 2(1X, a6), 2A2)
      GOTO 100
      !           error - cannot read ext sources line
      50 CALL omstc(i80, ucibf1)
      sgrp = 21
      CALL omsg(Messu, Msgfl, tclu, sgrp, Ecount)
      100 CALL rdmfac(cmfact, Messu, Msgfl, tclu, Ecount, Mfactr)
      CALL tagval(csmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Smemsb(1))
      CALL tagval(ctmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(1))
      CALL tagval(ctmsub(2), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(2))
      IF (Svol(1:3) == "WDM") THEN
         !           do extra processing for wdm files
         !             quality flag defaults to 31
         IF (ucibf(18:19) == "  ") Smemsb(1) = 31
         Smemsb(2) = chrdig(Svol(4:4))
         IF ((Smemsb(2) < 1) .OR. (Smemsb(2) > 4)) THEN
            !             blank or invalid
            Smemsb(2) = 1
            Svol(4:4) = "1"
         END IF
      ELSE
         !           dummy second subscript for non-wdm
         Smemsb(2) = -999
      END IF
      Gtcod = 1
   ELSE IF (Tsbkcd == 2) THEN
      !         network
      READ(ucibf, 99002, ERR=150) Svol, Svolno, Sgrpn, Smemn, csmsub, cmfact, Tran, Tvol, Topfst, &
            Toplst, Tgrpn, Tmemn, ctmsub
      99002 FORMAT(a6, i4, 2(1X, a6), 2A2, a10, a4, 1X, a6, 2(1X, i3), 2(1X, a6), 2A2)
      GOTO 200
      !           error - cannot read network line
      150 CALL omstc(i80, ucibf1)
      sgrp = 22
      CALL omsg(Messu, Msgfl, tclu, sgrp, Ecount)
      200 CALL rdmfac(cmfact, Messu, Msgfl, tclu, Ecount, Mfactr)
      CALL tagval(csmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Smemsb(1))
      CALL tagval(csmsub(2), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Smemsb(2))
      CALL tagval(ctmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(1))
      CALL tagval(ctmsub(2), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(2))
      Gtcod = 2
   ELSE IF (Tsbkcd == 3) THEN
      !         external targets
      READ(ucibf, 99003, ERR=250) Svol, Svolno, Sgrpn, Smemn, csmsub, cmfact, Tran, Tvol, Tvolno, &
            Tmemn, ctmsub(1), Tsyst, Agg, Amdst
      99003 FORMAT(a6, i4, 2(1X, a6), 2A2, a10, a4, 1X, a6, i4, 1X, a6, a2, 3(1X, a4))
      GOTO 300
      !           error - cannot read ext targets line
      250 CALL omstc(i80, ucibf1)
      sgrp = 23
      CALL omsg(Messu, Msgfl, tclu, sgrp, Ecount)
      300 CALL rdmfac(cmfact, Messu, Msgfl, tclu, Ecount, Mfactr)
      CALL tagval(csmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Smemsb(1))
      CALL tagval(csmsub(2), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Smemsb(2))
      CALL tagval(ctmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(1))
      IF (Tvol(1:3) == "WDM") THEN
         !           do extra processing for wdm files
         Tmemsb(2) = chrdig(Tvol(4:4))
         IF ((Tmemsb(2) < 1) .OR. (Tmemsb(2) > 4)) THEN
            !             blank or invalid
            Tmemsb(2) = 1
            Tvol(4:4) = "1"
         END IF
      ELSE
         !           dummy second subscript for non-wdm
         Tmemsb(2) = -999
      END IF
      Gtcod = 3
   ELSE IF (Tsbkcd == 4) THEN
      !         schematic
      READ(ucibf, 99004, ERR=350) Svol, Svolno, cmfact, Tvol, Tvolno, Topfst, ctmsub
      99004 FORMAT(a6, i4, 18X, a10, 5X, a6, i4, 3X, i4, 11X, 2A2)
      GOTO 400
      !           error - cannot read ext sources line
      350 CALL omstc(i80, ucibf1)
      sgrp = 24
      CALL omsg(Messu, Msgfl, tclu, sgrp, Ecount)
      400 CALL rdmfac(cmfact, Messu, Msgfl, tclu, Ecount, Mfactr)
      CALL tagval(ctmsub(1), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(1))
      CALL tagval(ctmsub(2), i0, Messu, Msgfl, Sclu, Bgrp, Ecount, Tmemsb(2))
      Gtcod = 4
   END IF

END SUBROUTINE gttmrc


SUBROUTINE pschem(Msgfl, Messu, Maxopn, Opntab, Opst, Opnd, Svol, Svolno, Tvol, Tvolno, Area, &
      Maxmlk, Mslinx, Nmltbs, Mslktb, Maxcnx, Ecount, Sgpnam, Smmnam, Smmsub, Mfct, &
      Conv, Transf, Tgpnam, Tmmnam, Tmmsub, Numcon)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Expand an entry in the schematic block by using either default
   !     time series connections from the message file or
   !     user-defined connections from a mass link block

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   CHARACTER(6), INTENT(IN) :: Svol
   INTEGER, INTENT(IN) :: Svolno
   CHARACTER(6), INTENT(IN) :: Tvol
   INTEGER, INTENT(IN) :: Tvolno
   REAL, INTENT(IN) :: Area
   INTEGER, INTENT(IN) :: Maxmlk
   INTEGER, INTENT(IN), DIMENSION(Maxmlk, 3) :: Mslinx
   INTEGER, INTENT(IN) :: Nmltbs
   INTEGER, INTENT(IN) :: Mslktb
   INTEGER, INTENT(IN) :: Maxcnx
   INTEGER, INTENT(INOUT) :: Ecount
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Sgpnam
   CHARACTER(6), INTENT(INOUT), DIMENSION(Maxcnx) :: Smmnam
   INTEGER, INTENT(INOUT), DIMENSION(2, Maxcnx) :: Smmsub
   REAL, INTENT(OUT), DIMENSION(Maxcnx) :: Mfct
   REAL, INTENT(INOUT), DIMENSION(Maxcnx) :: Conv
   CHARACTER(4), INTENT(OUT), DIMENSION(Maxcnx) :: Transf
   CHARACTER(6), INTENT(OUT), DIMENSION(Maxcnx) :: Tgpnam
   CHARACTER(6), INTENT(INOUT), DIMENSION(Maxcnx) :: Tmmnam
   INTEGER, INTENT(INOUT), DIMENSION(2, Maxcnx) :: Tmmsub
   INTEGER, INTENT(INOUT) :: Numcon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MAXOPN - ???
   !     OPNTAB - ???
   !     OPST   - ???
   !     OPND   - ???
   !     SVOL   - ???
   !     SVOLNO - ???
   !     TVOL   - ???
   !     TVOLNO - ???
   !     AREA   - ???
   !     MAXMLK - ???
   !     MSLINX - ???
   !     NMLTBS - ???
   !     MSLKTB - ???
   !     MAXCNX - ???
   !     ECOUNT - count(s) of specific errors
   !     SGPNAM - ???
   !     SMMNAM - ???
   !     SMMSUB - ???
   !     MFCT   - ???
   !     CONV   - ???
   !     TRANSF - ???
   !     TGPNAM - ???
   !     TMMNAM - ???
   !     TMMSUB - ???
   !     NUMCON - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     REAL         CONV

   INTEGER :: bgrp, cnnxn, err, i, i0, i6, key, keynd, mslkfg, sclu, sgrp, snum, sopcod, sttyp, &
         tnum, topcod, wcount
   CHARACTER(10) :: cconv
   CHARACTER(6) :: chstr, tsvol, ttvol
   CHARACTER(1), DIMENSION(6) :: chstr1
   CHARACTER(2), DIMENSION(2) :: csmsub, ctmsub
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, hrimsi, omsg, omstc, omsti, rdmfac, tagval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 202
   bgrp = 10
   i0 = 0
   i6 = 6
   mslkfg = 0
   IF (Nmltbs > 0) THEN
      DO i = 1, Nmltbs
         IF (Mslinx(i, 1) == Mslktb) mslkfg = i
      END DO
   END IF

   Numcon = 0
   IF (mslkfg >= 1) THEN
      !       schematic entry refers to table in mass-link block, process it
      key = Mslinx(mslkfg, 2)
      keynd = Mslinx(mslkfg, 3)
      !       read entries in table and process
      cnnxn = 0
      Loop_1_1: DO
         CALL getuci(i0, key, ucibf)
         IF (key/=keynd) THEN
            !           process entry
            cnnxn = cnnxn + 1
            READ(ucibf, 99001, ERR=10) Sgpnam(cnnxn), Smmnam(cnnxn), (csmsub(i), i = 1, 2), cconv, &
                  Tgpnam(cnnxn), Tmmnam(cnnxn), (ctmsub(i), i = 1, 2)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(11X, a6, 1X, a6, 2A2, a10, 20X, a6, 1X, a6, 2A2)
            GOTO 20
            !             error - cannot read mass-link line
            10 CALL omsti(Mslktb)
            i = 80
            CALL omstc(i, ucibf1)
            sgrp = 25
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            !             check to see if implict mass-link
            20 IF (Smmnam(cnnxn) == "      " .AND. Tmmnam(cnnxn) == "      ") THEN
               !               implicit mass-link, make sure source and target vols are the same
               READ(ucibf, 99002, ERR=30) tsvol, ttvol
               99002 FORMAT(a6, 37X, a6, 26X)
               IF (tsvol/=ttvol) THEN
                  !                 report warning -- this can produce unintended results
                  CALL omsti(Mslktb)
                  sgrp = 26
                  CALL omsg(Messu, Msgfl, sclu, sgrp, wcount)
               END IF
            END IF
            30 CALL tagval(csmsub(1), i0, Messu, Msgfl, sclu, bgrp, Ecount, Smmsub(1, cnnxn))
            CALL tagval(csmsub(2), i0, Messu, Msgfl, sclu, bgrp, Ecount, Smmsub(2, cnnxn))
            CALL tagval(ctmsub(1), i0, Messu, Msgfl, sclu, bgrp, Ecount, Tmmsub(1, cnnxn))
            CALL tagval(ctmsub(2), i0, Messu, Msgfl, sclu, bgrp, Ecount, Tmmsub(2, cnnxn))

            CALL rdmfac(cconv, Messu, Msgfl, sclu, Ecount, Conv(cnnxn))
            Mfct(cnnxn) = Area * Conv(cnnxn)
            Transf(cnnxn) = "    "
            Numcon = cnnxn
         END IF
         IF (key == keynd) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !       no mass-link block present or current schematic entry
      !       does not refer to any tables in the block, so will use
      !       default table in message file if source-target relation is ok
      sopcod = 0
      topcod = 0
      snum = opnno(Svol, Svolno, Svolno, Maxopn, Opntab, Opst, Opnd)
      tnum = opnno(Tvol, Tvolno, Tvolno, Maxopn, Opntab, Opst, Opnd)
      IF (snum > 0 .AND. tnum > 0) THEN
         sopcod = Opntab(4, snum)
         topcod = Opntab(4, tnum)
      END IF

      err = 0
      IF (sopcod == 1 .AND. topcod == 3) THEN
         !         perlnd to rchres
         sttyp = 1
      ELSE IF (sopcod == 2 .AND. topcod == 3) THEN
         !         implnd to rchres
         sttyp = 2
      ELSE
         !         invalid entry
         err = 1
      END IF

      IF (err == 0) THEN
         !         generate default connections implied by this schematic entry
         !         from message file
         CALL hrimsi(Msgfl, Area, sttyp, Maxcnx, Sgpnam, Smmnam, Smmsub, Transf, Numcon, Mfct, &
               Conv, Tgpnam, Tmmnam, Tmmsub)
      ELSE
         !         error - invalid entry in schematic block
         chstr = Svol
         CALL omstc(i6, chstr1)
         CALL omsti(Svolno)
         chstr = Tvol
         CALL omstc(i6, chstr1)
         CALL omsti(Tvolno)
         sgrp = 1
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)

         Numcon = 0
      END IF
   END IF

END SUBROUTINE pschem


SUBROUTINE extts(Memn, Memsb, Syst, Amdst, Gapst, Sdatim, Edatim, Vol, Volno, Ukeyst, Ukeynd, &
      Trflag, Mxtstb, Ihmfg, Num, Delt, Unt, Grpn, Nts, Amdcd, Frc, Gapcd, Tabl, Tablr)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         outlev => crinv3_outlev
   USE hspf_crintp_parameters, ONLY: maxttb
   USE hspf_run_interpreter_character_state, ONLY: extkw1, &
         gapkw1, &
         syskw1, &
         amdkw1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     check and expand a reference to a group of time series or a
   !     single time series to be obtained from an external source/target
   !     trflag=1 if external target is being processed

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(IN), DIMENSION(2) :: Memsb
   CHARACTER(4), INTENT(INOUT) :: Syst
   CHARACTER(4), INTENT(INOUT) :: Amdst
   CHARACTER(4), INTENT(INOUT) :: Gapst
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim
   CHARACTER(6), INTENT(IN) :: Vol
   INTEGER, INTENT(INOUT) :: Volno
   INTEGER, INTENT(IN) :: Ukeyst
   INTEGER, INTENT(IN) :: Ukeynd
   INTEGER, INTENT(INOUT) :: Trflag
   INTEGER, INTENT(IN) :: Mxtstb
   INTEGER, INTENT(IN) :: Ihmfg
   INTEGER, INTENT(INOUT) :: Num
   INTEGER, INTENT(INOUT) :: Delt
   INTEGER, INTENT(INOUT) :: Unt
   CHARACTER(6), INTENT(OUT) :: Grpn
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(INOUT) :: Amdcd
   INTEGER, INTENT(OUT) :: Frc
   INTEGER, INTENT(INOUT) :: Gapcd
   INTEGER, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tabl
   REAL, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MEMN   - ???
   !     MEMSB  - ???
   !     SYST   - ???
   !     AMDST  - ???
   !     GAPST  - ???
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     VOL    - volume name - SEQ,TSS,WDMn,DSS
   !     VOLNO  - volume number
   !     UKEYST - ???
   !     UKEYND - ???
   !     TRFLAG - ???
   !     MXTSTB - ???
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     NUM    - ???
   !     DELT   - simulation time interval in minutes
   !     UNT    - ???
   !     GRPN   - ???
   !     NTS    - ???
   !     AMDCD  - ???
   !     FRC    - ???
   !     GAPCD  - ???
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i4, messu, msgfl, n, sclu, sgrp, tssfl
   INTEGER, DIMENSION(4) :: wdmsfl

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dssds, omsg, omsti, seqds, tssds, wdmds

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4

   messu = FIle(1)
   tssfl = FIle(10)
   DO n = 1, 4
      wdmsfl(n) = FIle(10 + n)
   END DO
   msgfl = FIle(15)
   sclu = 202

   IF (OUtlev > 5) THEN
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" BEGIN CHECKING/EXPANDING TIME SERIES REFERENCE")
   END IF

   Grpn = "      "

   !     set access mode, frc and gap code to zero to represent null
   !     values. tssds, seqds, wdmds, and dssds do not always set
   !     meaningful values
   Amdcd = 0
   Gapcd = 0
   Frc = 0

   !     search for source/target volume name
   chstr(1:3) = Vol(1:3)
   chstr1(4) = " "
   n = chkstr(i4, i4, chstr1, EXtkw1)

   IF (n == 1) THEN
      !       tss
      IF (tssfl/=0) THEN
         !         tssfl available - process entries normally
         CALL tssds(msgfl, messu, tssfl, Memn, Memsb(1), Amdst, Sdatim, Edatim, Volno, Trflag, &
               Mxtstb, Num, Delt, Unt, Nts, Amdcd, Frc, Tabl, Tablr)
      ELSE
         !         error - tss file not available, but active reference to tss
         !         dataset encountered in user control input
         sgrp = 2
         CALL omsti(Volno)
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (n == 2) THEN
      !       seq
      IF (Trflag == 0) THEN
         !         sequential input - process it
         CALL seqds(msgfl, messu, Memn, Memsb(1), Syst, Gapst, Volno, Ukeyst, Ukeynd, Mxtstb, Num, &
               Delt, Unt, Nts, Gapcd, Tabl, Tablr)
      ELSE
         !         sequential output not allowed
         sgrp = 5
         CALL omsti(Volno)
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (n == 3) THEN
      !       wdm
      IF (wdmsfl(Memsb(2))/=0) THEN
         !         wdmsfl is available - process entries
         CALL wdmds(msgfl, messu, wdmsfl(Memsb(2)), Volno, Memn, Memsb, Gapst, GApkw1, Syst, &
               SYskw1, AMdkw1, Amdst, Sdatim, Edatim, Trflag, OUtlev, Mxtstb, Ihmfg, ECount, &
               Num, Delt, Unt, Nts, Gapcd, Amdcd, Tabl, Tablr)
      ELSE
         !         wdmsfl not available, but active references to wdms
         !         datsets encountered in user control input
         sgrp = 4
         CALL omsti(Volno)
         CALL omsti(Memsb(2))
         CALL omsg(messu, msgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (n == 4) THEN
      !       dss
      CALL dssds(msgfl, messu, Volno, Gapst, GApkw1, Syst, SYskw1, AMdkw1, Amdst, Sdatim, Edatim, &
            Trflag, OUtlev, MAXTTB, ECount, Num, Delt, Unt, Nts, Gapcd, Amdcd, Tabl, Tablr)
   ELSE
      !       unknown keyword
      sgrp = 3
      CALL omsti(Volno)
      CALL omsg(messu, msgfl, sclu, sgrp, ECount)
   END IF

   IF (OUtlev > 5) THEN
      WRITE(messu, 99002)
      99002 FORMAT(" END CHECKING/EXPANDING TIME SERIES REFERENCE")
   END IF

END SUBROUTINE extts


SUBROUTINE rdmfac(Cmfact, Messu, Msgfl, Sclu, Ecount, Mfactr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Look at a supplied character value.  If it is blank, return
   !     default, else return supplied real value.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(10), INTENT(IN) :: Cmfact
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT) :: Ecount
   REAL, INTENT(INOUT) :: Mfactr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CMFACT - input multiplication factor as a character string
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of hspf message file
   !     SCLU   -
   !     ECOUNT -
   !     MFACTR - time series multiplication factor

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i10

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(10) :: chstr1
   REAL, DIMENSION(1) :: lmfactr
   INTEGER :: sgrp, valset

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i10/0, 1, 10/

   !  + + + EXTERNALS + + +
   EXTERNAL getvec, omsg, omstc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   chstr = Cmfact

   IF (lenstr(i10, chstr1) <= 0) THEN
      !       default multiplication factor
      Mfactr = 1.0
      valset = 1
   ELSE IF (index(chstr, "~") > 0) THEN
      !       process pest supplemental value
      lmfactr(1) = Mfactr
      CALL getvec(Messu, Msgfl, i1, i0, i1, chstr, lmfactr, Ecount, valset)
      Mfactr = lmfactr(1)
   ELSE
      !       no supplemental value
      valset = 0
   END IF

   IF (valset == 0) THEN
      !       read uci value
      READ(Cmfact, 99001, ERR=50) Mfactr

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(f10.0)
      RETURN
      !         error - read error in mult factor
      50 CALL omstc(i10, chstr1)
      sgrp = 6
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      Mfactr = 1.0
   END IF

END SUBROUTINE rdmfac
