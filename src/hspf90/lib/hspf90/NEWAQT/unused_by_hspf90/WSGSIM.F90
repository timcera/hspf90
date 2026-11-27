!

SUBROUTINE wsgsim(Messfl, Wdmsfl, Mxsen, Ucipth, Sctrid, Uedfg, Sactiv, Unsave, Jstsav, Tmpnam, &
      & Emfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Mxsen
   CHARACTER(64), INTENT(IN) :: Ucipth
   INTEGER, INTENT(IN) :: Sctrid
   INTEGER, INTENT(IN) :: Uedfg
   INTEGER, INTENT(IN) :: Sactiv
   INTEGER, INTENT(OUT) :: Unsave
   INTEGER, INTENT(OUT) :: Jstsav
   CHARACTER(8), INTENT(IN) :: Tmpnam
   INTEGER, INTENT(OUT) :: Emfg
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cgname, string
   INTEGER, DIMENSION(15), SAVE :: files
   INTEGER :: found, i, i0, i1, i3, i4, i64, i8, idum, ilen, ipos, j, k, nsen, nucis, resp, sclu, &
         & sgrp, stline, tmpsen
   CHARACTER(8), DIMENSION(1) :: pthnam
   CHARACTER(1), DIMENSION(8 * MXTS) :: strin1
   INTEGER, DIMENSION(MXTS) :: uciext
   CHARACTER(8), DIMENSION(MXTS) :: usennm
   EXTERNAL carvar, cvarar, ggtgla, ggtglv, gstglv, prntxt, qresp, scompu, ssacti, sscopy, ssdele, &
         & ssmodi, sssave, stspec, ucimod, zquiet
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     manage scenarios and perform simulation in scenario generators

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     WDMSFL - wdm data file unit number
   !     MXSEN  - maximum number of scenarios
   !     UCIPTH - path to uci files for this basin
   !     UEDFG  - user allowed to edit UCI file flag
   !     UNSAVE - flag indicating some basin data may be unsaved
   !     JSTSAV - flag indicating if active scenario has been saved
   !     TMPNAM - name of new scenario not yet saved
   !     EMFG   - english/metric units flag (1-eng,2-metric)
   !     SACTIV - active scenario number
   !     SCTRID - scenario translator id

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + SAVE VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i8 = 8
   i64 = 64
   sclu = 56

   !     look through scenarios making sure corresponding uci files exist
   string = "?SCENARI"
   CALL cvarar(i8, string, i8, strin1)
   CALL ggtglv(i8, i0, strin1, ilen)

   cgname = "SCENARIO"
   nsen = ilen / i8
   nucis = 0
   DO i = 1, nsen
      CALL ggtgla(cgname, i, uciext(i))
      IF (uciext(i) == 1) THEN
         !         uci file exists for this, add to buffer
         nucis = nucis + 1
         ipos = (8 * (i - 1)) + 1
         CALL carvar(i8, strin1(ipos), i8, string)
         usennm(nucis) = string
      END IF
   END DO

   !       scenario options loop
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         delete scenario
      IF (nucis > 1) THEN
         !           at least two scenarios exist, go ahead
         stline = 2
         CALL ssdele(Messfl, sclu, Mxsen, MXTS, stline, nucis, Sactiv, Unsave, usennm)
      ELSE
         !           only one scenario exists, tell user
         sgrp = 30
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (3)

      !         modify current scenario
      IF (Sactiv <= 0) THEN
         !           nothing to modify
         sgrp = 36
         CALL prntxt(Messfl, sclu, sgrp)
         !           something to modify
      ELSE IF (Sctrid == 1) THEN
         !             urban scenario translator desired
         IF (Sactiv <= nsen) THEN
            !               regular case with established scenario
            CALL ssmodi(Messfl, usennm(Sactiv))
         ELSE IF (Sactiv > nsen) THEN
            !               case with new scenario
            CALL ssmodi(Messfl, Tmpnam)
         END IF
         Unsave = 1
         Jstsav = 0
      ELSE IF (Sctrid == 2) THEN
         !             special actions scenario translator desired
         IF (Sactiv <= nsen) THEN
            !               regular case with established scenario
            CALL stspec(Messfl, usennm(Sactiv))
         ELSE IF (Sactiv > nsen) THEN
            !               case with new scenario
            CALL stspec(Messfl, Tmpnam)
         END IF
         Unsave = 1
         Jstsav = 0
      ELSE
         !             give not available, use edit message
         sgrp = 35
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (4)

      !         edit uci file
      IF (Sactiv <= 0) THEN
         !           nothing to edit
         sgrp = 50
         CALL prntxt(Messfl, sclu, sgrp)
         !           something to edit
      ELSE IF (Uedfg == 1) THEN
         !             user allowed to edit
         pthnam(1) = "ScE"
         idum = 0
         Emfg = 1
         CALL ucimod(Messfl, Messfl, pthnam(1), idum, Emfg)
         Unsave = 1
         Jstsav = 0
      ELSE
         !             user should use translator option
         sgrp = 51
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (5)

      !         create new scenario from current scenario
      IF (Sactiv > 0) THEN
         !           something to copy
         stline = 2
         CALL sscopy(Messfl, sclu, Mxsen, MXTS, stline, Sactiv, Unsave, Jstsav, nsen, nucis, &
               & usennm, Tmpnam)
      ELSE
         !           nothing to copy
         sgrp = 60
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (6)

      !         save current scenario, write uci file
      IF (Sactiv > 0) THEN
         !           scenario to save
         CALL sssave(Messfl, sclu, Ucipth, Sactiv, Tmpnam, MXTS, Jstsav, nucis, usennm)
      ELSE
         !           no uci file in memory to output
         sgrp = 70
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (7)

      !         simulate
      IF (Sactiv <= 0) THEN
         !           tell user no scenario specified yet
         sgrp = 40
         CALL prntxt(Messfl, sclu, sgrp)
         !           a scenario is available
      ELSE IF (Unsave == 0 .OR. Jstsav == 1) THEN
         !             it is not unsaved, ok to simulate
         pthnam(1) = "Sc"
         CALL scompu(Messfl, Wdmsfl, files, pthnam)
      ELSE
         !             tell user need to save first
         sgrp = 39
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (8)

      !         done, return to main menu
      CALL zquiet
      GOTO 200
   END SELECT

   !         activate existing scenario
   IF (nucis > 0) THEN
      !           at least one scenario exists, go ahead
      stline = 2
      CALL ssacti(Messfl, sclu, Mxsen, Wdmsfl, Ucipth, stline, nucis, usennm, Sactiv, Jstsav, &
            & files)
   ELSE
      !           no scenarios exist, tell user somethings wrong
      sgrp = 14
      CALL prntxt(Messfl, sclu, sgrp)
   END IF

   200 IF (resp <= 7) GOTO 100

   !     are there any scenario names in global that should not be?
   DO i = 1, nsen
      IF (uciext(i) == 1) THEN
         !         check to see if in local
         ipos = (8 * (i - 1)) + 1
         CALL carvar(i8, strin1(ipos), i8, string)
         found = 0
         DO j = 1, nucis
            IF (usennm(j) == string) found = 1
         END DO
         !           this scenario should be taken out of global
         IF (found == 0) uciext(i) = -1
      END IF
   END DO
   !     clear out any scenarios marked for deletion
   tmpsen = nsen
   DO i = 1, tmpsen
      IF (uciext(i) == -1) THEN
         !         delete this one
         DO j = i, nsen - 1
            !           move all scenario names in array down
            DO k = 1, 8
               !             eight characters per name
               ipos = ((j - 1) * 8) + k
               strin1(ipos) = strin1(ipos + 8)
            END DO
            uciext(j) = uciext(j + 1)
         END DO
         uciext(nsen) = 0
         nsen = nsen - 1
      END IF
   END DO
   !     are there any scenario names local that are not in global?
   DO i = 1, nucis
      found = 0
      DO j = 1, nsen
         ipos = (8 * (j - 1)) + 1
         CALL carvar(i8, strin1(ipos), i8, string)
         IF (usennm(i) == string) found = 1
      END DO
      IF (found == 0) THEN
         !         need to add to global list
         ipos = (8 * nsen) + 1
         CALL cvarar(i8, usennm(i), i8, strin1(ipos))
         nsen = nsen + 1
         uciext(nsen) = 1
      END IF
   END DO

   !     put back global scenario names
   string = "SCENARIO"
   ilen = i8 * nsen
   CALL gstglv(string, i8, ilen, strin1, nsen, uciext)

END SUBROUTINE wsgsim


SUBROUTINE ssacti(Messfl, Sclu, Mxsen, Wdmsfl, Ucipth, Stline, Nsen, Sennam, Sactiv, Jstsav, &
      & Files)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   CHARACTER(64) :: Ucipth
   INTEGER :: Stline
   INTEGER :: Nsen
   CHARACTER(8), DIMENSION(Mxsen) :: Sennam
   INTEGER :: Sactiv
   INTEGER :: Jstsav
   INTEGER, DIMENSION(15) :: Files
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: emfg, i, i0, i1, i4, i64, i8, idum, iret, isen, loses, resp, sgrp
   CHARACTER(8), DIMENSION(1) :: pthnam
   CHARACTER(1), DIMENSION(8, 20) :: senops
   EXTERNAL cvarar, qresp, qrspin, ssread, zgtret, zipc, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     activate existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     MXSEN  - maximum number of scenarios
   !     UCIPTH - path to uci files
   !     NSEN   - number of scenarios
   !     SENNAM - scenario name
   !     SACTIV - active scenario number
   !     JSTSAV - flag indicating if active scenario has been saved
   !     WDMSFL - wdm file unit number
   !     FILES  - array of file unit numbers
   !     STLINE - line of status window where scenario name is to be shown

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i8 = 8
   i64 = 64
   idum = 0
   pthnam(1) = "Sc"

   loses = 1
   IF (Sactiv > 0 .AND. Jstsav == 0) THEN
      !       already data in memory and it hasnt just been saved
      loses = 0
      sgrp = 11
      iret = 2
      CALL qresp(Messfl, Sclu, sgrp, iret)
      !         user is willing to lose unsaved data
      IF (iret == 1) loses = 1
   END IF

   IF (loses == 1) THEN
      !       okay to continue, build menu
      !       clear scen option buffer
      i = Mxsen * 8
      blnk = " "
      CALL zipc(i, blnk, senops)

      !       build scenario option character strings
      DO i = 1, Nsen
         CALL cvarar(i8, Sennam(i), i8, senops(1, i))
      END DO
      i = 8
      CALL qrspin(Nsen, i, senops)

      !       allow previous
      i = 4
      CALL zstcma(i, i1)

      sgrp = 10
      CALL qresp(Messfl, Sclu, sgrp, resp)
      CALL zgtret(iret)

      !       turn previous off
      i = 4
      CALL zstcma(i, i0)

      IF (iret == 1 .AND. resp/=Sactiv) THEN
         !         user wants to continue, read current scenario
         isen = resp
         CALL ssread(Messfl, Sclu, Wdmsfl, Ucipth, Stline, pthnam, isen, Sennam(isen), Sactiv, &
               & Jstsav, emfg, Files)
      END IF
   END IF

END SUBROUTINE ssacti


SUBROUTINE ssdele(Messfl, Sclu, Mxsen, Mxts, Stline, Nucis, Sactiv, Unsave, Usennm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxts
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER :: Stline
   INTEGER, INTENT(INOUT) :: Nucis
   INTEGER, INTENT(IN) :: Sactiv
   INTEGER, INTENT(OUT) :: Unsave
   CHARACTER(8), INTENT(INOUT), DIMENSION(Mxts) :: Usennm
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(3) :: clen
   INTEGER :: cnum, delnum, i, i0, i1, i8, iret, prevfg, sgrp
   CHARACTER(1), DIMENSION(75) :: ctxt
   CHARACTER(1), DIMENSION(8, 20) :: senops
   CHARACTER(78) :: stbuff
   INTEGER :: sactiv_local
   EXTERNAL cvarar, delscn, q1edit, q1init, qresp, qrspin, qsetct, zgtret, zipc, zstadd, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     MXSEN  - maximum number of scenarios
   !     SACTIV - active scenario number
   !     UNSAVE - flag indicating some basin data may be unsaved
   !     MXTS   - max number of time series
   !     USENNM - array of scenario names
   !     NUCIS  - number of uci files available
   !     STLINE - line of status window where scenario name is to be shown

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i8 = 8

   !     clear scen option buffer
   i = Mxsen * 8
   blnk = " "
   CALL zipc(i, blnk, senops)
   !     build scenario option character strings
   DO i = 1, Nucis
      CALL cvarar(i8, Usennm(i), i8, senops(1, i))
   END DO
   Loop_1_1: DO
      prevfg = 0
      i = 8
      CALL qrspin(Nucis, i, senops)
      !       allow previous
      i = 4
      CALL zstcma(i, i1)
      sgrp = 31
      CALL qresp(Messfl, Sclu, sgrp, delnum)
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !         make sure user wants to delete this scenario
         sgrp = 32
         CALL q1init(Messfl, Sclu, sgrp)
         cnum = 1
         clen(1) = 8
         CALL cvarar(i8, Usennm(delnum), i8, ctxt)
         CALL qsetct(cnum, clen, i8, ctxt)
         CALL q1edit(iret)
         IF (iret/=2) THEN
            !           user wants to continue
            !           batch routine to delete scenario
            CALL delscn(Messfl, Usennm(delnum))

            IF (delnum < Nucis) THEN
               !             not last scenario deleted, need to pack
               DO i = delnum, Nucis - 1
                  Usennm(i) = Usennm(i + 1)
               END DO
            END IF
            Nucis = Nucis - 1
            Unsave = 1
            IF (delnum == sactiv_local) THEN
               !             just deleted our active scenario, no longer active
               sactiv_local = 0
               stbuff = " "
               CALL zstadd(Stline, stbuff)
            ELSE IF (delnum < sactiv_local) THEN
               !             just deleted a scenario, decrement sactiv
               sactiv_local = sactiv_local - 1
            END IF
         ELSE
            !           user mistake, wants back to delete screen
            prevfg = 1
         END IF
      END IF
      IF (prevfg/=1) THEN
         !     turn previous off
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE ssdele


SUBROUTINE sscopy(Messfl, Sclu, Mxsen, Mxts, Stline, Sactiv, Unsave, Jstsav, Nsen, Nucis, Usennm, &
      & Tmpnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxts
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER :: Stline
   INTEGER, INTENT(IN) :: Sactiv
   INTEGER, INTENT(OUT) :: Unsave
   INTEGER, INTENT(OUT) :: Jstsav
   INTEGER, INTENT(IN) :: Nsen
   INTEGER, INTENT(IN) :: Nucis
   CHARACTER(8), DIMENSION(Mxts) :: Usennm
   CHARACTER(8) :: Tmpnam
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(8) :: ccon, cloc
   INTEGER, DIMENSION(2) :: clen
   INTEGER :: cnum, dsnid, found, i, i0, i1, i3, i4, i8, ilen, iret, istdsn, j, prevfg, sgrp, tlen
   CHARACTER(1), DIMENSION(16) :: ctxt
   INTEGER, DIMENSION(1) :: ival
   CHARACTER(78) :: stbuff
   CHARACTER(1), DIMENSION(8) :: tmpnm1
   CHARACTER(4) :: wdid
   INTEGER :: sactiv_local
   EXTERNAL carvar, copscn, cvarar, prntxt, q1edit, q1init, qgetct, qgeti, qsetct, qseti, qupcas, &
         & tsdsm, tsespc, wid2ua, wua2id, zipc, zstadd, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     copy an existing scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     MXSEN  - maximum number of scenarios
   !     SACTIV - active scenario number
   !     UNSAVE - flag indicating some basin data may be unsaved
   !     NSEN   - number of scenarios
   !     NUCIS  - number of available uci files
   !     JSTSAV - just saved scenario flag
   !     MXTS   - max number of time series
   !     USENNM - array of scenario names
   !     TMPNAM - name of newly created scenario
   !     STLINE - line of status window where scenario name is to be shown

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i8 = 8

   IF (Nsen < Mxsen) THEN
      !       room to add another scenario, okay to continue
      !       get new scenario name
      tlen = 16
      blnk = " "
      CALL zipc(tlen, blnk, ctxt)
      Loop_1_1: DO
         prevfg = 0
         !         allow previous
         i = 4
         CALL zstcma(i, i1)
         sgrp = 61
         CALL q1init(Messfl, Sclu, sgrp)
         !         set character field for scenario copied from
         cnum = 2
         clen(1) = 8
         clen(2) = 8
         IF (sactiv_local <= Nucis) THEN
            !           regular case
            CALL cvarar(i8, Usennm(sactiv_local), i8, ctxt)
         ELSE IF (sactiv_local > Nucis) THEN
            !           copying from temp scenario
            CALL cvarar(i8, Tmpnam, i8, ctxt)
         END IF
         CALL qsetct(cnum, clen, tlen, ctxt)
         CALL q1edit(iret)
         !         turn previous off
         i = 4
         CALL zstcma(i, i0)
         IF (iret/=2) THEN
            !           user wants to continue
            CALL qgetct(cnum, clen, tlen, ctxt)
            !           get name of new scenario
            CALL qupcas(i8, ctxt(9))
            CALL carvar(i8, ctxt(9), i8, Tmpnam)
            found = 0
            DO i = 1, Nucis
               !             look for this scenario name in local array
               !               problem, name already used
               IF (Usennm(i) == Tmpnam) found = 1
            END DO
            IF (found == 0) THEN
               !             okay name
               Unsave = 1
               Jstsav = 0
               !             show name of scenario in status window
               IF (Stline == 2) THEN
                  !               set up status for genscn
                  stbuff = "     Scenario: "
                  ilen = 8
                  CALL cvarar(ilen, Tmpnam, ilen, tmpnm1)
                  CALL carvar(ilen, tmpnm1, ilen, stbuff(16:23))
               ELSE
                  !               set up status for hspexp
                  stbuff = "       calibration: "
                  ilen = 8
                  CALL cvarar(ilen, Tmpnam, ilen, tmpnm1)
                  CALL carvar(ilen, tmpnm1, ilen, stbuff(21:28))
               END IF
               CALL zstadd(Stline, stbuff)
               !             find first data set in copied scenario
               ccon = "        "
               cloc = "        "
               CALL tsespc(Usennm(sactiv_local), cloc, ccon)
               !             look for data set meeting specs
               dsnid = 0
               i = 1
               CALL tsdsm(i)
               IF (i > 0) THEN
                  !               found a data set that needs to be replicated
                  !               convert this dsnid to a wdm id and dsn
                  CALL wid2ua(i0, i, j, istdsn, wdid)
                  !               do screen for where to put new scenario
                  sgrp = 63
                  CALL q1init(Messfl, Sclu, sgrp)
                  !               set character field for new scenario
                  cnum = 2
                  clen(1) = 8
                  clen(2) = 4
                  CALL cvarar(i8, Tmpnam, i8, ctxt(1))
                  CALL cvarar(i4, wdid, i4, ctxt(9))
                  tlen = 12
                  CALL qsetct(cnum, clen, tlen, ctxt)
                  !               set integer field for starting dsn
                  ival(1) = istdsn
                  CALL qseti(i1, ival)
                  CALL q1edit(iret)
                  CALL qgetct(cnum, clen, tlen, ctxt)
                  CALL carvar(i4, ctxt(9), i4, wdid)
                  CALL qgeti(i1, ival)
                  istdsn = ival(1)
                  !               convert this wdm id and dsn to a dsnid
                  CALL wua2id(j, istdsn, wdid, dsnid)
               END IF

               !             create new data sets, modify uci file accordingly
               CALL copscn(Usennm(sactiv_local), Tmpnam, dsnid, i1)

               sactiv_local = Nucis + 1
               prevfg = 0
            ELSE
               !             invalid scenario name, enter another
               sgrp = 75
               CALL prntxt(Messfl, Sclu, sgrp)
               prevfg = 1
            END IF
         END IF
         IF (prevfg/=1) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !       no room for another scenario
      sgrp = 62
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE sscopy


SUBROUTINE sssave(Messfl, Sclu, Ucipth, Sactiv, Tmpnam, Mxts, Jstsav, Nucis, Usennm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxts
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(64) :: Ucipth
   INTEGER, INTENT(IN) :: Sactiv
   CHARACTER(8) :: Tmpnam
   INTEGER, INTENT(OUT) :: Jstsav
   INTEGER, INTENT(INOUT) :: Nucis
   CHARACTER(8), DIMENSION(Mxts) :: Usennm
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(4), SAVE :: cuci
   INTEGER :: emfg, i, i0, i1, i4, i64, remlen, retcod, senlen, sgrp, ucifl
   CHARACTER(1), DIMENSION(64) :: filnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL chrchr, cvarar, pmxcnw, prntxt, qfopfn, tsdscl, uciwrt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     save a scenario to file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     UCIPTH - path to uci files for this basin
   !     JSTSAV - flag indicating if active scenario has been saved
   !     TMPNAM - name of new scenario not yet saved
   !     SACTIV - active scenario number
   !     NUCIS  - number of uci files available
   !     MXTS   - max number of time series in directory
   !     USENNM - array of scenario names

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cuci/".", "u", "c", "i"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i64 = 64

   IF (Sactiv <= Nucis) THEN
      !       a standard scenario to output
      !       try opening uci file
      CALL cvarar(i64, Ucipth, i64, filnam)
      !       build uci file name from path name and scenario name
      senlen = zlntxt(Usennm(Sactiv))
      remlen = i64 - zlntxt(Ucipth)
      CALL cvarar(senlen, Usennm(Sactiv), remlen, filnam(zlntxt(Ucipth) + 1))
      CALL chrchr(i4, cuci, filnam(zlntxt(Ucipth) + senlen + 1))
      sgrp = 73
      CALL qfopfn(Messfl, Sclu, sgrp, filnam, i0, ucifl, retcod)
      IF (retcod == 0) THEN
         !         put window name into screen
         sgrp = 72
         CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, i)
         !         write UCI file info
         emfg = 1
         CALL uciwrt(ucifl, i1)
         Jstsav = 1

         !         check data sets, create/delete if needed
         CALL tsdscl(Messfl, i1, i1)

      ELSE
         !         problem opening UCI file for output
         sgrp = 71
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   ELSE IF (Sactiv > Nucis) THEN
      !       new temporary scenario
      !       try opening uci file
      CALL cvarar(i64, Ucipth, i64, filnam)
      !       build uci file name from path name and scenario name
      senlen = zlntxt(Tmpnam)
      remlen = i64 - zlntxt(Ucipth)
      CALL cvarar(senlen, Tmpnam, remlen, filnam(zlntxt(Ucipth) + 1))
      CALL chrchr(i4, cuci, filnam(zlntxt(Ucipth) + senlen + 1))
      sgrp = 73
      CALL qfopfn(Messfl, Sclu, sgrp, filnam, i0, ucifl, retcod)
      IF (retcod == 0) THEN
         !         put window name into screen
         sgrp = 72
         CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, i)
         !         write UCI file info
         emfg = 1
         CALL uciwrt(ucifl, i1)
         !         save this scenario
         Nucis = Nucis + 1
         Usennm(Nucis) = Tmpnam
         Jstsav = 1

         !         check data sets, create/delete if needed
         CALL tsdscl(Messfl, i1, i1)

      ELSE
         !         problem opening UCI file for output
         sgrp = 71
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   END IF

END SUBROUTINE sssave


SUBROUTINE scompu(Messfl, Wdmsfl, Files, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(15) :: Files
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: i1, lpth, retcod, sclu, sgrp
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL hdmest, hspf, zstwrt, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     compute option (run hspf)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     WDMSFL - wdm data file unit number
   !     FILES  - array of hspf file unit numbers
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize files to used
   !     I= 13
   !     CALL ZIPI (I,I0,FILES)

   !     use wdm data file
   !     FILES(14)= WDMSFL
   !     use hspf msg file
   !     FILES(15)= MESSFL

   i1 = 1
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))
   IF (lpth > 0) THEN
      !       path name available
      wndnam = "SImulate (" // Pthnam(1)(1:lpth) // "Si)"
   ELSE
      !       no pathname
      wndnam = "SImulate (Si)"
   END IF
   CALL zwnset(wndnam)

   !     show status
   i1 = 1
   CALL zstwrt(i1)
   !     proceed to run model
   CALL hspf(Files, retcod)
   !     simulation complete
   sclu = 201
   CALL zwnset(wndnam)
   IF (retcod == 0) THEN
      sgrp = 52
      CALL hdmest(i1, Messfl, sclu, sgrp)
   ELSE IF (retcod == 1) THEN
      !       runfg=0 in global block - must stop
      sgrp = 53
      CALL hdmest(i1, Messfl, sclu, sgrp)
   ELSE IF (retcod == 2) THEN
      !       errors in input file -  must stop
      sgrp = 54
      CALL hdmest(i1, Messfl, sclu, sgrp)
   ELSE IF (retcod == 3) THEN
      !       no run keyword found in input file
      sgrp = 55
      CALL hdmest(i1, Messfl, sclu, sgrp)
   END IF

   !     close all files
   !     DO 10 I= 1, 13
   !       IF (FILES(I) .GT. 0) THEN
   !         this file must be closed
   !         CLOSE (FILES(I))
   !       END IF
   !10   CONTINUE

END SUBROUTINE scompu


SUBROUTINE ssread(Messfl, Sclu, Wdmsfl, Ucipth, Stline, Pthnam, Isen, Sennam, Sactiv, Jstsav, &
      & Emfg, Files)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   CHARACTER(64) :: Ucipth
   INTEGER :: Stline
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Isen
   CHARACTER(8) :: Sennam
   INTEGER, INTENT(OUT) :: Sactiv
   INTEGER, INTENT(OUT) :: Jstsav
   INTEGER :: Emfg
   INTEGER, DIMENSION(15) :: Files
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(4), SAVE :: cuci
   CHARACTER(1), DIMENSION(64) :: filnam
   INTEGER :: i, i0, i4, i64, idum, ilen, j, remlen, retcod, senlen, sgrp, ucifl
   CHARACTER(78) :: stbuff
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL carvar, chrchr, cvarar, hdmest, qfclos, qfopfn, ucirea, zstadd, zwrscr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     read in a scenario/uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen message cluster
   !     UCIPTH - path to uci files
   !     SENNAM - scenario name
   !     SACTIV - active scenario number
   !     JSTSAV - flag indicating if active scenario has been saved
   !     WDMSFL - wdm file unit number
   !     FILES  - array of file unit numbers
   !     STLINE - line of status window where scenario name is to be shown
   !     PTHNAM - path of options chosen to get here
   !     ISEN   - integer scenario number
   !     EMFG   - english/metric units flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cuci/".", "u", "c", "i"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i4 = 4
   i64 = 64
   idum = 0

   !     okay to continue, try opening uci file
   CALL cvarar(i64, Ucipth, i64, filnam)
   !     build uci file name from path name and scenario name
   senlen = zlntxt(Sennam)
   remlen = i64 - zlntxt(Ucipth)
   CALL cvarar(senlen, Sennam, remlen, filnam(zlntxt(Ucipth) + 1))
   CALL chrchr(i4, cuci, filnam(zlntxt(Ucipth) + senlen + 1))
   sgrp = 12
   CALL qfopfn(Messfl, Sclu, sgrp, filnam, i0, ucifl, retcod)
   IF (retcod == 0) THEN
      !       get UCI file info
      !       clear menu box before putting up 'reading uci' message
      stbuff = " "
      CALL zstadd(Stline, stbuff)
      j = 2
      DO i = 2, 11
         CALL zwrscr(stbuff, i, j)
      END DO

      CALL ucirea(Messfl, ucifl, Pthnam(1), Wdmsfl, idum, Emfg, Files, retcod)

      WRITE(99, *) "UCIREA done read,UCIFL", ucifl
      WRITE(99, *) "  RETCOD ", retcod
      WRITE(99, *) "  filnam ", filnam
      IF (retcod == 0) THEN
         !         file opened and read successfully
         Sactiv = Isen
         !         show name of scenario in status window
         IF (Stline == 2) THEN
            !           set up status for genscn
            stbuff = "     Scenario: "
            ilen = 8
            CALL carvar(ilen, Sennam, ilen, stbuff(16:23))
         ELSE
            !           set up status for hspexp
            stbuff = "       calibration: "
            ilen = 8
            CALL carvar(ilen, Sennam, ilen, stbuff(21:28))
         END IF
         CALL zstadd(Stline, stbuff)
         Jstsav = 1
      ELSE
         !         problem reading ucifl
         i = 0
         CALL qfclos(ucifl, i)
         Sactiv = 0
         ucifl = 0
      END IF
   ELSE
      !       problem opening UCI file
      stbuff = " "
      CALL zstadd(Stline, stbuff)
      Sclu = 201
      sgrp = 51
      CALL hdmest(i0, Messfl, Sclu, sgrp)
      Sactiv = 0
      ucifl = 0
   END IF

END SUBROUTINE ssread
