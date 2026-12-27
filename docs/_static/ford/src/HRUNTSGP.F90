SUBROUTINE tsget(Filear, Tsgkst, Tsgknd, Delt, Stivl, Wid, Fstcal, Extfg, Idebug)
   USE hspf_tss_scratch_state, ONLY: &
         volcod, &
         file, &
         inpstr, &
         year, &
         tyrend, &
         vopadr, &
         suitfg, &
         testfg, &
         undef, &
         msgfl, &
         messu, &
         knt, &
         tssfl, &
         blen, &
         reclt, &
         instr, &
         ipad, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a time series from tss, sequential file, dss, wdm file,
   !     expad or inpad and place it in the inpad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(15) :: Filear
   INTEGER, INTENT(IN) :: Tsgkst
   INTEGER, INTENT(IN) :: Tsgknd
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Wid
   INTEGER, INTENT(IN) :: Fstcal
   INTEGER, INTENT(IN) :: Extfg
   INTEGER, INTENT(IN) :: Idebug

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILEAR - ???
   !     TSGKST - ???
   !     TSGKND - ???
   !     DELT   - simulation time interval in minutes
   !     STIVL  - index of first interval in INSPAN
   !     WID    - number of intervals being simulated
   !     FSTCAL - flag indicating first interval of run
   !     EXTFG  - flag indicating which instructions to get:
   !              0 - all
   !              1 - external only
   !              2 - internal only

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER, DIMENSION(3) :: dumin
   INTEGER :: gpflag, i, i1, i220, i3, sclu, sgrp, skipfg, volume, wdmidx, width, wordi
   REAL, DIMENSION(3) :: rdumin
   INTEGER, DIMENSION(4) :: wdmsfl

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(dumin, rdumin)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, getdss, getseq, gettsi, gettss, getwdm, gpdump, movrow, omsg, omstd, omsti, &
         puttsi

   !     + + + HISTORY + + +
   !     12/6/2004 - jlk&pbd - changed I200 to I220 for new
   !       TSGET/TSPUT file length

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 231
   i1 = 1
   i3 = 3
   i220 = 220
   BLen = 545
   KNt = 0
   width = Wid + 1

   MEssu = Filear(1)
   TSsfl = Filear(10)
   DO i = 1, 4
      wdmsfl(i) = Filear(10 + i)
   END DO
   MSgfl = Filear(15)

   CALL gettsi(i3, i1, dumin)
   TEstfg = dumin(1)
   REclt = dumin(2)
   UNdef = rdumin(3)

   !     initialize suitability flag on for no undefined values
   SUitfg = 1

   DO i = Tsgkst, Tsgknd
      CALL gettsi(i220, i, INstr)

      IF (TEstfg/=0) THEN
         gpflag = 1
         CALL gpdump(i, gpflag, width, Delt)
      END IF

      IF ((Extfg == 1) .AND. (VOlcod == 3)) THEN
         !         external only - skip movrow
         skipfg = 1
      ELSE IF ((Extfg == 2) .AND. (VOlcod/=3)) THEN
         !         internal only - skip all but movrow
         skipfg = 1
      ELSE
         !         do instruction
         skipfg = 0
      END IF

      IF (skipfg == 0) THEN
         !         get a t.s.

         IF (VOlcod < 0) THEN
            !           wdm file
            volume = 5
            wdmidx = -VOlcod
         ELSE
            !           volume code is unchanged
            volume = VOlcod
         END IF

         IF (Idebug == 1) WRITE(MEssu, *) "TSGET ", i, volume, FIle, VOpadr(1), Stivl, width

         !         case entry
         SELECT CASE (volume)
         CASE (1)
         CASE (2)
            GOTO 20
         CASE (3)

            !         case inpad
            CALL movrow(FIle, VOpadr(1), Stivl, width)
            IF (Idebug == 1) WRITE(MEssu, *) " PAD ", PAd(FIle + 2), PAd(VOpadr(1) + 2), IPad(FIle &
                  + 2)

            GOTO 40
         CASE (4)

            !         case tss
            CALL gettss(Delt, width)
            GOTO 40
         CASE (5)

            !         case wdms
            CALL getwdm(Delt, width, wdmsfl(wdmidx), Fstcal)
            GOTO 40
         CASE (6)

            !         case dss
            CALL getdss(Delt, width, Fstcal)
            GOTO 40
         CASE (7)
            GOTO 20
         END SELECT

         !         case sequential
         CALL getseq(Delt, width)
         GOTO 40

         !         case error
         20 CALL fdatim(INpstr, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(VOlcod)
         CALL omsti(i)
         sgrp = 1
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)

         !         endcase

         40 wordi = Delt
         INpstr = INpstr + wordi * (width - 1)
         IF (TEstfg/=0) THEN
            gpflag = 1
            CALL gpdump(i, gpflag, width, Delt)
         END IF

         CALL puttsi(i220, i, INstr)

      END IF

   END DO

END SUBROUTINE tsget


!     4.3

SUBROUTINE tsput(Files, Tspkst, Tspknd, Delt, Stivl, Wid, Fstcal, Lstcal, Extfg)
   USE hspf_tss_scratch_state, ONLY: &
         volcod, &
         file, &
         inpstr, &
         year, &
         tyrend, &
         frmtim, &
         vopadr, &
         testfg, &
         undef, &
         msgfl, &
         messu, &
         knt, &
         tssfl, &
         blen, &
         reclt, &
         instr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put a time series segment from the inpad
   !     onto tss, sequential file, dss, wdm file, expad or inpad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(15) :: Files
   INTEGER, INTENT(IN) :: Tspkst
   INTEGER, INTENT(IN) :: Tspknd
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Wid
   INTEGER, INTENT(IN) :: Fstcal
   INTEGER, INTENT(IN) :: Lstcal
   INTEGER, INTENT(IN) :: Extfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILES  - ???
   !     TSPKST - ???
   !     TSPKND - ???
   !     DELT   - simulation time interval in minutes
   !     STIVL  - index of first interval in INSPAN
   !     WID    - number of intervals being simulated
   !     FSTCAL - flag indicating first interval of run
   !     LSTCAL - flag indicating last interval of run
   !     EXTFG  - flag indicating which instructions to put:
   !              0 - all
   !              1 - external only
   !              2 - internal only

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER, DIMENSION(3) :: dumin
   INTEGER :: gpflag, i, i2, i220, i3, sclu, sgrp, skipfg, wdmidx, width, wordi
   REAL, DIMENSION(3) :: rdumin
   INTEGER, DIMENSION(4) :: wdmsfl

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(dumin, rdumin)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, gettsi, gpdump, movrow, omsg, omstd, omsti, putdss, puttsi, puttss, putwdm

   !     + + + HISTORY + + +
   !     12/6/2004 - jlk&pbd - changed I200 to I220 for new
   !       TSGET/TSPUT file length

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 231
   BLen = 545
   KNt = 0
   width = Wid + 1
   i2 = 2
   i3 = 3
   i220 = 220

   !     set the local file numbers
   MEssu = Files(1)
   TSsfl = Files(10)
   DO i = 1, 4
      wdmsfl(i) = Files(10 + i)
   END DO
   MSgfl = Files(15)

   !     read the undefined value and the error offsets
   !     from the second record of the instruction file

   CALL gettsi(i3, i2, dumin)
   TEstfg = dumin(1)
   REclt = dumin(2)
   UNdef = rdumin(3)

   !     process the instructions
   DO i = Tspkst, Tspknd
      CALL gettsi(i220, i, INstr)
      IF (TEstfg/=0) THEN
         gpflag = 2
         CALL gpdump(i, gpflag, width, Delt)
      END IF

      IF ((Extfg == 1) .AND. (VOlcod == 3)) THEN
         !         external only - skip movrow
         skipfg = 1
      ELSE IF ((Extfg == 2) .AND. (VOlcod/=3)) THEN
         !         internal only - skip all but movrow
         skipfg = 1
      ELSE
         !         do instruction
         skipfg = 0
      END IF

      IF (skipfg == 0) THEN
         !         put a t.s. entry
         IF (VOlcod == 3) THEN
            !           pad to pad
            CALL movrow(FIle, VOpadr(1), Stivl, width)
         ELSE IF (VOlcod == 4) THEN
            !           put in tss file
            CALL puttss(Fstcal, Lstcal, Delt, width)
         ELSE IF (VOlcod < 0) THEN
            !           put in wdm file
            wdmidx = -VOlcod
            CALL putwdm(Delt, width, wdmsfl(wdmidx), Fstcal, Lstcal)
         ELSE IF (VOlcod == 6) THEN
            !           put in dss file
            CALL putdss(Delt, width, Fstcal)
         ELSE
            !           program bug
            !           invalid option - not yet supported
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            sgrp = 2
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF

         !         update inpad start time for next inpad
         wordi = Delt
         INpstr = INpstr + wordi * (width - 1)

         IF (TEstfg/=0) THEN
            gpflag = 2
            CALL gpdump(i, gpflag, width, Delt)
         END IF

         !         output the instruction
         CALL puttsi(i220, i, INstr)

      END IF

   END DO

END SUBROUTINE tsput
