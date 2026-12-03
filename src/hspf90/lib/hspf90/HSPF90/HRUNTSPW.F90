SUBROUTINE aggwds(Sttran, Aggvls, Buffin, Bufout)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle various aggregation cases

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sttran
   INTEGER, INTENT(IN) :: Aggvls
   REAL, INTENT(IN) :: Buffin
   REAL, INTENT(INOUT) :: Bufout

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STTRAN - ???
   !     AGGVLS - ???
   !     BUFFIN - ???
   !     BUFOUT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sttran == 3) THEN
      !       average
      Bufout = Bufout + Buffin / float(Aggvls)
   ELSE IF (Sttran == 4) THEN
      !       sum
      Bufout = Bufout + Buffin
   ELSE IF (Sttran == 5) THEN
      !       maximum
      Bufout = max(Bufout, Buffin)
   ELSE IF (Sttran == 6) THEN
      !       minimum
      Bufout = min(Bufout, Buffin)
   ELSE IF (Sttran == 8) THEN
      !       last
      Bufout = Buffin
   END IF

END SUBROUTINE aggwds


!     4.3.2

SUBROUTINE putwdm(Delt, Width, Wdmsfl, Fstcal, Lstcal)
   USE hspf_tss_scratch_state, ONLY: &
         amode, &
         file, &
         deltat, &
         ltrnfg, &
         inpstr, &
         mo, &
         nrem, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         pvar, &
         inpdat, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         qlfg, &
         aggrfg, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a row of data from the pad, transform the data, and
   !     put values in wdm file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Fstcal
   INTEGER, INTENT(IN) :: Lstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width
   !     WDMSFL - watershed data management file unit number
   !     FSTCAL - flag indicating first interval of run
   !     LSTCAL - flag indicating last interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PUTCOM + + +

   !  + + + SAVES + + +
   REAL, DIMENSION(8), SAVE :: initvl

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aggnum, brbfg, curagg, dtovwr, i, i1, i2, iagg, ivl, ivl1, k, nvals, retcod, sclu, &
         sgrp
   REAL :: curval
   INTEGER, DIMENSION(6) :: inpend, inptim

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA initvl/ -999.0, -999.0, 0.0, 0.0, -1.0E30, 1.0E30, -999.0, 0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL aggwds, ltran, omsg, omsti, timadd, wdtput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 236
   brbfg = 0

   IF (brbfg >= 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING PUTWDM")
      WRITE(MEssu, 99003) Delt, DEltat, Width, INpstr, INpdat
      99003 FORMAT(3X, "INPAD DELTA TIME=", i6, 3X, "WDM DELTAT TIME=", i6, 3X, "WIDTH=", i12, /, &
            3X, "INPAD START TIME (MIN)=", i10, /, 3X, "INPAD START TIME (YR,MO,DY,ETC)=", 6I6)
      WRITE(MEssu, 99004) VOpadr(1), OFfset(1), STkind(1), STtran(1), INmode(1), A(1), B(1)
      99004 FORMAT(3X, "VOPADR=", i6, 3X, "OFFSET=", i6, 3X, "STKIND=", i6, /, 3X, "STTRAN=", i6, &
            3X, "INMODE=", i6, /, 3X, "A=", e18.6, 6X, "B=", e18.6)
   END IF

   !     set constant values and values based on instruction
   i1 = 1
   i2 = 2
   dtovwr = 0
   IF (AMode == 3) dtovwr = 1

   !     initialize inpad time to start time for inpad
   DO i = 1, 6
      inptim(i) = INpdat(i)
   END DO

   iagg = 1
   ivl1 = 1
   IF (Fstcal == 1) PVar(1) = initvl(STtran(1))
   aggnum = DEltat / Delt
   curagg = aggnum - NRem
   IF ((aggnum == 1) .OR. (NRem == 0)) curagg = 0
   !     loop thru width
   DO ivl = 1, (Width - 1)
      ivl1 = ivl1 + 1
      curagg = curagg + 1
      IF (AGgrfg == 1) THEN
         !         aggregate this value
         curval = PAd(VOpadr(1) + ivl1)
         CALL aggwds(STtran(1), aggnum, curval, PVar(1))
      ELSE
         !         no aggregation, use value from pad
         PVar(1) = PAd(VOpadr(1) + ivl1)
         IF (brbfg >= 2) WRITE(MEssu, 99005) VOpadr(1) + ivl1, PAd(VOpadr(1) + ivl1)
         99005 FORMAT(" PUTWDM:  PLACE,PAD(PLACE):", i10, e12.4)
      END IF

      IF ((curagg == aggnum) .OR. (ivl == (Width - 1) .AND. Lstcal == 1)) THEN
         !         end of aggregation, transform if necessary and write to wdm
         !         file if end of large group
         IF (LTrnfg == 1) CALL ltran(i1, A, B, PVar(1))
         TBuff(iagg) = PVar(1)
         99006 FORMAT(1X, a, 20I5)
         !         write(99,2900) 'PUTWDM:iagg,width,ivl,aggnum',
         !    $                         iagg,width,ivl,aggnum
         IF ((iagg == 500) .OR. ((Width - 1 - ivl) < aggnum)) THEN
            !           group of 500 values (or smaller group if almost at end of
            !           inspan) is ready to write to wdm file
            !            write(99,2900) 'PUTWDM:wdmsfl,file,inptim,nvals,i2,dtovwr',
            !     $                             wdmsfl,file,inptim,nvals,i2,dtovwr
            IF (iagg > 0) THEN
               !             put values in wdm file
               nvals = iagg
               CALL wdtput(Wdmsfl, FIle, DEltat, inptim, nvals, dtovwr, QLfg, i2, TBuff, retcod)

               IF (retcod/=0) THEN
                  !                write(99,2900) '      :retcod',retcod
                  CALL omsti(FIle)
                  CALL omsti(inptim(1))
                  CALL omsti(inptim(2))
                  CALL omsti(inptim(3))
                  CALL omsti(inptim(4))
                  CALL omsti(inptim(5))
                  CALL omsti(inptim(6))
                  CALL omsti(DEltat)
                  CALL omsti(nvals)
                  CALL omsti(dtovwr)
                  CALL omsti(retcod)
                  sgrp = 1
                  CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
               END IF

               !             increment time to start of next set of values
               CALL timadd(inptim, i2, DEltat, nvals, inpend)
               DO k = 1, 6
                  inptim(k) = inpend(k)
               END DO
            END IF
            !           initialize index for next group of 500 aggregated values
            iagg = 0
         END IF
         !         increment index for group of 500 values
         iagg = iagg + 1
         !         initialize index and value for next aggregated value
         PVar(1) = initvl(STtran(1))
         curagg = 0
      END IF
   END DO
   NRem = aggnum - curagg

   DO i = 1, 6
      INpdat(i) = inptim(i)
   END DO

   IF (brbfg >= 1) WRITE(MEssu, 99002)
   99002 FORMAT(/, " LEAVING PUTWDM", "   NPUTS=", i6, "; NVALS=", i6, "; NPTS=", i6)

END SUBROUTINE putwdm
