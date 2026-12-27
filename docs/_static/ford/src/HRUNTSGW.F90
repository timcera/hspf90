SUBROUTINE getwdm(Delt, Width, Wdmsfl, Fstcal)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
         gapval, &
         ltrnfg, &
         inpstr, &
         mo, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         inpdat, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         qlfg, &
         pad, &
         scrsiz
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     get values from wdms file, transform them and fill a row on
   !     the inpad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Fstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width
   !     WDMSFL - watershed data management file unit number
   !     FSTCAL - flag indicating first interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brbfg, dtran, fstfg, i, i1, i2, j, ngets, nivls, npts, nvals, nvalsx, place, retcod, &
         sclu, sgrp
   REAL, DIMENSION(1) :: curval
   INTEGER, DIMENSION(6) :: inpnew, inptim

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ltran, omsg, omsti, omstr, setvec, timadd, wdtget

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brbfg = 0

   sclu = 234
   IF (brbfg >= 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING GETWDM")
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
   IF (STtran(1) == 1 .OR. STtran(1) == 3) dtran = 0
   IF (STtran(1) == 2 .OR. STtran(1) == 4) dtran = 1
   IF (STtran(1) == 5) dtran = 3
   IF (STtran(1) == 6) dtran = 2

   !     initialize inpad time to start time for inpad
   DO i = 1, 6
      inptim(i) = INpdat(i)
   END DO

   !     calculate number of calls to wtdget
   ngets = int((Width - 1) / 500) + 1

   npts = 1

   !     call wdtget, transform data, and place data on pad;
   !     repeat ngets times
   DO i = 1, ngets

      !       number of values each call
      nvals = 500
      IF (i == ngets) nvals = Width - (ngets - 1) * 500

      IF (nvals > 0) THEN
         !         get values from wdmsfl
         CALL wdtget(Wdmsfl, FIle, Delt, inptim, nvals, dtran, QLfg, i2, TBuff, retcod)
         99005 FORMAT(1X, a, 20I5)
         !          write(99,2900)
         !     $      'GETWDM:wdmsfl,file,delt,inptim,nvals,dtran,qlfg,i2,retcod',
         !     $              wdmsfl,file,delt,inptim,nvals,dtran,qlfg,i2,retcod

         fstfg = 1
         IF (retcod/=0 .AND. Fstcal == 1 .AND. i == 1) THEN
            !           first time point of dataset not available - set a
            !           flag; then get remaining data normally

            !           write (messu,*) ' getwdm: first tm pt of dsn not avail'
            fstfg = 0
            CALL timadd(inptim, i2, Delt, i1, inpnew)
            nvalsx = nvals - 1
            CALL wdtget(Wdmsfl, FIle, Delt, inpnew, nvalsx, dtran, QLfg, i2, TBuff, retcod)
         END IF

         IF (retcod/=0) THEN
            CALL setvec(nvals, GApval, TBuff)
            CALL omsti(FIle)
            CALL omsti(inptim(1))
            CALL omsti(inptim(2))
            CALL omsti(inptim(3))
            CALL omsti(inptim(4))
            CALL omsti(inptim(5))
            CALL omsti(inptim(6))
            CALL omsti(nvals)
            CALL omsti(QLfg)
            CALL omstr(GApval)
            CALL omsti(retcod)
            sgrp = 1
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF

         !         transform and place data values on inpad
         DO j = 1, nvals
            IF (fstfg/=0) THEN
               !             first data pt was available
               curval(1) = TBuff(j)
               !             first data pt not available
            ELSE IF (j/=1) THEN
               !               all other data pts
               curval(1) = TBuff(j - 1)
               !               this is the first data pt
            ELSE IF (STkind(1) == 1 .OR. STkind(1) == 3) THEN
               !                 point time series, use second pt
               curval(1) = TBuff(1)
            ELSE
               !                 mean time series, use undefined value
               curval(1) = -1.0E+30
            END IF

            !             a linear transformation is needed
            IF (LTrnfg == 1 .AND. curval(1) > -1.0E29) CALL ltran(i1, A, B, curval)
            place = VOpadr(1) + npts
            IF (place > SCRSIZ) THEN
               WRITE(MEssu, *) " IN GETWDM: PLACE>SCRSIZ"
               place = SCRSIZ
            END IF
            IF (INmode(1) == 1) THEN
               !             add values to current contents of row
               PAd(place) = PAd(place) + curval(1)
               IF (brbfg >= 2) WRITE(MEssu, 99006) place, PAd(place)
            ELSE
               !             replace current contents of row with values
               PAd(place) = curval(1)
               IF (brbfg >= 2) WRITE(MEssu, 99006) place, PAd(place)
            END IF
            npts = npts + 1
         END DO

         !         increment time to start of next set of values
         CALL timadd(inptim, i2, Delt, nvals, inptim)

      END IF

   END DO

   !     increment time to start of new inspan and update instruction
   nivls = Width - 1
   CALL timadd(INpdat, i2, Delt, nivls, INpdat)

   IF (brbfg >= 1) WRITE(MEssu, 99002) ngets, nvals, npts
   99002 FORMAT(/, " LEAVING GETWDM", "   NGETS=", i6, ";  NVALS=", i6, ";  NPTS=", i6)
   99006 FORMAT(" WDM PLACE, PAD(PLACE):  ", i10, e12.4)

END SUBROUTINE getwdm
