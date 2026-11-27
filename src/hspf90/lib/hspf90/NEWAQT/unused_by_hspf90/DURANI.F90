!

SUBROUTINE durani(Messfl, Wdmfl, Cscenm, Clocnm, Cconnm, Initfg, Dsncnt, Dsnbmx, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXDUR.INC'
   INCLUDE 'PBFMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   CHARACTER(8), INTENT(IN) :: Cscenm
   CHARACTER(8), INTENT(IN) :: Clocnm
   CHARACTER(8), INTENT(IN) :: Cconnm
   INTEGER, INTENT(INOUT) :: Initfg
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER :: act, analdn, cnum, donfg, dtran, i, i0, i1, i2, i4, idum, im1, inum, iret, iret2, j, &
         & l, n, npts, nrow, num, opcnt, oplen, prevfg, probfg, resp, rnum, sclu, sgrp, ts, tu
   REAL :: c, clog, cr, delt, max, mean, minim, r0, sumsq
   CHARACTER(8) :: cdsid
   CHARACTER(78) :: chead
   INTEGER, DIMENSION(1) :: clen, cval, mnsel, mxsel
   CHARACTER(1), DIMENSION(80) :: ctxt1
   INTEGER, DIMENSION(MXDUR), SAVE :: durat
   CHARACTER(80), SAVE :: durnam
   INTEGER, DIMENSION(6) :: edate, sdate
   CHARACTER(64), DIMENSION(1), SAVE :: flname
   REAL, DIMENSION(MXDUR, MXLEV) :: frevng, frevps, frqneg, frqpos, mneg, mpos, pt1neg, pt1pos, &
         & ptneg, ptpos, sneg, spos, sqneg, sqpos
   REAL, DIMENSION(MXDUR) :: frevnw, frqnw, mnw, pt1nw, ptnw, snw, sqnw
   CHARACTER(1), DIMENSION(78) :: head1
   INTEGER, DIMENSION(3) :: ival
   INTEGER, DIMENSION(1, MXLEV) :: ival1
   INTEGER, DIMENSION(2, MXDUR) :: ival2
   INTEGER, SAVE :: lcgtlt, lcout, ncint, ncrit, ndura, prfg
   INTEGER, DIMENSION(MXLC) :: lctsto
   INTEGER, DIMENSION(2), SAVE :: opval
   CHARACTER(8), DIMENSION(1) :: pthnam
   INTEGER, DIMENSION(1), SAVE :: punit
   REAL, DIMENSION(MXLEV), SAVE :: rclint
   REAL, DIMENSION(MXLC, MXLEV), SAVE :: rlclev
   REAL, DIMENSION(2), SAVE :: rlohi
   INTEGER, DIMENSION(2) :: sedate, ssdate
   EXTERNAL carvar, cvarar, daanal, darslt, dtact, dtget, pmxcnw, prntxt, q1edit, q1init, q2edit, &
         & q2geti, q2getr, q2init, q2seti, q2setr, qgetct, qgetf, qgeti, qgetop, qgetr, qgtcob, &
         & qresp, qsetct, qsetfn, qseti, qsetop, qsetr, qstcob, sgdate, timdif, zbldwr, zipr, &
         & zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Control the calculation of flow-duration statistics,
   !     flow-duration tables and flow-duration plots.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     DSNCNT - number of data sets in the buffer
   !     DSNBMX - size of data set buffer
   !     DSNBUF - array of data set numbers to be processed
   !     INITFG - initialize duration analysis flag
   !     CSCENM - scenario name
   !     CLOCNM - location name
   !     CCONNM - constituent name

   !     + + + PARAMETERS + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i2 = 2
   i1 = 1
   i4 = 4
   im1 = -1
   r0 = 0.0

   analdn = 0
   IF (Initfg == 1) THEN
      !       yes, do initializations
      ncint = 1
      ndura = 1
      ncrit = 0
      durnam = "<none>"
      prfg = 7
      lcout = 3
      punit(1) = -99
      flname(1) = "DURANL.OUT"
      CALL zipr(MXLEV, r0, rclint)
      DO i = 1, MXDUR
         !         initialize duration time intervals
         durat(i) = i
      END DO
      i = MXLEV * MXLC
      CALL zipr(i, r0, rlclev)
      opval(1) = 1
      opval(2) = 0
      rlohi(1) = 1.0
      rlohi(2) = 10000.0
      lcgtlt = 1
      Initfg = 0
   END IF

   !     message file cluster used
   sclu = 159

   !       do header line including scen,loc,cons
   100 chead = " Select a Duration Option for " // Cscenm // " " // Cconnm // " at " // Clocnm &
         // ":"
   i = 78
   CALL cvarar(i, chead, i, head1)
   CALL zbldwr(i, head1, i1, im1, donfg)
   CALL zmnsst
   !       do main duration menu
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         modify general parameters
      !         make previous command available
      CALL zstcma(i4, i1)
      sgrp = 10
      CALL q1init(Messfl, sclu, sgrp)
      !         set the title field
      cnum = 1
      clen(1) = 40
      CALL cvarar(clen(1), durnam, clen(1), ctxt1)
      CALL qsetct(cnum, clen, clen(1), ctxt1)
      !         set these values to # of class ints, time ints, crit levels
      inum = 3
      ival(1) = ncint
      ival(2) = ndura
      ival(3) = ncrit
      CALL qseti(inum, ival)
      cval(1) = lcgtlt
      CALL qstcob(i1, i2, cval)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !           user wants to continue, read specs
         CALL qgetct(cnum, clen, clen, ctxt1)
         CALL carvar(clen(1), ctxt1, clen(1), durnam)
         CALL qgeti(inum, ival)
         ncint = ival(1)
         ndura = ival(2)
         ncrit = ival(3)
         CALL qgtcob(i1, i2, cval)
         lcgtlt = cval(1)
         !           set flag to indicate analysis has not been done
         analdn = 0
      END IF
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 200
   CASE (3)

      !         modify output options
      !         make previous command available
      CALL zstcma(i4, i1)
      sgrp = 20
      CALL q1init(Messfl, sclu, sgrp)
      !         set the output file name
      CALL qsetfn(i1, flname)
      !         set these values to output levels
      inum = 2
      ival(1) = prfg
      ival(2) = lcout
      CALL qseti(inum, ival)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !           user wants to continue, read specs
         CALL qgetf(i1, punit)
         CALL qgeti(inum, ival)
         prfg = ival(1)
         lcout = ival(2)
         !           set flag to indicate analysis has not been done
         analdn = 0
      END IF
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 200
   CASE (4)

      !         specify dates to use
      sclu = 64
      pthnam(1) = "AD"
      CALL sgdate(Messfl, sclu, pthnam)
      sclu = 159
      !         set flag to indicate analysis has not been done
      analdn = 0
      GOTO 200
   CASE (5)

      !         class intervals
      !         make previous command available
      CALL zstcma(i4, i1)
      DO
         prevfg = 0
         sgrp = 40
         CALL q1init(Messfl, sclu, sgrp)
         !           set option fields for user or standard class intervals
         opcnt = 1
         oplen = 2
         mxsel(1) = 1
         mnsel(1) = 1
         CALL qsetop(opcnt, oplen, mxsel, mnsel, opval)
         !           set the values for upper and lower class limits
         CALL qsetr(i2, rlohi)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !             user wants to continue, read specs
            CALL qgetop(oplen, opval)
            IF (opval(2) == 1 .OR. opval(1) == 2) THEN
               !               wants standard class limits, get min/max
               CALL qgetr(i2, rlohi)
               IF (ncint <= 1) THEN
                  !                 only one threshold, take low value
                  rclint(1) = rlohi(1)
               ELSE
                  !                 set up class intervals
                  cr = (rlohi(1) / rlohi(2))**(1.0 / (ncint - 1.0))
                  rclint(1) = rlohi(1)
                  rclint(ncint) = rlohi(2)
                  j = ncint - 1
                  DO n = 1, j
                     i = ncint - n
                     rclint(i) = rclint(i + 1) * cr
                  END DO
                  !                 round off class intervals
                  DO i = 1, ncint
                     c = rclint(i)
                     clog = alog10(c) + 0.001
                     IF (clog < 0.0) clog = clog - 1
                     l = int(clog)
                     l = l - 1
                     c = (c / (10.0**l)) + 0.5
                     rclint(i) = (int(c)) * (10.0**l)
                  END DO
               END IF
            ELSE
               Loop_2_1: DO
                  !                 return here for problem on data entry
                  probfg = 0
                  sgrp = 41
                  CALL q2init(Messfl, sclu, sgrp)
                  !                 set the values for user specified class limits
                  inum = 1
                  DO i = 1, ncint
                     ival1(1, i) = i
                  END DO
                  CALL q2seti(inum, ncint, ival1)
                  CALL q2setr(inum, ncint, rclint)
                  CALL q2edit(ncint, iret2)
                  IF (iret2 == 1) THEN
                     !                   user wants to continue, read specs
                     CALL q2geti(inum, ncint, ival1)
                     CALL q2getr(inum, ncint, rclint)
                     prevfg = 0
                     IF (ncint > 1) THEN
                        !                     need check to make sure in ascending order
                        DO i = 2, ncint
                           !                         greater than next, problem
                           IF (rclint(i - 1) > rclint(i)) probfg = 1
                        END DO
                        IF (probfg == 1) THEN
                           !                       tell user about problem
                           sgrp = 42
                           CALL prntxt(Messfl, sclu, sgrp)
                        END IF
                     END IF
                  ELSE IF (iret2 == 2) THEN
                     !                   user wants previous screen
                     prevfg = 1
                  END IF
                  IF (probfg/=1) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
            !             set flag to indicate analysis has not been done
            analdn = 0
         END IF
         IF (prevfg/=1) THEN
            !         turn off previous command
            CALL zstcma(i4, i0)
            GOTO 200
         END IF
      END DO
   CASE (6)

      !         duration time intervals
      !         make previous command available
      CALL zstcma(i4, i1)
      sgrp = 50
      CALL q2init(Messfl, sclu, sgrp)
      !         set the values for duration time intervals
      inum = 2
      nrow = ndura
      DO i = 1, nrow
         ival2(1, i) = i
         ival2(2, i) = durat(i)
      END DO
      CALL q2seti(inum, nrow, ival2)
      CALL q2edit(nrow, iret)
      IF (iret == 1) THEN
         !           user wants to continue, read specs
         CALL q2geti(inum, nrow, ival2)
         DO i = 1, nrow
            durat(i) = ival2(2, i)
         END DO
         !           set flag to indicate analysis has not been done
         analdn = 0
      END IF
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 200
   CASE (7)

      !         critical levels
      IF (ncrit == 0) THEN
         !           tell user no critical levels specified
         sgrp = 69
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !           make previous command available
         CALL zstcma(i4, i1)
         sgrp = 59 + ncrit
         CALL q2init(Messfl, sclu, sgrp)
         !           set the values for critical levels for each duration
         inum = 1
         DO i = 1, ndura
            ival1(1, i) = durat(i)
         END DO
         rnum = 5
         CALL q2seti(inum, ndura, ival1)
         CALL q2setr(rnum, ndura, rlclev)
         CALL q2edit(ndura, iret)
         IF (iret == 1) THEN
            !             user wants to continue, read specs
            CALL q2geti(inum, ndura, ival1)
            CALL q2getr(rnum, ndura, rlclev)
            !             set flag to indicate analysis has not been done
            analdn = 0
         END IF
         !           turn off previous command
         CALL zstcma(i4, i0)
      END IF
      GOTO 200
   CASE (8)

      !         analyze
      !         get dates for current active date set
      CALL dtact(i)
      CALL dtget(i, act, cdsid, sdate, edate, ssdate, sedate, tu, ts, dtran)
      !         do duration analysis
      !         write message for doing analysis
      sgrp = 70
      CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, idum)

      !         how many points of data to set
      WRITE(99, *) "du start:", sdate, tu, ts
      WRITE(99, *) "     end:", edate
      CALL timdif(sdate, edate, tu, ts, npts)
      WRITE(99, *) "    npts:", npts

      IF (npts <= 0) THEN
         !           no points, tell user
         sgrp = 47
         CALL prntxt(Messfl, sclu, sgrp)
         !           we have some points, continue
      ELSE IF (npts + npts + 1 > BUFMAX) THEN
         !             oops,will blow out buffer
         WRITE(99, *) "too many points"
         sgrp = 46
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !             okay to do analysis
         CALL daanal(durnam, MXLEV, ncint, rclint, MXDUR, ndura, durat, MXLC, ncrit, rlclev, &
               & sdate, edate, ssdate, sedate, tu, ts, dtran, Wdmfl, Dsnbuf(1), prfg, punit(1) &
               & , lcout, lcgtlt, num, frqnw, snw, sqnw, frqpos, spos, sqpos, frqneg, sneg, &
               & sqneg, mnw, mpos, mneg, ptnw, ptpos, ptneg, pt1nw, pt1pos, pt1neg, frevnw, &
               & frevps, frevng, delt, max, minim, mean, sumsq, lctsto)
         !             set flag to indicate analysis is done
         analdn = 1
      END IF

      GOTO 200
   CASE (9)

      !         view results
      IF (analdn == 0) THEN
         !           cannot view results until analysis is done
         sgrp = 71
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !           proceed with results viewing
         !           get dates for current active date set
         CALL dtact(i)
         CALL dtget(i, act, cdsid, sdate, edate, ssdate, sedate, tu, ts, dtran)
         CALL darslt(Messfl, sclu, ncint, ndura, ncrit, durnam, MXLEV, MXDUR, MXLC, rclint, durat, &
               & sdate, edate, ssdate, sedate, num, frqnw, snw, sqnw, frqpos, spos, sqpos, &
               & frqneg, sneg, sqneg, mnw, mpos, mneg, ptnw, ptpos, ptneg, pt1nw, pt1pos, &
               & pt1neg, frevnw, frevps, frevng, delt, max, minim, mean, sumsq, lctsto, tu, &
               & ts, dtran)
      END IF

      !         all done
      GOTO 200
   CASE (10)
      GOTO 200
   END SELECT

   !         initialize a new duration analysis
   ncint = 1
   ndura = 1
   ncrit = 0
   durnam = "<none>"
   prfg = 7
   lcout = 3
   punit(1) = -99
   flname(1) = "DURANL.OUT"
   CALL zipr(MXLEV, r0, rclint)
   DO i = 1, MXDUR
      !           initialize duration time intervals
      durat(i) = i
   END DO
   i = MXLEV * MXLC
   CALL zipr(i, r0, rlclev)
   opval(1) = 1
   opval(2) = 0
   rlohi(1) = 1.0
   rlohi(2) = 10000.0
   lcgtlt = 1

   200 IF (resp/=10) GOTO 100

END SUBROUTINE durani


SUBROUTINE darslt(Messfl, Sclu, Ncint, Ndura, Ncrit, Durnam, Mxlev, Mxdur, Mxlc, Rclint, Durat, &
      & Sdate, Edate, Ssdate, Sedate, Num, Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, &
      & Frqneg, Sneg, Sqneg, Mnw, Mpos, Mneg, Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, &
      & Frevnw, Frevps, Frevng, Delt, Max, Minim, Mean, Sumsq, Lctsto, Tu, Ts, Dtran)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxlev
   INTEGER :: Mxdur
   INTEGER, INTENT(IN) :: Mxlc
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Ncint
   INTEGER, INTENT(IN) :: Ndura
   INTEGER, INTENT(IN) :: Ncrit
   CHARACTER(80) :: Durnam
   REAL, DIMENSION(35) :: Rclint
   INTEGER, DIMENSION(10) :: Durat
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(2) :: Ssdate
   INTEGER, INTENT(IN), DIMENSION(2) :: Sedate
   INTEGER, INTENT(IN) :: Num
   REAL, DIMENSION(Mxdur) :: Frqnw
   REAL, DIMENSION(Mxdur) :: Snw
   REAL, DIMENSION(Mxdur) :: Sqnw
   REAL, DIMENSION(Mxdur, Mxlev) :: Frqpos
   REAL, DIMENSION(Mxdur, Mxlev) :: Spos
   REAL, DIMENSION(Mxdur, Mxlev) :: Sqpos
   REAL, DIMENSION(Mxdur, Mxlev) :: Frqneg
   REAL, DIMENSION(Mxdur, Mxlev) :: Sneg
   REAL, DIMENSION(Mxdur, Mxlev) :: Sqneg
   REAL, DIMENSION(Mxdur) :: Mnw
   REAL, DIMENSION(Mxdur, Mxlev) :: Mpos
   REAL, DIMENSION(Mxdur, Mxlev) :: Mneg
   REAL, DIMENSION(Mxdur) :: Ptnw
   REAL, DIMENSION(Mxdur, Mxlev) :: Ptpos
   REAL, DIMENSION(Mxdur, Mxlev) :: Ptneg
   REAL, DIMENSION(Mxdur) :: Pt1nw
   REAL, DIMENSION(Mxdur, Mxlev) :: Pt1pos
   REAL, DIMENSION(Mxdur, Mxlev) :: Pt1neg
   REAL, DIMENSION(Mxdur) :: Frevnw
   REAL, DIMENSION(Mxdur, Mxlev) :: Frevps
   REAL, DIMENSION(Mxdur, Mxlev) :: Frevng
   REAL, INTENT(IN) :: Delt
   REAL, INTENT(IN) :: Max
   REAL, INTENT(IN) :: Minim
   REAL, INTENT(IN) :: Mean
   REAL, INTENT(IN) :: Sumsq
   INTEGER, INTENT(IN), DIMENSION(Mxlc) :: Lctsto
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Dtran
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3) :: clen
   CHARACTER(8) :: ctran, ctunit
   CHARACTER(1), DIMENSION(96) :: cval
   INTEGER :: donfg, i, i0, i1, i4, im1, lincnt, maxlin, olen, onum, resp, sgrp, tmpdur
   REAL :: dum, rtmp
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER, DIMENSION(17) :: ival
   CHARACTER(80) :: obuff
   CHARACTER(1), DIMENSION(80) :: obuff1
   INTEGER, DIMENSION(26) :: otyp
   REAL, DIMENSION(8) :: rval
   EXTERNAL cvarar, decprc, durtab, pmxcnw, pmxtxm, prntxt, qresp, zbldwr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Control the results of duration analysis, output to screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - screen cluster number
   !     NCINT  - number of class intervals
   !     NDURA  - number of duration intervals
   !     NCRIT  - number of critical levels
   !     DURNAM - name of this duration analysis
   !     RCLINT - array of class intervals
   !     DURAT  - array of duration intervals
   !     SDATE  - starting date array
   !     EDATE  - ending date array
   !     SSDATE - season start date
   !     SEDATE - season ending date
   !     MXLEV  - maximum number of levels
   !     MXDUR  - maximum number of durations
   !     MXLC   - maximum number of lethal conc curves
   !     TU     - time units for analysis
   !     TS     - time step for analysis
   !     DTRAN  - transformation function
   !     NUM    -
   !     FRQNW  -
   !     SNW    -
   !     SQNW   -
   !     FRQPOS -
   !     SPOS   -
   !     SQPOS  -
   !     FRQNEG -
   !     SNEG   -
   !     SQNEG  -
   !     MNW    -
   !     MPOS   -
   !     MNEG   -
   !     PTNW   -
   !     PTPOS  -
   !     PTNEG  -
   !     PT1NW  -
   !     PT1POS -
   !     PT1NEG -
   !     FREVNW -
   !     FREVPS -
   !     FREVNG -
   !     DELT   -
   !     MAX    -
   !     MINIM  -
   !     MEAN   -
   !     SUMSQ  -
   !     LCTSTO -

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(obuff1, obuff)

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i4 = 4
   olen = 78
   tmpdur = Ndura
   !       can only fit 5 durations at this point
   IF (tmpdur > 5) tmpdur = 5

   !       do duration results menu
   100 sgrp = 80
   CALL qresp(Messfl, Sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         critical level table
      IF (Ncrit == 0) THEN
         !           no critical levels specified, tell user
         sgrp = 94
         CALL prntxt(Messfl, Sclu, sgrp)
      ELSE
         !           build table headers
         sgrp = 93
         CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, im1, lincnt)
         !           begin critical level table
         DO i = 1, Ncrit
            dum = Lctsto(i) / float(Num)
            WRITE(obuff, 99001) i, dum

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(13X, i4, 10X, g10.4)
            CALL zbldwr(olen, obuff1, i0, im1, donfg)
         END DO
         obuff = " "
         CALL zbldwr(olen, obuff1, i0, i0, donfg)
      END IF
      GOTO 200
   CASE (3)

      !         fraction of time relative to total
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Ptpos, Ptneg, &
            & Ptnw)
      GOTO 200
   CASE (4)

      !         fraction of time relative to time in each level
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Pt1pos, Pt1neg, &
            & Pt1nw)
      GOTO 200
   CASE (5)

      !         time spent at each level
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Spos, Sneg, Snw)
      GOTO 200
   CASE (6)

      !         number of excursions at each level
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Frqpos, Frqneg, &
            & Frqnw)
      GOTO 200
   CASE (7)

      !         average duration of excursions at each level
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Mpos, Mneg, Mnw)
      GOTO 200
   CASE (8)

      !         standard deviation of excursions at each level
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Sqpos, Sqneg, &
            & Sqnw)
      GOTO 200
   CASE (9)

      !         fraction of excursions with duration 'n'
      CALL durtab(Messfl, Sclu, resp, Mxdur, Mxlev, Ncint, tmpdur, Durat, Rclint, Frevps, Frevng, &
            & Frevnw)

      !         all done
      GOTO 200
   CASE (10)
      GOTO 200
   END SELECT

   !         summary table
   sgrp = 81
   onum = 26
   otyp(1) = 4
   otyp(2) = 1
   otyp(3) = 1
   otyp(4) = 1
   otyp(5) = 1
   otyp(6) = 1
   otyp(7) = 1
   otyp(8) = 1
   otyp(9) = 1
   otyp(10) = 1
   otyp(11) = 1
   otyp(12) = 1
   otyp(13) = 1
   otyp(14) = 1
   otyp(15) = 1
   otyp(16) = 4
   otyp(17) = 1
   otyp(18) = 4
   otyp(19) = 2
   otyp(20) = 2
   otyp(21) = 2
   otyp(22) = 1
   otyp(23) = 2
   otyp(24) = 2
   otyp(25) = 2
   otyp(26) = 2
   ival(1) = Sdate(1)
   ival(2) = Sdate(2)
   ival(3) = Sdate(3)
   ival(4) = Sdate(4)
   ival(5) = Sdate(5)
   ival(6) = Edate(1)
   ival(7) = Edate(2)
   ival(8) = Edate(3)
   ival(9) = Edate(4)
   ival(10) = Edate(5)
   ival(11) = Ssdate(1)
   ival(12) = Ssdate(2)
   ival(13) = Sedate(1)
   ival(14) = Sedate(2)
   ival(15) = Ts
   ival(16) = int(Num)
   rval(1) = Spos(1, 1)
   rval(2) = Snw(1)
   rval(3) = Spos(1, 1) * Delt / 1440
   rval(4) = Max
   !         adjust sig digits for mean
   rtmp = Mean
   CALL decprc(i4, i1, rtmp)
   rval(5) = rtmp
   rval(6) = Minim
   !         adjust sig digits for std dev
   rtmp = Sumsq
   CALL decprc(i4, i1, rtmp)
   rval(7) = rtmp
   !         duration analysis name
   clen(1) = 80
   CALL cvarar(clen(1), Durnam, clen(1), cval)
   !         time units
   IF (Tu == 1) THEN
      ctunit = "seconds "
   ELSE IF (Tu == 2) THEN
      ctunit = "minutes "
   ELSE IF (Tu == 3) THEN
      ctunit = "hours   "
   ELSE IF (Tu == 4) THEN
      ctunit = "days    "
   ELSE IF (Tu == 5) THEN
      ctunit = "months  "
   ELSE IF (Tu == 6) THEN
      ctunit = "years   "
   END IF
   clen(2) = 8
   CALL cvarar(clen(2), ctunit, clen(2), cval(81))
   !         transformation function
   IF (Dtran == 0) THEN
      ctran = "average"
   ELSE IF (Dtran == 1) THEN
      ctran = "sum    "
   ELSE IF (Dtran == 2) THEN
      ctran = "max    "
   ELSE IF (Dtran == 3) THEN
      ctran = "min    "
   END IF
   clen(3) = 8
   CALL cvarar(clen(3), ctran, clen(3), cval(89))
   maxlin = 10
   CALL pmxtxm(Messfl, Sclu, sgrp, maxlin, i1, onum, otyp, i0, ival, rval, dval, clen, cval)

   200 IF (resp/=10) GOTO 100

END SUBROUTINE darslt


SUBROUTINE durtab(Messfl, Sclu, Resp, Mxdur, Mxlev, Ncint, Ndura, Durat, Rclint, Rpos, Rneg, Rnw)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Resp
   INTEGER, INTENT(IN) :: Ncint
   INTEGER, INTENT(IN) :: Ndura
   INTEGER, INTENT(IN), DIMENSION(Mxdur) :: Durat
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Rclint
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Rpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Rneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Rnw
   !
   ! Local variable declarations
   !
   INTEGER :: donfg, i, i0, i1, im1, j, k, lincnt, olen, sgrp
   CHARACTER(80) :: obuff
   CHARACTER(1), DIMENSION(80) :: obuff1
   EXTERNAL pmxcnw, zbldwr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     build duration analysis output table on screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     RESP   - response from menu, which table is this?
   !     MXLEV  - maximum number of levels
   !     MXDUR  - maximum number of durations
   !     NCINT  - number of class intervals
   !     NDURA  - number of durations
   !     DURAT  - array of duration intervals
   !     RCLINT - array of class intervals
   !     RPOS   - array of positive excursion data for table
   !     RNEG   - array of negative excursion data for table
   !     RNW    - array of no water data for table

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(obuff1, obuff)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   i1 = 1
   olen = 78

   !     build table headers
   sgrp = Resp + 79
   CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, im1, lincnt)
   !     write line for durations
   WRITE(obuff, 99001)(Durat(i), i = 1, Ndura)
   CALL zbldwr(olen, obuff1, i0, im1, donfg)
   !     write line for levels
   obuff = " Levels"
   CALL zbldwr(olen, obuff1, i0, im1, donfg)
   !     begin positive table
   DO i = 1, Ncint
      k = i + 1
      WRITE(obuff, 99002) Rclint(i), (Rpos(j, k), j = 1, Ndura)
      CALL zbldwr(olen, obuff1, i0, im1, donfg)
   END DO

   sgrp = 91
   CALL pmxcnw(Messfl, Sclu, sgrp, i1, im1, im1, lincnt)
   !     write line for durations
   WRITE(obuff, 99001)(Durat(i), i = 1, Ndura)
   CALL zbldwr(olen, obuff1, i0, im1, donfg)
   !     write line for levels
   obuff = " Levels"
   CALL zbldwr(olen, obuff1, i0, im1, donfg)
   !     begin negative table
   DO i = 1, Ncint
      k = i + 1
      WRITE(obuff, 99002) Rclint(i), (Rneg(j, k), j = 1, Ndura)
      CALL zbldwr(olen, obuff1, i0, im1, donfg)
   END DO

   sgrp = 92
   CALL pmxcnw(Messfl, Sclu, sgrp, i1, im1, im1, lincnt)
   !     write line for durations
   WRITE(obuff, 99001)(Durat(i), i = 1, Ndura)
   CALL zbldwr(olen, obuff1, i0, im1, donfg)
   !     begin no water table
   WRITE(obuff, 99003)(Rnw(j), j = 1, Ndura)
   99003 FORMAT(8X, 10F10.4)
   CALL zbldwr(olen, obuff1, i0, i0, donfg)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(8X, 10I10)
   99002 FORMAT(1F8.1, 10F10.4)

END SUBROUTINE durtab
