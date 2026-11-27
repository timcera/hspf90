SUBROUTINE endexg(Infg, Xcount, Xgrpno, Grpno, Xdelt, Messu, Msgfl, Sclu, Ecount, Wcount, Exgtab, &
      & Exfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     User has explicitly or implicitly specified end exgroup - check
   !     whether this is legal and make entry in exgtab

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Infg
   INTEGER, INTENT(IN) :: Xcount
   INTEGER, INTENT(IN) :: Xgrpno
   INTEGER, INTENT(IN) :: Grpno
   INTEGER, INTENT(IN) :: Xdelt
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Wcount
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Exgtab
   INTEGER, INTENT(INOUT) :: Exfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INFG   - ???
   !     XCOUNT - ???
   !     XGRPNO - ???
   !     GRPNO  - ???
   !     XDELT  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing messages for this routine
   !     ECOUNT - count(s) of specific errors
   !     WCOUNT - ???
   !     EXGTAB - ???
   !     EXFG   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     exgroup no longer active
   Exfg = 0

   IF (Infg == 1) THEN
      !       error - end exgroup found before end of current ingroup
      sgrp = 36
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (Xcount == 0) THEN
      !       warning - there are no operations in this exgroup -
      !       instruction ignored
      sgrp = 4
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Wcount(4))
      !       write closing entries for this exgroup
   ELSE IF (Xgrpno <= 10) THEN
      Exgtab(2, Xgrpno) = Grpno
      Exgtab(3, Xgrpno) = Xdelt
   END IF

END SUBROUTINE endexg


SUBROUTINE ending(Infg, Exfg, Icount, Xcount, Grpno, Xgrpno, Opno, Ndelt, Xdelt, Messu, Msgfl, &
      & Sclu, Outlev, Ecount, Wcount, Grptab, Exgtab)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     User has specified end ingroup - check whether this is legal and
   !     make appropriate closing entries

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Infg
   INTEGER, INTENT(INOUT) :: Exfg
   INTEGER, INTENT(IN) :: Icount
   INTEGER, INTENT(IN) :: Xcount
   INTEGER, INTENT(IN) :: Grpno
   INTEGER, INTENT(IN) :: Xgrpno
   INTEGER, INTENT(IN) :: Opno
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN) :: Xdelt
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Wcount
   INTEGER, INTENT(OUT), DIMENSION(5, 10) :: Grptab
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Exgtab

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INFG   - ???
   !     EXFG   - ???
   !     ICOUNT - ???
   !     XCOUNT - ???
   !     GRPNO  - ???
   !     XGRPNO - ???
   !     OPNO   - ???
   !     NDELT  - simulation time interval in minutes
   !     XDELT  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing messages for this routine
   !     OUTLEV - run interpreter output level
   !     ECOUNT - count(s) of specific errors
   !     WCOUNT - ???
   !     GRPTAB - ???
   !     EXGTAB - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL endexg, omsg, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Infg == 0) THEN
      !       error - end ingroup found, but corresponding valid ingroup
      !       heading didn't precede it - command ignored
      sgrp = 35
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   ELSE
      Infg = 0
      IF (Icount == 0) THEN
         !         warning - there are no operations in this ingroup -
         !         instruction ignored
         sgrp = 3
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Wcount(3))
      ELSE IF (Grpno <= 10) THEN
         !           write closing entry for this ingroup
         Grptab(2, Grpno) = Opno
         Grptab(3, Grpno) = Ndelt
      END IF

      IF (Exfg == 0) THEN
         !         not in a user specified exgroup.  close the generated
         !         exgroup
         IF (Outlev >= 5) THEN
            sgrp = 37
            CALL pmxtft(Msgfl, Messu, Sclu, sgrp)
         END IF
         CALL endexg(Infg, Xcount, Xgrpno, Grpno, Xdelt, Messu, Msgfl, Sclu, Ecount, Wcount, &
               & Exgtab, Exfg)
      END IF
   END IF

END SUBROUTINE ending


SUBROUTINE globlk(Messu, Msgfl, Updfil, Ecount, Sedat, Sdatim, Edatim, Runmin, Outlev, Spout, &
      & Resmfg, Runfg, Emfg, Rninfo, Ihmfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     process the global block

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Updfil
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Sedat
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim
   INTEGER, INTENT(INOUT) :: Runmin
   INTEGER, INTENT(INOUT) :: Outlev
   INTEGER, INTENT(INOUT) :: Spout
   INTEGER, INTENT(INOUT) :: Resmfg
   INTEGER, INTENT(INOUT) :: Runfg
   INTEGER, INTENT(INOUT) :: Emfg
   CHARACTER(80), INTENT(OUT) :: Rninfo
   INTEGER, INTENT(INOUT) :: Ihmfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     UPDFIL - update date file unit number
   !     ECOUNT - count(s) of specific errors
   !     SEDAT  - array containing both start and end dates
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     RUNMIN - span of run in minutes
   !     OUTLEV - run interpreter output level
   !     SPOUT  - runtime Special Action output level
   !     RESMFG - resume flag - 0:standard mode, 1:resume mode
   !     RUNFG  - run flag - 1:run with no errors
   !                         0:just interp
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     RNINFO - character string of run information

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(12), SAVE :: ndamon

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i0, i1, i5, inum, iopt, ityp, j, key, keynd, keyst, sclu, sgrp, unit
   INTEGER, DIMENSION(1) :: itmp
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ndamon/31, 0, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31/

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, diftim, endate, getse, getuci, hdmes2, omsg, omstc, omsti, pmxtfc, pmxtfi, &
         & pmxtft, stdate, zipi

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets
   !                 also added error messages for IHMFG, EMFG, and RUNFG

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 211
   i0 = 0
   i1 = 1
   i5 = 5
   !     default english/metric units to english
   Emfg = 1
   !     find table in uci (type 2 from hspf.seq, grp 22, col 3
   ityp = 2
   CALL getse(ityp, i1, keyst, keynd)
   IF (keyst == 0) THEN
      !       error - global block must be present
      IF (Messu/=0) THEN
         sgrp = 108
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      END IF
      !       give variables dummy values to permit interpretation to continue
      j = 10
      CALL zipi(j, i0, Sedat)
      Runmin = 0
      Outlev = 1
      Spout = 1
      Resmfg = 0
      Runfg = 0
   ELSE
      !       processing global block
      iopt = 2
      CALL hdmes2(iopt, ityp, i1)
      IF (Messu/=0) THEN
         sgrp = 109
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
      END IF
      key = keyst
      CALL getuci(i0, key, ucibf)
      IF (Messu/=0) THEN
         itmp(1) = 80
         sgrp = 110
         CALL pmxtfc(Msgfl, Messu, sclu, sgrp, i1, itmp, ucibf1)
      END IF
      !       put run info into output argument
      Rninfo = ucibf
      !       read dates and times, as user supplied them
      CALL getuci(i0, key, ucibf)
      IF (Messu/=0) THEN
         itmp(1) = 80
         sgrp = 111
         CALL pmxtfc(Msgfl, Messu, sclu, sgrp, i1, itmp, ucibf1)
      END IF
      READ(ucibf, 99002, ERR=50) Sedat
      99002 FORMAT(10X, i8, 4(1X, i2), 5X, i8, 4(1X, i2))
      GOTO 100
      !         error - cannot read start and end dates
      50 itmp(1) = 55
      CALL omstc(itmp(1), ucibf1)
      sgrp = 123
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      itmp(1) = 10
      CALL zipi(itmp(1), i0, Sedat)
      100 IF (Updfil > 0) THEN
         !         update start and end dates
         READ(Updfil, 99001, ERR=150, END=150) Sedat

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(2(i5, 4I3, 3X))
         IF (Messu > 0) THEN
            WRITE(Messu, 99005) Sedat

            !     + + + OUTPUT FORMATS + ++
            99005 FORMAT(" UPSTART      ", i5, 4I3, "  END   ", i5, 4I3)
         END IF
         !            WRITE(99,*) 'UCIGEN:failed to upd dates'
      END IF
      150 CALL copyi(i5, Sedat(1), Sdatim)
      CALL copyi(i5, Sedat(6), Edatim)

      !       check starting date/time for validity, convert to internal form
      CALL stdate(ndamon, Messu, Msgfl, Ecount, Sdatim)

      !       check ending date/time for validity, convert to internal format
      CALL endate(ndamon, Messu, Msgfl, Ecount, Edatim)

      !       echo interp date
      IF (Messu/=0) THEN
         inum = 10
         sgrp = 112
         CALL pmxtfi(Msgfl, Messu, sclu, sgrp, inum, Sedat)
      END IF

      !       find and check the difference, in minutes, between starting
      !       and ending date/times
      CALL diftim(Sdatim, Edatim, ndamon, Runmin)

      IF (Runmin < 0) THEN
         !         error - ending date/time is earlier than starting date/time
         IF (Messu/=0) THEN
            DO j = 1, 10
               CALL omsti(Sedat(j))
            END DO
            sgrp = 113
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF

      !       set the "level" for quantity of run interpreter output and runtime
      !       Special Action output
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99003, ERR=200) Outlev, Spout
      99003 FORMAT(25X, 2I5)
      GOTO 250
      !         error - cannot read output levels
      200 itmp(1) = 35
      CALL omstc(itmp(1), ucibf1)
      sgrp = 124
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      Outlev = 1
      Spout = 2
      250 IF ((Outlev < 0) .OR. (Outlev > 10)) THEN
         !         error - invalid value - will be reset to 1
         IF (Messu/=0) THEN
            CALL omsti(Outlev)
            sgrp = 114
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
         Outlev = 1
         !         valid output level
      ELSE IF (Messu/=0) THEN
         inum = 1
         sgrp = 115
         itmp(1) = Outlev
         CALL pmxtfi(Msgfl, Messu, sclu, sgrp, inum, itmp)
      END IF
      IF (Spout == 0) THEN
         !         check to see if zero is entered or defaulted
         j = lenstr(i5, ucibf1(31))
         !           default is two
         IF (j == 0) Spout = 2
      END IF
      IF ((Spout < 0) .OR. (Spout > 10)) THEN
         !         error - invalid value - will be reset to 2
         IF (Messu/=0) THEN
            CALL omsti(Spout)
            sgrp = 121
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
         Spout = 2
         !         valid special action output level
      ELSE IF (Messu/=0) THEN
         inum = 1
         sgrp = 122
         itmp(1) = Spout
         CALL pmxtfi(Msgfl, Messu, sclu, sgrp, inum, itmp)
      END IF

      !       ascertain functions to be performed in this run
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99004, ERR=300) Resmfg, Runfg, unit, Ihmfg
      99004 FORMAT(9X, i5, 5X, i5, 31X, i5, 5X, i5)
      GOTO 350
      !         error - cannot read flags
      300 itmp(1) = 60
      CALL omstc(itmp(1), ucibf1)
      sgrp = 125
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      Resmfg = 0
      Runfg = 0
      unit = 0
      Ihmfg = 0

      350 IF ((Runfg/=0) .AND. (Runfg/=1)) THEN
         !         valid RUNFG specified
         !         error - RUNFG must be 0 or 1
         IF (Messu/=0) THEN
            CALL omsti(Runfg)
            sgrp = 138
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
         Runfg = 0
      END IF

      IF ((unit == 1) .OR. (unit == 2)) THEN
         !         valid english(1)/metric(2) units specified
         Emfg = unit
      ELSE
         IF (unit/=0) THEN
            !           error - EMFG must be 1 or 2
            IF (Messu/=0) THEN
               CALL omsti(Emfg)
               sgrp = 139
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF
         END IF
         Emfg = 1
      END IF

      IF ((Ihmfg/=0) .AND. (Ihmfg/=1)) THEN
         !         valid IHMFG specified
         !         error - IHMFG must be 0 or 1
         IF (Messu/=0) THEN
            CALL omsti(Ihmfg)
            sgrp = 140
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
         Ihmfg = 0
      END IF

      IF (Resmfg/=0) THEN
         !         error - resume mode not implemented in this release
         IF (Messu/=0) THEN
            sgrp = 116
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
         Resmfg = 0
         !         no message here for compat
      END IF

      !       echo run flag and units flag and IHMFG
      IF (Messu/=0) THEN
         sgrp = Runfg + 117
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         sgrp = Emfg + 133
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         IF (Ihmfg == 1) THEN
            sgrp = Ihmfg + 136
            CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         END IF
      END IF

      !       tssfl and wdmsfl are no longer included in global block.

      !       be sure we are at end of global block
      CALL getuci(i0, key, ucibf)
      IF (key/=keynd) THEN
         !         error - global block didn't contain 6 non-comment lines
         IF (Messu/=0) THEN
            sgrp = 119
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF

      !       finished processing
      IF (Messu/=0) THEN
         sgrp = 120
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
      END IF
   END IF

END SUBROUTINE globlk


SUBROUTINE mslkbk(Outlev, Messu, Msgfl, Maxmlk, Ecount, Mslinx, Nmltbs)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Locate all the tables in the mass links block and place
   !     them in the mass links index

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Maxmlk
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(Maxmlk, 3) :: Mslinx
   INTEGER, INTENT(INOUT) :: Nmltbs

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interpreter output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     MAXMLK - maximum number of mass-link tables
   !     ECOUNT - count(s) of specific errors
   !     MSLINX - mass link table index; subscript 1 = internal table number
   !              subscript 2: 1 = user's id number, 2 and 3 = starting and
   !              ending record in ucifl
   !     NMLTBS - number of mass link tables in uci

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cend
   CHARACTER(12) :: chstr, maskwd, txt
   CHARACTER(1), DIMENSION(12) :: chstr1
   INTEGER :: clen, cont, errint, i, i0, i1, i12, i3, initfg, iopt, j, key, keynd, keyst, ktyp, &
         & mtabs, n, numbr, openfg, openno, sclu, sgrp, tabno
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: crinte, valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getend, getse, getuci, hdmes2, omsg, omstc, omsti, pmxtft, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i12 = 12
   sclu = 211
   mtabs = Maxmlk
   errint = -999

   !     end delimeter
   CALL getend(cend)

   ktyp = 11
   CALL getse(ktyp, i1, keyst, keynd)
   key = keyst
   !       get first record
   IF (keyst > 0) CALL getuci(i0, key, ucibf)

   IF (key/=keynd) THEN
      !       block has been supplied and is not empty
      !       read data from message file
      sgrp = 50
      initfg = 1
      clen = 12
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
      maskwd = chstr

      iopt = 2
      CALL hdmes2(iopt, ktyp, i1)
      IF (Outlev >= 1) THEN
         sgrp = 58
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
      END IF
      !       locate the start and end of each mass link table in the
      !       mass link table block
      !         dump user's control input
      IF (Outlev > 2) CALL dumper(keyst, keynd, Messu)

      !       initialize
      tabno = 0
      openfg = 0

      !       zero contents of mslinx
      DO i = 1, mtabs
         DO j = 1, 3
            Mslinx(i, j) = 0
         END DO
      END DO
      Loop_1_1: DO

         !       whiledo not to keynd
         !         check whether this is the start of a new mass link table
         txt = ucibf(3:14)
         numbr = crinte(errint, i3, ucibf1(18))

         IF (txt == maskwd .AND. numbr/=errint) THEN
            !           mass link table heading
            IF (Outlev > 3) THEN
               WRITE(Messu, 99001) txt, numbr

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT(/, " FOUND ", a12, i3)
            END IF
            IF (openfg > 0) THEN
               !             error - expecting a delimiter, not a mass link table heading
               chstr = txt
               CALL omstc(i12, chstr1)
               CALL omsti(numbr)
               chstr = maskwd
               CALL omstc(i12, chstr1)
               CALL omsti(Mslinx(openfg, 1))
               sgrp = 51
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF

            !           check that mass link table no. is unique
            IF (tabno > 0) THEN
               IF (valno(tabno, Mslinx, numbr) > 0) THEN
                  !               error - duplicate mass link table id
                  chstr = txt
                  CALL omstc(i12, chstr1)
                  CALL omsti(numbr)
                  sgrp = 52
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            END IF

            tabno = tabno + 1
            openfg = tabno
            IF (tabno > mtabs) THEN
               !             error - too many mass link tables for table index
               sgrp = 53
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            ELSE
               !             record this table
               Mslinx(tabno, 1) = numbr
               Mslinx(tabno, 2) = key
            END IF
            !           not a mass link table heading
         ELSE IF (ucibf(3:6) == cend .AND. numbr/=errint) THEN
            !             found a delimiter
            IF (Outlev > 4) THEN
               WRITE(Messu, 99002) txt, numbr
               99002 FORMAT(" FOUND ", a12, i3)
            END IF
            IF (txt(5:12)/=maskwd(1:8)) THEN
               !               error - unrecognized delimiter
               chstr = txt
               CALL omstc(i12, chstr1)
               CALL omsti(numbr)
               sgrp = 54
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            ELSE IF (openfg == 0) THEN
               !               error - not expecting a delimiter because
               !               there is no previous mass link table heading
               chstr = txt
               CALL omstc(i12, chstr1)
               CALL omsti(numbr)
               sgrp = 55
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            ELSE
               openno = Mslinx(openfg, 1)
               IF (openno/=numbr) THEN
                  !                 error - delimiter doesn't match heading
                  chstr = txt
                  CALL omstc(i12, chstr1)
                  CALL omsti(numbr)
                  chstr = maskwd
                  CALL omstc(i12, chstr1)
                  CALL omsti(openno)
                  sgrp = 56
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  !                 ok - record the delimiter
                  Mslinx(openfg, 3) = key
               END IF
            END IF
            !             mass link table, whichever it was, will be marked "closed"
            openfg = 0
            !             not a mass link table heading or delimiter - keep going

         END IF
         !         read next record
         CALL getuci(i0, key, ucibf)
         IF (key == keynd) THEN
            !       end whiledo

            Nmltbs = tabno
            IF (openfg > 0) THEN
               !         error - end of block encountered before end of last mass link table
               chstr = maskwd
               CALL omstc(i12, chstr1)
               CALL omsti(Mslinx(openfg, 1))
               sgrp = 57
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF

            IF (Outlev > 3) THEN
               IF (Nmltbs > 0) THEN
                  !           write out contents of table index
                  !           heading
                  WRITE(Messu, 99003) maskwd
                  99003 FORMAT(/, " ", a12, " INDEX")
                  WRITE(Messu, 99004)
                  99004 FORMAT(/, "      TABNO     TABID    TABKST    TABKND", /)
                  DO n = 1, Nmltbs
                     WRITE(Messu, 99005) n, Mslinx(n, 1), (Mslinx(n, j) - 1, j = 2, 3)
                     99005 FORMAT(" ", 4I10)
                  END DO
               ELSE
                  WRITE(Messu, 99006) maskwd
                  99006 FORMAT(/, " ", a12, " INDEX IS EMPTY")
               END IF
            END IF

            IF (Outlev > 0) THEN
               !         finished mass link message
               sgrp = 59
               CALL pmxtft(Msgfl, Messu, sclu, sgrp)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       block was not supplied
      Nmltbs = 0
   END IF

END SUBROUTINE mslkbk


SUBROUTINE mdatbk(Keyst, Keynd, Outlev, Messu, Msgfl, Maxmdt, Ecount, Mdtinx, Nmdats)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Locate all the tables in the month-data block and place
   !     them in the month-data index

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Maxmdt
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(Maxmdt, 3) :: Mdtinx
   INTEGER, INTENT(INOUT) :: Nmdats

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number of this block in the ucifl
   !     KEYND  - ending record number of this block in the ucifl
   !     OUTLEV - run interpreter output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     MAXMDT - maximum number of month-data tables
   !     ECOUNT - count(s) of specific errors
   !     MDTINX - month-data table index; subscript 1 = internal table number
   !              subscript 2: 1 = user's id number, 2 and 3 = starting and
   !              ending record in ucifl
   !     NMDATS - number of month-data tables in uci

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cend
   CHARACTER(1), DIMENSION(3) :: chrnu1
   CHARACTER(3) :: chrnum
   CHARACTER(12) :: chstr, kwdlib, txt
   CHARACTER(1), DIMENSION(12) :: chstr1
   INTEGER :: clen, cont, errint, i, i0, i1, i12, i3, initfg, iopt, ityp, j, key, mtabs, n, numbr, &
         & openfg, openno, sclu, sgrp, tabno
   CHARACTER(80) :: ucibf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (chrnum, chrnu1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: crinte, valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getend, getuci, hdmes2, omsg, omstc, omsti, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i12 = 12
   sclu = 211

   mtabs = Maxmdt
   errint = -999

   !     end delimeter
   CALL getend(cend)

   IF (Keyst > 0) THEN
      !       block has been supplied, read data from message file
      sgrp = 70
      initfg = 1
      clen = 12
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
      kwdlib = chstr

      iopt = 2
      ityp = 14
      CALL hdmes2(iopt, ityp, i1)
      IF (Outlev > 0) THEN
         WRITE(Messu, 99001)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, " ", 132("="), /, " PROCESSING MONTH-DATA BLOCK")
         !           dump user's control input
         IF (Outlev > 2) CALL dumper(Keyst, Keynd, Messu)
      END IF
      !       locate the start and end of each month-data table in the
      !       month-data table block

      !       initialize
      tabno = 0
      openfg = 0

      !       zero contents of mdtinx
      DO i = 1, mtabs
         DO j = 1, 3
            Mdtinx(i, j) = 0
         END DO
      END DO

      key = Keyst
      Loop_1_1: DO
         !       whiledo key< keynd
         CALL getuci(i0, key, ucibf)
         IF (key/=Keynd) THEN
            !           check whether this is the start of a new month-data table
            txt = ucibf(3:14)
            chrnum = ucibf(18:20)
            numbr = crinte(errint, i3, chrnum)
            IF (txt == kwdlib .AND. numbr/=errint) THEN
               !             month-data table heading
               IF (Outlev > 3) THEN
                  WRITE(Messu, 99002) txt, numbr
                  99002 FORMAT(/, " FOUND ", a12, i3)
               END IF
               IF (openfg > 0) THEN
                  !               error - expecting a delimiter, not a month data table heading
                  chstr = txt
                  CALL omstc(i12, chstr1)
                  CALL omsti(numbr)
                  chstr = kwdlib
                  CALL omstc(i12, chstr1)
                  CALL omsti(Mdtinx(openfg, 1))
                  sgrp = 71
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             check that month-data table no. is unique
               IF (tabno > 0) THEN
                  IF (valno(tabno, Mdtinx, numbr) > 0) THEN
                     !                 error - duplicate month-data table id
                     chstr = txt
                     CALL omstc(i12, chstr1)
                     CALL omsti(numbr)
                     sgrp = 72
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  END IF
               END IF

               tabno = tabno + 1
               openfg = tabno
               IF (tabno > mtabs) THEN
                  !               error - too many month-data tables for table index
                  sgrp = 73
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  !               record this table
                  Mdtinx(tabno, 1) = numbr
                  Mdtinx(tabno, 2) = key
               END IF
               !             not a month-data table heading
            ELSE IF (ucibf(3:6) == cend .AND. numbr/=errint) THEN
               !               found a delimiter
               IF (Outlev > 4) THEN
                  WRITE(Messu, 99003) txt, numbr
                  99003 FORMAT(" FOUND ", a12, i3)
               END IF
               IF (txt(5:12)/=kwdlib(1:8)) THEN
                  !                 error - unrecognized delimiter
                  chstr = txt
                  CALL omstc(i12, chstr1)
                  CALL omsti(numbr)
                  sgrp = 74
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE IF (openfg == 0) THEN
                  !                 error - not expecting a delimiter because
                  !                 there is no previous month-data table heading
                  chstr = txt
                  CALL omstc(i12, chstr1)
                  CALL omsti(numbr)
                  sgrp = 75
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  openno = Mdtinx(openfg, 1)
                  IF (openno/=numbr) THEN
                     !                   error - delimiter doesn't match heading
                     chstr = txt
                     CALL omstc(i12, chstr1)
                     CALL omsti(numbr)
                     chstr = kwdlib
                     CALL omstc(i12, chstr1)
                     CALL omsti(openno)
                     sgrp = 76
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  ELSE
                     !                   ok - record the delimiter
                     Mdtinx(openfg, 3) = key
                  END IF
               END IF
               !               month-data table, whichever it was, will be marked "closed"
               openfg = 0
               !               not a month-data table heading or delimiter - keep going

            END IF
         END IF
         IF (key == Keynd) THEN
            !       end whiledo

            Nmdats = tabno
            IF (openfg > 0) THEN
               !         error - end of block encountered before end of last month-data table
               chstr = kwdlib
               CALL omstc(i12, chstr1)
               CALL omsti(Mdtinx(openfg, 1))
               sgrp = 77
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF

            IF (Outlev > 3) THEN
               IF (Nmdats > 0) THEN
                  !           write out contents of table index
                  !           heading
                  WRITE(Messu, 99004) kwdlib
                  99004 FORMAT(/, " ", a12, " INDEX")
                  WRITE(Messu, 99005)
                  99005 FORMAT(/, "      TABNO     TABID    TABKST    TABKND", /)
                  DO n = 1, Nmdats
                     WRITE(Messu, 99006) n, (Mdtinx(n, j), j = 1, 3)
                     99006 FORMAT(" ", 4I10)
                  END DO
               ELSE
                  WRITE(Messu, 99007) kwdlib
                  99007 FORMAT(/, " ", a12, " INDEX IS EMPTY")
               END IF
            END IF

            IF (Outlev > 0) THEN
               !         finished month-data message
               WRITE(Messu, 99008)
               99008 FORMAT(/, " FINISHED PROCESSING MONTH-DATA BLOCK", /, " ", 132("="))
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       block was not supplied
      Nmdats = 0
   END IF

END SUBROUTINE mdatbk


SUBROUTINE newexg(Exfg, Messu, Msgfl, Sclu, Xgrpno, Infg, Grpno, Hrmin, Nivls, Ivllib, Runmin, &
      & Ecount, Xcount, Xdelt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     New exgroup - check whether this is legal, check xdelt and
   !     remember the details of this exgroup

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Exfg
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Xgrpno
   INTEGER, INTENT(IN) :: Infg
   INTEGER, INTENT(IN) :: Grpno
   INTEGER, INTENT(IN), DIMENSION(2) :: Hrmin
   INTEGER, INTENT(IN) :: Nivls
   INTEGER, INTENT(IN), DIMENSION(20) :: Ivllib
   INTEGER, INTENT(IN) :: Runmin
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Xcount
   INTEGER, INTENT(INOUT) :: Xdelt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXFG   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing messages for this routine
   !     XGRPNO - ???
   !     INFG   - ???
   !     GRPNO  - ???
   !     HRMIN  - ???
   !     NIVLS  - ???
   !     IVLLIB - ???
   !     RUNMIN - ???
   !     ECOUNT - count(s) of specific errors
   !     XCOUNT - ???
   !     XDELT  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Sclu = 211
   !     xcount is the no. of operations encountered so far in the
   !     current exgroup
   Xcount = 0

   IF (Exfg > 0) THEN
      !       error - exgroup was specified before end of existing exgroup
      !       was encountered - end exgroup generated
      CALL omsti(Xgrpno)
      sgrp = 32
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (Infg > 0) THEN
      !       error - exgroup was explicitly or implicitly specified before
      !       end of existing ingroup was encountered
      CALL omsti(Grpno)
      sgrp = 33
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   !     check the time interval for this expad
   Xdelt = Hrmin(1) * 60 + Hrmin(2)

   IF (valno(Nivls, Ivllib, Xdelt) == 0) THEN
      !       error - hrmin(*) is not a valid interval
      CALL omsti(Hrmin(1))
      CALL omsti(Hrmin(2))
      sgrp = 30
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      !       ok - valid interval
      !       check whether the run span is a multiple of xdelt
   ELSE IF (mod(Runmin, Xdelt)/=0) THEN
      !         error - run span is not a multiple of the xdelt
      CALL omsti(Runmin)
      CALL omsti(Xdelt)
      sgrp = 34
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

END SUBROUTINE newexg


SUBROUTINE newing(Infg, Exfg, Messu, Msgfl, Sclu, Grpno, Xgrpno, Outlev, Hrmin, Nivls, Ivllib, &
      & Runmin, Ecount, Icount, Ndelt, Xcount, Xdelt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     New ingroup - check whether this is legal, check ndelt and
   !     remember the details of this ingroup

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Infg
   INTEGER, INTENT(IN) :: Exfg
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Grpno
   INTEGER, INTENT(IN) :: Xgrpno
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN), DIMENSION(2) :: Hrmin
   INTEGER, INTENT(IN) :: Nivls
   INTEGER, INTENT(IN), DIMENSION(20) :: Ivllib
   INTEGER, INTENT(IN) :: Runmin
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Icount
   INTEGER, INTENT(INOUT) :: Ndelt
   INTEGER, INTENT(OUT) :: Xcount
   INTEGER, INTENT(INOUT) :: Xdelt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INFG   - ???
   !     EXFG   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing messages for this routine
   !     GRPNO  - ???
   !     XGRPNO - ???
   !     OUTLEV - run interpreter output level
   !     HRMIN  - ???
   !     NIVLS  - ???
   !     IVLLIB - ???
   !     RUNMIN - ???
   !     ECOUNT - count(s) of specific errors
   !     ICOUNT - ???
   !     NDELT  - simulation time interval in minutes
   !     XCOUNT - ???
   !     XDELT  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL newexg, omsg, omsti, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     icount is the no. of opns encountered so far in the current
   !     ingroup
   Icount = 0

   IF (Infg > 0) THEN
      !       error - ingroup was specified before end of existing ingroup
      !       was encountered
      CALL omsti(Grpno)
      sgrp = 29
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (Exfg == 0) THEN
      !       not in a user specified exgroup - generate one
      IF (Outlev > 4) THEN
         sgrp = 38
         CALL pmxtft(Msgfl, Messu, Sclu, sgrp)
      END IF
      !       check properties of this exgroup
      CALL newexg(Exfg, Messu, Msgfl, Sclu, Xgrpno, Infg, Grpno, Hrmin, Nivls, Ivllib, Runmin, &
            & Ecount, Xcount, Xdelt)
   END IF

   !     check the time interval supplied for this ingroup
   Ndelt = Hrmin(1) * 60 + Hrmin(2)

   IF (valno(Nivls, Ivllib, Ndelt) == 0) THEN
      !       error - ndelt is not a valid interval
      CALL omsti(Hrmin(1))
      CALL omsti(Hrmin(2))
      sgrp = 30
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)

      !       ok - check that it is compatible with xdelt
   ELSE IF (mod(Xdelt, Ndelt)/=0) THEN
      IF (mod(Ndelt, Xdelt)/=0) THEN
         !           error - xdelt and ndelt are not compatible
         CALL omsti(Xdelt)
         CALL omsti(Ndelt)
         sgrp = 31
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      END IF
   END IF

END SUBROUTINE newing


SUBROUTINE newopn(Optstr, Optno, Messu, Msgfl, Sclu, Infg, Exfg, Outlev, Hrmin, Nivls, Ivllib, &
      & Runmin, Kwdno, Mentry, Maxopn, Opno, Ecount, Grpno, Xgrpno, Icount, Xcount, &
      & Ndelt, Xdelt, Wcount, Opntab, Grptab, Exgtab)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     User has specified a new operation.  check that values given are
   !     legal, that the operation-id is unique and generate exgroup or
   !     ingroup info, if required

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(6), INTENT(IN) :: Optstr
   INTEGER, INTENT(IN) :: Optno
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Sclu
   INTEGER, INTENT(IN) :: Infg
   INTEGER, INTENT(IN) :: Exfg
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN), DIMENSION(2) :: Hrmin
   INTEGER, INTENT(IN) :: Nivls
   INTEGER, INTENT(IN), DIMENSION(20) :: Ivllib
   INTEGER, INTENT(IN) :: Runmin
   INTEGER, INTENT(IN) :: Kwdno
   INTEGER, INTENT(IN) :: Mentry
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(INOUT) :: Opno
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Grpno
   INTEGER, INTENT(INOUT) :: Xgrpno
   INTEGER, INTENT(INOUT) :: Icount
   INTEGER, INTENT(INOUT) :: Xcount
   INTEGER, INTENT(INOUT) :: Ndelt
   INTEGER, INTENT(INOUT) :: Xdelt
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Wcount
   INTEGER, INTENT(INOUT), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(OUT), DIMENSION(5, 10) :: Grptab
   INTEGER, INTENT(OUT), DIMENSION(5, 10) :: Exgtab

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPTSTR - operation type
   !     OPTNO  - operation number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     SCLU   - cluster containing messages for this routine
   !     INFG   - ???
   !     EXFG   - ???
   !     OUTLEV - run interpreter output level
   !     HRMIN  - ???
   !     NIVLS  - ???
   !     IVLLIB - ???
   !     RUNMIN - ???
   !     KWDNO  - ???
   !     MENTRY - ???
   !     MAXOPN - maximum number of operations
   !     OPNO   - ???
   !     ECOUNT - count(s) of specific errors
   !     GRPNO  - ???
   !     XGRPNO - ???
   !     ICOUNT - ???
   !     XCOUNT - ???
   !     NDELT  - simulation time interval in minutes
   !     XDELT  - ???
   !     WCOUNT - ???
   !     OPNTAB - ???
   !     GRPTAB - ???
   !     EXGTAB - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: chstr
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER :: i1, i6, j, sgrp

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL newing, omsg, omstc, omsti, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i6 = 6

   !     check that opn-id has not occurred before
   IF (opnno(Optstr, Optno, Optno, Maxopn, Opntab, i1, Opno) > 0) THEN
      !       error - duplicate operation-id
      chstr = Optstr
      CALL omstc(i6, chstr1)
      CALL omsti(Optno)
      sgrp = 25
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   END IF

   IF (Infg == 0) THEN
      !       operation is not in a user-specified ingroup - generate one
      IF (Outlev > 4) THEN
         !         generated ingroup
         sgrp = 10
         CALL pmxtft(Msgfl, Messu, Sclu, sgrp)
      END IF
      CALL newing(Infg, Exfg, Messu, Msgfl, Sclu, Grpno, Xgrpno, Outlev, Hrmin, Nivls, Ivllib, &
            & Runmin, Ecount, Icount, Ndelt, Xcount, Xdelt)
      !       operation is in a user-specified ingroup
   ELSE IF (Hrmin(1)/=0 .OR. Hrmin(2)/=0) THEN
      !         warning - because opn is in a user specified ingroup, hspf
      !         expects hrmin field to be blank, but it was not.  value
      !         ignored
      CALL omsti(Hrmin(1))
      CALL omsti(Hrmin(2))
      sgrp = 2
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Wcount(2))
   END IF

   Opno = Opno + 1
   IF (Opno > Mentry) THEN
      !       error - user has more operations in his run than can be
      !       accomodated in opntab - operation not entered in table
      sgrp = 26
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
   ELSE
      !       process this operation
      Icount = Icount + 1
      Xcount = Xcount + 1
      IF (Icount == 1) THEN
         !         first opn is an ingroup
         Grpno = Grpno + 1
         IF (Grpno > 10) THEN
            !           error - user has more ingroup's in his run than can be
            !           accomodated in grptab.  group not entered in table
            sgrp = 27
            CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         ELSE
            !           process the ingroup
            Grptab(1, Grpno) = Opno
            IF (Infg == 0) THEN
               IF (Outlev > 4) THEN
                  !               generated end ingroup
                  sgrp = 11
                  CALL pmxtft(Msgfl, Messu, Sclu, sgrp)
               END IF
               Grptab(2, Grpno) = Opno
               Grptab(3, Grpno) = Ndelt
            END IF
         END IF

         IF (Xcount == 1) THEN
            !           first opn in an exgroup
            Xgrpno = Xgrpno + 1
            IF (Xgrpno > 10) THEN
               !             error - user has more exgroup's in his run than can be
               !             accomodated in exgtab.  group not entered in table
               sgrp = 28
               CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
            ELSE
               !             process the exgroup
               Exgtab(1, Xgrpno) = Grpno
               IF (Infg == 0 .AND. Exfg == 0) THEN
                  !               not in a user-specified ingroup or exgroup
                  Exgtab(2, Xgrpno) = Grpno
                  Exgtab(3, Xgrpno) = Xdelt
                  IF (Outlev > 4) THEN
                     !                 generated end exgrp
                     sgrp = 12
                     CALL pmxtft(Msgfl, Messu, Sclu, sgrp)
                  END IF
               END IF
            END IF
         END IF
      END IF

      !       record particulars of this operation in opntab
      READ(Optstr, 99001)(Opntab(j, Opno), j = 1, 2)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a4, a2)
      Opntab(3, Opno) = Optno
      Opntab(4, Opno) = Kwdno
      Opntab(5, Opno) = Xgrpno
      Opntab(6, Opno) = Grpno
   END IF

END SUBROUTINE newopn


SUBROUTINE seqblk(Messu, Msgfl, Nivls, Ivllib, Outlev, Runmin, Maxopn, Lkwopr, Nkwopr, Kwdopr, &
      & Wcount, Ecount, Exgtab, Grptab, Opntab, Nxgrps, Ngrps, Nopns)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read and process the opn sequence block

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Nivls
   INTEGER, INTENT(IN), DIMENSION(20) :: Ivllib
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Runmin
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN) :: Lkwopr
   INTEGER, INTENT(IN) :: Nkwopr
   CHARACTER(1), INTENT(IN), DIMENSION(Lkwopr, Nkwopr) :: Kwdopr
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Wcount
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Exgtab
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Grptab
   INTEGER, INTENT(INOUT), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(INOUT) :: Nxgrps
   INTEGER, INTENT(INOUT) :: Ngrps
   INTEGER, INTENT(INOUT) :: Nopns

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     NIVLS  - ???
   !     IVLLIB - ???
   !     OUTLEV - run interpreter output level
   !     RUNMIN - span of run in minutes
   !     MAXOPN - maximum number of operations
   !     LKWOPR - length of operation name keywords
   !     NKWOPR - number of operation name keywords
   !     KWDOPR - operation name keyword library
   !     WCOUNT - ???
   !     ECOUNT - count(s) of specific errors
   !     EXGTAB - ???
   !     GRPTAB - ???
   !     OPNTAB - ???
   !     NXGRPS - ???
   !     NGRPS  - ???
   !     NOPNS  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: cblnk6
   CHARACTER(4) :: cend
   CHARACTER(8) :: cexg, cing
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   INTEGER :: clen, cont, errint, exfg, grpno, i, i0, i1, i12, i20, icount, infg, initfg, iopt, &
         & ityp, j, key, keynd, keyst, kwdno, mentry, ndelt, opno, optno, sclu, sgrp, xcount, &
         & xdelt, xgrpno
   INTEGER, DIMENSION(2) :: hrmin
   INTEGER, DIMENSION(1) :: itmp
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (ucibf, ucibf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, crinte

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, endexg, ending, getend, getse, getuci, hdmes2, newexg, newing, newopn, omsg, &
         & omstc, pmxtfc, pmxtft, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i12 = 12
   i20 = 20
   sclu = 211
   errint = -999
   cblnk6 = "      "

   !     read opn specific keyword info from msg file
   sgrp = 5
   initfg = 1
   clen = 16
   CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   cexg = chstr(1:8)
   cing = chstr(9:16)

   CALL getend(cend)

   !     find table in uci (type 3 from hspf.seq, grp 22, col 3
   ityp = 3
   CALL getse(ityp, i1, keyst, keynd)
   key = keyst
   IF (keyst > 0) CALL getuci(i0, key, ucibf)
   IF (key/=keynd) THEN
      !       opn sequence block has been supplied and is not empty
      iopt = 2
      CALL hdmes2(iopt, ityp, i1)
      IF (Outlev > 0) THEN
         !         processing message
         sgrp = 130
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         !           dump user's control input
         IF (Outlev > 2) CALL dumper(keyst, keynd, Messu)
      END IF

      !       initialize
      xgrpno = 0
      grpno = 0
      opno = 0

      !       max no. of entries in tables
      mentry = Maxopn
      exfg = 0
      infg = 0

      !       zero tables
      DO i = 1, 10
         DO j = 1, 5
            Exgtab(j, i) = 0
            Grptab(j, i) = 0
         END DO
      END DO

      DO i = 1, Maxopn
         READ(cblnk6, 99001)(Opntab(j, i), j = 1, 2)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(a4, a2)
         Opntab(3, i) = 0
         Opntab(4, i) = 0
         Opntab(5, i) = 0
         Opntab(6, i) = 0
      END DO

      !       whiledo key< keynd
      50 READ(ucibf, 99002, ERR=100) hrmin
      99002 FORMAT(30X, i2, 1X, i2)
      GOTO 150
      !           error - cannot read time step of run
      100 i = 12
      CALL omstc(i, ucibf1(24))
      sgrp = 126
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      hrmin(1) = 24
      hrmin(2) = 0
      !         see if we have a keyword - test each of 3 possible fields
      150 IF (ucibf(1:8) == cexg) THEN
         !           exgroup
         IF (Outlev > 4) THEN
            !             exgrp
            sgrp = 131
            CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         END IF
         !           warning - external scratch pad is not implemented in
         !           this release of hspf
         sgrp = 1
         CALL omsg(Messu, Msgfl, sclu, sgrp, Wcount(1))
         !           check and remember details for this exgroup
         CALL newexg(exfg, Messu, Msgfl, sclu, xgrpno, infg, grpno, hrmin, Nivls, Ivllib, Runmin, &
               & Ecount, xcount, xdelt)
         exfg = 1
      ELSE IF (ucibf(5:12) == cing) THEN
         !           ingroup
         IF (Outlev > 4) THEN
            !             ingrp
            sgrp = 132
            CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         END IF
         CALL newing(infg, exfg, Messu, Msgfl, sclu, grpno, xgrpno, Outlev, hrmin, Nivls, Ivllib, &
               & Runmin, Ecount, icount, ndelt, xcount, xdelt)
         infg = 1
      ELSE
         !           test third (operation) field
         chstr = ucibf(7:12)
         kwdno = chkstr(Lkwopr, Nkwopr, chstr1, Kwdopr)
         j = 5
         optno = crinte(errint, j, ucibf1(16))
         IF ((kwdno > 0) .AND. (optno/=errint)) THEN
            !             operation
            IF (Outlev > 4) THEN
               itmp(1) = 14
               sgrp = 133
               CALL pmxtfc(Msgfl, Messu, sclu, sgrp, i1, itmp, ucibf1(7))
            END IF
            CALL newopn(chstr, optno, Messu, Msgfl, sclu, infg, exfg, Outlev, hrmin, Nivls, &
                  & Ivllib, Runmin, kwdno, mentry, Maxopn, opno, Ecount, grpno, xgrpno, &
                  & icount, xcount, ndelt, xdelt, Wcount, Opntab, Grptab, Exgtab)
            !             no keyword was recognized - check whether we have a
            !             delimiter
            !             first (exgroup) field
         ELSE IF (ucibf(1:4) == cend) THEN
            !               found a delimiter
            IF (ucibf(5:12) == cexg) THEN
               !                 end exgroup
               IF (Outlev > 4) THEN
                  WRITE(Messu, 99003)

                  !     + + + OUTPUT FORMATS + + +
                  99003 FORMAT(/, " FOUND END EXGROUP")
               END IF
               IF (exfg == 0) THEN
                  !                   error - end exgroup found but corresponding
                  !                   valid exgroup heading didn't precede it -
                  !                   command ignored
                  sgrp = 21
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  CALL endexg(infg, xcount, xgrpno, grpno, xdelt, Messu, Msgfl, sclu, Ecount, &
                        & Wcount, Exgtab, exfg)
               END IF
            ELSE
               !                 error - delimiter is invalid - ignored
               chstr = ucibf(1:12)
               CALL omstc(i12, chstr1)
               sgrp = 22
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF
         ELSE IF (ucibf(5:8) == cend) THEN
            !               check second (ingroup) field
            IF (ucibf(9:16) == cing) THEN
               !                 end ingroup
               IF (Outlev > 4) THEN
                  WRITE(Messu, 99004)
                  99004 FORMAT(/, " FOUND END INGROUP")
               END IF
               CALL ending(infg, exfg, icount, xcount, grpno, xgrpno, opno, ndelt, xdelt, Messu, &
                     & Msgfl, sclu, Outlev, Ecount, Wcount, Grptab, Exgtab)
            ELSE
               !                 error - delimiter is invalid - ignored
               chstr = ucibf(1:12)
               CALL omstc(i12, chstr1)
               sgrp = 22
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF
         ELSE
            !               error - text not recognized as valid
            !               heading or delimiter - ignored
            chstr = ucibf(1:20)
            CALL omstc(i20, chstr1)
            sgrp = 23
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF
      !         get the next record
      CALL getuci(i0, key, ucibf)
      IF (key/=keynd) GOTO 50
      !       end whiledo

      IF (infg/=0) THEN
         IF (Outlev > 4) THEN
            WRITE(Messu, 99005)
            99005 FORMAT(" GENERATED END INGROUP")
         END IF
         CALL ending(infg, exfg, icount, xcount, grpno, xgrpno, opno, ndelt, xdelt, Messu, Msgfl, &
               & sclu, Outlev, Ecount, Wcount, Grptab, Exgtab)
      END IF
      IF (exfg/=0) THEN
         IF (Outlev > 4) THEN
            WRITE(Messu, 99006)
            99006 FORMAT(" GENERATED END EXGROUP")
         END IF
         CALL endexg(infg, xcount, xgrpno, grpno, xdelt, Messu, Msgfl, sclu, Ecount, Wcount, &
               & Exgtab, exfg)
      END IF
      Nxgrps = xgrpno
      Ngrps = grpno
      Nopns = opno

      IF (Outlev > 3) THEN
         !         dump the tables
         IF (Nopns > 0) THEN
            WRITE(Messu, 99007)
            99007 FORMAT(/, " CONTENTS OF TABLES GENERATED BY SUBROUTINE SEQBLK", /)
            !           exgroup table
            WRITE(Messu, 99008)
            99008 FORMAT(/, " EXGROUP TABLE")
            WRITE(Messu, 99009)
            99009 FORMAT(/, "    EXGROUP     FIRST      LAST      TIME")
            WRITE(Messu, 99010)
            99010 FORMAT("        NO.   INGROUP   INGROUP  INTERVAL")
            WRITE(Messu, 99011)
            DO i = 1, Nxgrps
               WRITE(Messu, 99012) i, (Exgtab(j, i), j = 1, 3)
            END DO

            !           ingroup table
            WRITE(Messu, 99013)
            99013 FORMAT(/, " INGROUP TABLE")
            WRITE(Messu, 99014)
            99014 FORMAT(/, "    INGROUP     FIRST      LAST      TIME")
            WRITE(Messu, 99015)
            99015 FORMAT("        NO. OPERATION OPERATION  INTERVAL")
            WRITE(Messu, 99011)
            DO i = 1, Ngrps
               WRITE(Messu, 99012) i, (Grptab(j, i), j = 1, 3)
            END DO

            !           operation table
            WRITE(Messu, 99016)
            99016 FORMAT(/, " OPERATION TABLE")
            WRITE(Messu, 99017)
            99017 FORMAT(/, "  OPERATION       OPN   OP-TYPE             EXGROUP", "   INGROUP")
            WRITE(Messu, 99018)
            99018 FORMAT(" ", "       NO.      TYPE       NO.    OMCODE       NO.", &
                  "       NO.", /)
            DO i = 1, Nopns
               WRITE(Messu, 99019) i, (Opntab(j, i), j = 1, 6)
               99019 FORMAT(" ", i10, 4X, a4, a2, 4I10)
            END DO
         ELSE
            !           no operations processed
            WRITE(Messu, 99020)
            99020 FORMAT(/, " NO OPERATIONS PROCESSED")
         END IF
      END IF

      IF (Outlev > 0) THEN
         WRITE(Messu, 99021)
         99021 FORMAT(/, " FINISHED PROCESSING OPN SEQUENCE BLOCK", /, " ", 132("="))
      END IF
   ELSE
      !       no operation sequence block was in user's control input
      !       error - because "resume" mode is not supported in this
      !       release of hspf
      sgrp = 24
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF
   99011 FORMAT("                                   (MINS)")
   99012 FORMAT(" ", 4I10)

END SUBROUTINE seqblk


SUBROUTINE tabblk(Keyst, Keynd, Outlev, Messu, Msgfl, Maxftb, Ecount, Tabinx, Nftabs)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Locate all the tables in the ftables block and place
   !     them in the ftables index

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Maxftb
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(Maxftb, 3) :: Tabinx
   INTEGER, INTENT(INOUT) :: Nftabs

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     OUTLEV - run interpreter output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     MAXFTB - maximum number of ftables
   !     ECOUNT - count(s) of specific errors
   !     TABINX - ???
   !     NFTABS - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cend
   CHARACTER(15) :: chstr
   CHARACTER(1), DIMENSION(15) :: chstr1
   INTEGER :: clen, cont, i, i0, i1, i6, initfg, iopt, ityp, j, key, mtabs, n, numbr, openfg, &
         & openno, sclu, sgrp, tabno
   CHARACTER(6) :: kwdlib
   CHARACTER(80) :: ucibf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getend, getuci, hdmes2, omsg, omstc, omsti, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6

   mtabs = Maxftb
   sclu = 211
   !     end delimeter
   CALL getend(cend)

   IF (Keyst > 0) THEN
      !       block has been supplied, read keyword
      sgrp = 40
      clen = 8
      initfg = 1
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001) kwdlib

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a6)

      iopt = 2
      ityp = 4
      CALL hdmes2(iopt, ityp, i1)
      IF (Outlev > 0) THEN
         !         write processing message
         WRITE(Messu, 99003)

         !     + + + OUTPUT FORMATS + + +
         99003 FORMAT(/, " ", 132("="), /, " ", "PROCESSING FTABLES BLOCK")
         !           dump user's control input
         IF (Outlev > 2) CALL dumper(Keyst, Keynd, Messu)
      END IF

      !       initialize
      tabno = 0
      openfg = 0

      !       zero contents of tabinx
      DO i = 1, mtabs
         DO j = 1, 3
            Tabinx(i, j) = 0
         END DO
      END DO

      key = Keyst
      Loop_1_1: DO
         !       locate the start and end of each ftable in the ftables block
         !       whiledo key <> keynd
         CALL getuci(i0, key, ucibf)
         IF (key/=Keynd) THEN
            !           process record

            !           check whether this is the start of a new ftable
            IF (ucibf(3:8) == kwdlib) THEN
               !             ftable heading
               READ(ucibf, 99002, ERR=5) numbr
               GOTO 10
               !               error - cannot read ftable number
               5 chstr(1:15) = ucibf(1:15)
               i = 15
               CALL omstc(i, chstr1)
               sgrp = 127
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               numbr = -999
               10 IF (Outlev > 3) THEN
                  !               echo ftable heading
                  WRITE(Messu, 99004) ucibf(3:8), numbr
                  99004 FORMAT(/, " FOUND ", a6, 2X, i3)
               END IF
               IF (openfg > 0) THEN
                  !               error - expecting a delimiter, not an ftable heading
                  chstr(1:6) = ucibf(3:8)
                  CALL omstc(i6, chstr1)
                  CALL omsti(numbr)
                  chstr(1:6) = kwdlib
                  CALL omstc(i6, chstr1)
                  CALL omsti(Tabinx(openfg, 1))
                  sgrp = 41
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             check that ftable no. is unique
               IF (tabno > 0) THEN
                  IF (valno(tabno, Tabinx, numbr) > 0) THEN
                     !                 error - duplicate ftable id
                     chstr(1:6) = ucibf(3:8)
                     CALL omstc(i6, chstr1)
                     CALL omsti(numbr)
                     sgrp = 42
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  END IF
               END IF

               tabno = tabno + 1
               openfg = tabno
               IF (tabno > mtabs) THEN
                  !               error - too many ftables for table index
                  sgrp = 43
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  !               record this table
                  Tabinx(tabno, 1) = numbr
                  Tabinx(tabno, 2) = key
               END IF
               !             not an ftable heading
            ELSE IF (ucibf(3:6) == cend) THEN
               !               found a delimiter
               READ(ucibf, 99002, ERR=15) numbr
               GOTO 20
               !                 error - cannot read ftable number
               15 chstr(1:15) = ucibf(1:15)
               i = 15
               CALL omstc(i, chstr1)
               sgrp = 128
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               numbr = -999
               20 IF (Outlev > 4) THEN
                  !                 echo delimiter
                  WRITE(Messu, 99005) kwdlib, numbr
                  99005 FORMAT(" FOUND ", a6, 2X, i3)
               END IF
               IF (ucibf(7:10)/=kwdlib(1:4)) THEN
                  !                 error - unrecognized delimiter
                  chstr(1:6) = ucibf(7:12)
                  CALL omstc(i6, chstr1)
                  CALL omsti(numbr)
                  sgrp = 44
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE IF (openfg == 0) THEN
                  !                   error - not expecting a delimiter because
                  !                   there is no previous ftable heading
                  chstr(1:6) = ucibf(7:12)
                  CALL omstc(i6, chstr1)
                  CALL omsti(numbr)
                  sgrp = 45
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               ELSE
                  openno = Tabinx(openfg, 1)
                  IF (openno/=numbr) THEN
                     !                     error - delimiter doesn't match heading
                     chstr(1:6) = ucibf(7:12)
                     CALL omstc(i6, chstr1)
                     CALL omsti(numbr)
                     chstr(1:6) = kwdlib
                     CALL omstc(i6, chstr1)
                     CALL omsti(openno)
                     sgrp = 46
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  ELSE
                     !                     ok - record the delimiter
                     Tabinx(openfg, 3) = key
                  END IF
               END IF
               !               ftable, whichever it was, will be marked "closed"
               openfg = 0
               !               not an ftable heading or delimiter - keep going

            END IF
         END IF
         IF (key == Keynd) THEN
            !       end whiledo

            Nftabs = tabno
            IF (openfg > 0) THEN
               !         error - end of block encountered before end of last ftable
               chstr(1:6) = kwdlib
               CALL omstc(i6, chstr1)
               CALL omsti(Tabinx(openfg, 1))
               sgrp = 47
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF

            IF (Outlev > 3) THEN
               IF (Nftabs > 0) THEN
                  !           write out contents of table index
                  !           heading
                  WRITE(Messu, 99006) kwdlib
                  99006 FORMAT(/, " ", a6, "   INDEX")
                  WRITE(Messu, 99007)
                  99007 FORMAT(/, "      TABNO     TABID    TABKST    TABKND", /)
                  DO n = 1, Nftabs
                     WRITE(Messu, 99008) n, Tabinx(n, 1), (Tabinx(n, j) - 1, j = 2, 3)
                     99008 FORMAT(" ", 4I10)
                  END DO
               ELSE
                  WRITE(Messu, 99009) kwdlib
                  99009 FORMAT(/, " ", a6, "   INDEX IS EMPTY")
               END IF
            END IF

            IF (Outlev > 0) THEN
               !         finished message
               WRITE(Messu, 99010)
               99010 FORMAT(/, " ", "FINISHED PROCESSING FTABLES BLOCK", /, " ", 132("="))
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       block was not supplied
      Nftabs = 0
   END IF
   99002 FORMAT(12X, i3)

END SUBROUTINE tabblk


SUBROUTINE catblk(Messu, Outlev, Msgfl, Ecount)
   USE hspf_category_state, ONLY: &
         ncat, &
         catnam, &
         cattag, &
         cattg1
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     process the category block

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     OUTLEV - run interpreter output level
   !     MSGFL  - fortran unit number of HSPF message file
   !     ECOUNT - count of errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(2) :: catid
   CHARACTER(1), DIMENSION(2) :: catid1
   INTEGER :: errflg, i, i0, i1, i2, ich, iopt, ityp, key, keynd, keyst, sclu, sgrp
   CHARACTER(16) :: lcatnm
   CHARACTER(1), DIMENSION(22) :: tbuf1
   CHARACTER(22) :: tbuff
   CHARACTER(80) :: ucibf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuff, tbuf1), (catid, catid1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getse, getuci, hdmes2, omsg, omstc, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2

   !     cluster containing error message text
   sclu = 211

   !     initialize common block
   NCat = 0
   DO i = 1, MXCAT
      CAtnam(i) = "<unknown>       "
   END DO

   !     find table in uci (type 13 from hspf.seq, grp 22, col 3
   ityp = 13
   CALL getse(ityp, i1, keyst, keynd)

   IF (keyst/=0) THEN
      iopt = 2
      CALL hdmes2(iopt, ityp, i1)
      IF (Outlev > 0) THEN
         !         processing message
         sgrp = 65
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
      END IF
      !       read past the uci heading
      key = keyst
      CALL getuci(i0, key, ucibf)
      IF (key/=keynd) THEN
         IF (Outlev > 2) THEN
            !           header
            sgrp = 66
            CALL pmxtft(Msgfl, Messu, sclu, sgrp)
         END IF
         !         loop to read categories
         20 errflg = 0
         !           process this category
         READ(ucibf, 99001, ERR=40) catid, lcatnm

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(3X, a2, 1X, a16)
         IF (Outlev > 2) THEN
            !             echo this category
            WRITE(Messu, 99002) catid, lcatnm

            !     + + + OUTPUT FORMATS + + +
            99002 FORMAT(4X, a2, 4X, a16)
         END IF

         IF (NCat > 0) THEN
            !             check for duplicate category
            i = chkstr(i2, NCat, catid1, CAttg1)
            IF (i > 0) THEN
               !               dup category id
               CALL omstc(i2, catid1)
               sgrp = 62
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               errflg = 1
            END IF
         END IF

         !           check that first character is a letter
         ich = ichar(catid1(1))
         IF (((ich < 97) .OR. (ich > 122)) .AND. ((ich < 65) .OR. (ich > 90))) THEN
            !             invalid id
            CALL omstc(i2, catid1)
            sgrp = 62
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            errflg = 1
         END IF
         IF (errflg == 0) THEN
            !             good new category
            NCat = NCat + 1
            CAtnam(NCat) = lcatnm
            CAttag(NCat) = catid
         END IF
         !           skip format error
         GOTO 60
         !             format error
         40 i = 22
         CALL omstc(i, tbuf1)
         sgrp = 63
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         !           read the next record
         60 CALL getuci(i0, key, ucibf)
         IF (key/=keynd) GOTO 20
         !         no categories in block
      ELSE IF (Outlev > 0) THEN
         !           message to that effect
         sgrp = 67
         CALL pmxtft(Msgfl, Messu, sclu, sgrp)
      END IF
      !       no category block
   ELSE IF (Outlev > 0) THEN
      !         message to that effect
      sgrp = 64
      CALL pmxtft(Msgfl, Messu, sclu, sgrp)
   END IF

   IF (Outlev > 0) THEN
      !       end processing message
      sgrp = 68
      CALL pmxtft(Msgfl, Messu, sclu, sgrp)
   END IF

END SUBROUTINE catblk


SUBROUTINE pthblk(Keyst, Keynd, Outlev, Messu, Msgfl, Ecount)
   USE hspf_pathname_state, ONLY: &
         maxpth, &
         npath, &
         dssdsn, &
         dssfl, &
         dtypi, &
         cpath, &
         dtpkwl, &
         ctype, &
         dtpkw1
   USE hspf_dss_file_state, ONLY: &
         maxdss
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read and store pathnames and their associated dsns, files, and types
   !     Check pathnames for validity, but not for presence in file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  -
   !     KEYND  -
   !     OUTLEV -
   !     MESSU  -
   !     MSGFL  -
   !     ECOUNT -

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blank
   INTEGER, SAVE :: i0, i4, i64, i8

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: chstr
   CHARACTER(1), DIMENSION(64) :: chstr1
   INTEGER :: clen, cont, i, i1, initfg, iopt, ityp, key, len, nkwds, retcod, sclu, sgrp
   CHARACTER(80) :: ucibuf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i4, i8, i64/0, 4, 8, 64/
   DATA blank/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL dumper, getuci, hdmes2, omsg, omstc, omsti, wmsgtt, zchkpn, zipc, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 211

   !     initialize common variables
   DO i = 1, MAXPTH
      CALL zipc(i64, blank, CPath(i))
      CALL zipc(i8, blank, CType(i))
   END DO

   CALL zipi(MAXPTH, i0, DSsdsn)
   CALL zipi(MAXPTH, i0, DSsfl)

   NPath = 0

   !     begin reading block

   IF (Keyst > 0) THEN
      !       block has been supplied, read from message file the keyword
      !       library for dss data types: per-aver,per-cum,inst-val,inst-cum
      nkwds = 4
      sgrp = 80
      initfg = 1
      clen = 32
      CALL wmsgtt(Msgfl, sclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001)(DTpkwl(i), i = 1, nkwds)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(4A8)

      iopt = 2
      ityp = 15
      i1 = 1
      CALL hdmes2(iopt, ityp, i1)
      IF (Outlev > 0) THEN
         WRITE(Messu, 99003)

         !     + + + OUTPUT FORMATS + + +
         99003 FORMAT(/, " ", 132("="), /, " ", "PROCESSING PATHNAMES BLOCK")
      END IF

      !         dump user's control input
      IF (Outlev > 2) CALL dumper(Keyst, Keynd, Messu)

      key = Keyst
      Loop_1_1: DO
         !       whiledo key <> keynd
         CALL getuci(i0, key, ucibuf)
         IF (key/=Keynd) THEN
            !           read a pathname
            NPath = NPath + 1
            IF (NPath <= MAXPTH) THEN
               !             process name
               READ(ucibuf, 99002, ERR=5) DSsdsn(NPath), DSsfl(NPath), CType(NPath), CPath(NPath)
               99002 FORMAT(i4, i2, 1X, a8, 1X, a64)
               GOTO 10
               !               error - cannot read integers correctly
               5 chstr(1:6) = ucibuf(1:6)
               i = 6
               CALL omstc(i, chstr1(1))
               sgrp = 129
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               DSsdsn(NPath) = 99999
               DSsfl(NPath) = 0

               !             check if dss file number is legal
               10 IF ((DSsfl(NPath) <= 0) .OR. (DSsfl(NPath) > MAXDSS)) THEN
                  !               error - dss file number is out of range
                  CALL omsti(DSsdsn(NPath))
                  WRITE(chstr, 99004) CPath(NPath)
                  CALL omstc(i64, chstr1)
                  CALL omsti(DSsfl(NPath))
                  CALL omsti(MAXDSS)
                  sgrp = 81
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             check type for validity
               chstr(1:8) = CType(NPath)
               DTypi(NPath) = chkstr(i8, i4, chstr1, DTpkw1)
               IF ((DTypi(NPath) == 0) .OR. (DTypi(NPath) == 4)) THEN
                  !               error - unrecognized dss data type
                  CALL omsti(DSsdsn(NPath))
                  chstr(1:8) = CType(NPath)
                  CALL omstc(i8, chstr1)
                  chstr(1:8) = DTpkwl(1)
                  CALL omstc(i8, chstr1)
                  chstr(1:8) = DTpkwl(2)
                  CALL omstc(i8, chstr1)
                  chstr(1:8) = DTpkwl(3)
                  CALL omstc(i8, chstr1)
                  chstr(1:8) = DTpkwl(4)
                  CALL omstc(i8, chstr1)
                  sgrp = 82
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             check pathname for validity
               len = lenstr(i64, CPath(NPath))
               CALL zchkpn(CPath(NPath), len, retcod)
               IF (retcod/=0) THEN
                  !               error - invalid pathname
                  CALL omsti(DSsdsn(NPath))
                  WRITE(chstr, 99004) CPath(NPath)
                  CALL omstc(i64, chstr1)
                  sgrp = 83
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             check for repetition
               retcod = 0
               DO i = 1, NPath - 1
                  IF (DSsdsn(NPath) == DSsdsn(i)) retcod = i
                  IF ((CPath(i) == CPath(NPath)) .AND. (DSsfl(i) == DSsfl(NPath))) THEN
                     !                 error - data record referred by multiple dsns
                     CALL omsti(DSsfl(NPath))
                     WRITE(chstr, 99004) CPath(NPath)
                     CALL omstc(i64, chstr1)
                     CALL omsti(DSsdsn(i))
                     CALL omsti(DSsdsn(NPath))
                     sgrp = 84
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  END IF
               END DO
               IF (retcod > 0) THEN
                  !               error - dsn refers to multiple data records
                  CALL omsti(DSsdsn(retcod))
                  sgrp = 85
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            ELSE
               !             error - too many pathnames
               CALL omsti(MAXPTH)
               sgrp = 86
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF
         END IF
         IF (key == Keynd) THEN
            !       end whiledo

            IF (Outlev > 0) THEN
               !         finished pathnames block
               WRITE(Messu, 99005)
               99005 FORMAT(/, " FINISHED PROCESSING PATHNAMES BLOCK", /, " ", 132("="))
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF
   99004 FORMAT(a64)

END SUBROUTINE pthblk
