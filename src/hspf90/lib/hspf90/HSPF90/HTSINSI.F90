SUBROUTINE alloc(Pgpkey, Grpst, Grpnd, Runwid)
   USE hspf_crintp_storage, ONLY: &
         avfg => crinv3_avfg, &
         ecount => crinv3_ecount, &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opno => crinv3_opno, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev, &
         relfg => crinv3_relfg
   USE hspf_crintp_parameters, ONLY: mxrow
   USE hspf_run_interpreter_character_state
   USE hspf_scratch_state, ONLY: &
         scrsiz
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Allocate rows in the inpad and generate tsget/tsput instructions

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Pgpkey
   INTEGER, INTENT(IN) :: Grpst
   INTEGER, INTENT(IN) :: Grpnd
   INTEGER, INTENT(IN) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PGPKEY - ???
   !     GRPST  - ???
   !     GRPND  - ???
   !     RUNWID - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: grp, i0, i1, j, maxrow, messu, mrow, msgfl, opnd, opst, osvrec, osvsz, padvo, &
         & rowlen, tsgkst, tspkst, width, wknd, wkst

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL relese, source, target

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   messu = FIle(1)
   msgfl = FIle(15)

   IF (OUtlev > 4) THEN
      !       allocating message
      WRITE(messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ALLOCATING INPAD ROWS AND GENERATING PRIMITIVE ", &
            "TSGET/TSPUT INSTRUCTIONS")
   END IF

   !     maximum possible no. of rows in inpad
   mrow = MXROW

   !     ingrp loop
   DO grp = Grpst, Grpnd
      !       initialize
      DO j = 1, mrow
         AVfg(j) = 1
         RElfg(j) = 0
      END DO
      maxrow = 0

      !       initialize osv size to space taken by tsget/tsput
      !       instructions - 1000 r4 words
      osvsz = 1000

      !       operation loop
      opst = GRptab(1, grp)
      opnd = GRptab(2, grp)

      DO OPno = opst, opnd
         !         tsgkst is key at which first primitive tsget instruction
         !         will be written, if there are any
         tsgkst = Pgpkey + 1

         !         consider this operation as a target in network block
         wkst = OPntab(13, OPno)
         wknd = OPntab(14, OPno)

         CALL target(i0, wkst, wknd, mrow, messu, msgfl, EXtkw1, Runwid, Pgpkey, AVfg, ECount, &
               & maxrow, RElfg)

         !         consider operation as a target in ext sources block
         wkst = OPntab(9, OPno)
         wknd = OPntab(10, OPno)

         CALL target(i1, wkst, wknd, mrow, messu, msgfl, EXtkw1, Runwid, Pgpkey, AVfg, ECount, &
               & maxrow, RElfg)

         !           release rows occupied by inputs to this operation,
         !           so they can be reused by outputs, as long as no
         !           conditional special actions prevent release
         IF ((Runwid == 0) .AND. (maxrow > 0)) CALL relese(maxrow, RElfg, AVfg)

         IF (Pgpkey >= tsgkst) THEN
            !           some primitive instructions were written
            OPntab(17, OPno) = tsgkst
            OPntab(18, OPno) = Pgpkey
         END IF

         !         consider this operation as a source in the ext targets block
         tspkst = Pgpkey + 1
         wkst = OPntab(15, OPno)
         wknd = OPntab(16, OPno)

         CALL source(i1, wkst, wknd, mrow, messu, msgfl, EXtkw1, Pgpkey, AVfg, ECount, maxrow, &
               & RElfg)

         !         consider this operation as a source in the network block
         wkst = OPntab(11, OPno)
         wknd = OPntab(12, OPno)

         CALL source(i0, wkst, wknd, mrow, messu, msgfl, EXtkw1, Pgpkey, AVfg, ECount, maxrow, &
               & RElfg)

         !           release rows, as long as no
         !           conditional special actions prevent release
         IF ((Runwid == 0) .AND. (maxrow > 0)) CALL relese(maxrow, RElfg, AVfg)

         IF (Pgpkey >= tspkst) THEN
            !           some primitive tsput instructions were written
            OPntab(19, OPno) = tspkst
            OPntab(20, OPno) = Pgpkey
         END IF

         !         find space occupied by osv for this operation
         osvrec = OPntab(8, OPno) - OPntab(7, OPno) + 1

         !         update space required by osv's in this ingrp
         osvsz = max0(osvsz, osvrec * 500)

      END DO

      !       inpad virtual origin
      padvo = osvsz

      !       calculate inpad row width - no. of r4 values
      IF (maxrow > 0) THEN
         rowlen = (SCRSIZ - padvo) / maxrow
         width = rowlen - 1
      ELSE
         !         undefined
         width = -999
      END IF

      GRptab(4, grp) = padvo
      GRptab(5, grp) = width
      IF (OUtlev > 2) THEN
         !         tell about the pad
         WRITE(messu, 99002) grp, osvsz, width, maxrow, Runwid
         99002 FORMAT(/, " INGROUP NO.", i3, "    OSVSZ=", i5, "    INPAD WIDTH=", i6, &
               " INTERVALS", &
               &"    MAXROW=", i5, "  RUNWID=", i5)
      END IF

   END DO

   IF (OUtlev > 4) THEN
      !       done message
      WRITE(messu, 99003)
      99003 FORMAT(/, " FINISHED ALLOCATING INPAD ROWS AND GENERATING ", &
            "TSGET/TSPUT INSTRUCTIONS")
   END IF

END SUBROUTINE alloc


SUBROUTINE chain(Opst, Opnd, Wkst, Wknd, Srtcol, Rescol, St, Nd, Maxopn, Opntab, Wkstch, Wkndch)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Sort records wkst thru wknd in workfl in opn sequence order.
   !     the sort is made on values in field srtcol and the result is
   !     stored in field rescol.  the keys to the records at which
   !     entries for each operation start and end are stored in columns
   !     st and nd of opntab

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Srtcol
   INTEGER, INTENT(IN) :: Rescol
   INTEGER, INTENT(IN) :: St
   INTEGER, INTENT(IN) :: Nd
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(INOUT), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(OUT) :: Wkstch
   INTEGER, INTENT(OUT) :: Wkndch

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPST   - ???
   !     OPND   - ???
   !     WKST   - ???
   !     WKND   - ???
   !     SRTCOL - ???
   !     RESCOL - ???
   !     ST     - ???
   !     ND     - ???
   !     MAXOPN - ???
   !     OPNTAB - ???
   !     WKSTCH - ???
   !     WKNDCH - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j, len, mxky, opno, prevky, prevop, rwfg, wkey
   INTEGER, DIMENSION(50) :: rec1, rec2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize keys for start and end of chain
   Wkstch = 0
   Wkndch = 0
   len = 50

   prevop = 0
   !     loop thru operations
   DO opno = Opst, Opnd
      !       loop thru workfile records
      DO wkey = Wkst, Wknd
         rwfg = 0
         mxky = 0
         CALL workio(rwfg, len, wkey, rec2, mxky)
         IF (rec2(Srtcol) == opno) THEN
            !           this is the next entry
            IF (opno/=prevop) THEN
               !             operation has changed - keep the starting key
               Opntab(St, opno) = wkey

               IF (prevop > 0) THEN
                  !               keep ending key for previous operation
                  Opntab(Nd, prevop) = prevky
               ELSE
                  !               keep key to start of chain
                  Wkstch = wkey
               END IF
            END IF

            IF (prevop > 0) THEN
               !             record the previous entry, with chaining information
               rec1(Rescol) = wkey
               rwfg = 1
               mxky = 0
               CALL workio(rwfg, len, prevky, rec1, mxky)
            END IF

            !           "present" data now become "previous" data
            DO j = 1, 50
               rec1(j) = rec2(j)
            END DO
            prevop = opno
            prevky = wkey
         END IF
      END DO
   END DO

   IF (prevop > 0) THEN
      !       keep key for the last entry
      Opntab(Nd, prevop) = prevky
      !       keep key to end of chain
      Wkndch = prevky
   END IF

END SUBROUTINE chain


SUBROUTINE change(Extsfg, Sdt, Stknd, Sttrn, Stkey, Row, Seqcol, Rescol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Change any subsequent appearances of a source or target to refer
   !     to a given inpad row.  if we are dealing with an external source
   !     (extsfg= 1), also change sdelt, stkind, and sttran.  the entries
   !     are processed according to value in field SEQCOL, starting at
   !     record STKEY

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Extsfg
   INTEGER, INTENT(IN) :: Sdt
   INTEGER, INTENT(IN) :: Stknd
   INTEGER, INTENT(IN) :: Sttrn
   INTEGER, INTENT(IN) :: Stkey
   INTEGER, INTENT(IN) :: Row
   INTEGER, INTENT(IN) :: Seqcol
   INTEGER, INTENT(IN) :: Rescol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXTSFG - ???
   !     SDT    - ???
   !     STKND  - ???
   !     STTRN  - ???
   !     STKEY  - ???
   !     ROW    - ???
   !     SEQCOL - ???
   !     RESCOL - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: key, len, mxky, rwfg
   INTEGER, DIMENSION(50) :: rec

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Stkey/=0) THEN
      len = 50
      key = Stkey
      Loop_1_1: DO

         !       whiledo key not= 0
         rwfg = 0
         mxky = 0
         CALL workio(rwfg, len, key, rec, mxky)
         !         change field to refer to given row
         rec(Rescol) = Row

         IF (Extsfg == 1) THEN
            !           also change stkind and sttran
            rec(4) = Sdt
            rec(23) = Stknd
            rec(24) = Sttrn
         END IF

         rwfg = 1
         mxky = 0
         CALL workio(rwfg, len, key, rec, mxky)
         key = rec(Seqcol)
         !         loop back when more to do
         IF (key == 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE change


SUBROUTINE osvfpt(Grpst, Grpnd)
   USE hspf_crintp_storage, ONLY: &
         file => crinv3_file, &
         grptab => crinv3_grptab, &
         opno => crinv3_opno, &
         opntab => crinv3_opntab, &
         outlev => crinv3_outlev
   USE hspf_crintp_parameters, ONLY: maxopn
   USE hspf_run_interpreter_character_state
   USE hspf_scratch_cmosv, ONLY: maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Assign values to the flag-pointers for the time series in each
   !     operation in this exgrp

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Grpst
   INTEGER, INTENT(IN) :: Grpnd

   !  + + + ARGUMENT DEFINITIONS + + +
   !     GRPST  - ???
   !     GRPND  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3,OSV + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: grp, i, i1, i2, i3, i4, keynd, keyst, messu, opnd, opst, padvo, width, wknd, wkst1, &
         & wkst2, wkst3, wkst4

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getosv, osvpro, putosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   messu = FIle(1)

   !     ingrp loop
   DO grp = Grpst, Grpnd
      opst = GRptab(1, grp)
      opnd = GRptab(2, grp)
      padvo = GRptab(4, grp)
      width = GRptab(5, grp)

      DO OPno = opst, opnd
         !         read in the osv for this operation
         keyst = OPntab(7, OPno)
         keynd = OPntab(8, OPno)
         CALL getosv(keyst, keynd, MAXOSV, OSv)

         IF (OUtlev > 2) THEN
            !           timeseries used message
            WRITE(messu, 99001)(OPntab(i, OPno), i = 1, 3)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(//, " ", 132("+"), //, " TIMESERIES USED BY OPERATION", 3X, a4, a2, 2X, i3)
         END IF

         !         process input time series
         wkst1 = OPntab(9, OPno)
         wkst2 = OPntab(13, OPno)

         IF (OUtlev > 2 .AND. (wkst1 > 0 .OR. wkst2 > 0)) THEN
            !           input timeseries
            WRITE(messu, 99002)
            99002 FORMAT(/, "   INPUT TIMESERIES")
         END IF

         IF (wkst1 > 0) THEN
            !           from external sources
            IF (OUtlev > 2) THEN
               !             message
               WRITE(messu, 99003)
               99003 FORMAT(/, "     FROM EXTERNAL SOURCES", /, &
                     &"     TYPE      #  INTERVAL   TRN STR    ", &
                     &"     MFACT    GROUP   MEMBER  S1  S2   ", /)
            END IF

            wknd = OPntab(10, OPno)
            i1 = 41
            i2 = 44
            i3 = 37
            i4 = 1

            CALL osvpro(wkst1, wknd, i1, i2, i3, i4, padvo, width, messu, OUtlev, TRnkwl, MAXOPN, &
                  & OPntab, MAXOSV, OSv)
         END IF

         !         process input time series, from network block
         IF (wkst2 > 0) THEN
            !           from other operations
            IF (OUtlev > 2) THEN
               !             message
               WRITE(messu, 99004)
               99004 FORMAT(/, "     FROM OTHER OPERATIONS(NETWORK)", /, &
                     &"     TYPE      # GROUP   MEMBER  S1  S2 ", &
                     &"     MFACT    GROUP   MEMBER  S1  S2   ", /)
            END IF

            wknd = OPntab(14, OPno)
            i1 = 41
            i2 = 44
            i3 = 37
            i4 = 2

            CALL osvpro(wkst2, wknd, i1, i2, i3, i4, padvo, width, messu, OUtlev, TRnkwl, MAXOPN, &
                  & OPntab, MAXOSV, OSv)
         END IF

         !         enhancement to check for missing required input timeseries
         !         will go here

         !         process output time series
         wkst3 = OPntab(11, OPno)
         wkst4 = OPntab(15, OPno)

         IF (OUtlev > 2 .AND. (wkst3 > 0 .OR. wkst4 > 0)) THEN
            !           output timeseries
            WRITE(messu, 99005)
            99005 FORMAT(/, "   OUTPUT TIMESERIES")
         END IF

         IF (wkst3 > 0) THEN
            !           from operations
            IF (OUtlev > 2) THEN
               !             message
               WRITE(messu, 99006)
               99006 FORMAT(/, "     TO OTHER OPERATIONS(NETWORK)", /, &
                     &"     GROUP   MEMBER  S1  S2        MFACT", &
                     &"  TYPE      # GROUP   MEMBER  S1  S2   ", /)
            END IF

            wknd = OPntab(12, OPno)
            i1 = 15
            i2 = 18
            i3 = 11
            i4 = 3

            CALL osvpro(wkst3, wknd, i1, i2, i3, i4, padvo, width, messu, OUtlev, TRnkwl, MAXOPN, &
                  & OPntab, MAXOSV, OSv)
         END IF

         IF (wkst4 > 0) THEN
            !           from ext targets
            IF (OUtlev > 2) THEN
               WRITE(messu, 99007)
               99007 FORMAT(/, "     TO EXTERNAL TARGETS", /, &
                     &"     GROUP   MEMBER  S1  S2        MFACT", &
                     &"   TRN STR  TYPE      #  INTERVAL      ", /)
            END IF

            !           process output time series from the ext targets block
            wknd = OPntab(16, OPno)
            i1 = 15
            i2 = 18
            i3 = 11
            i4 = 4

            CALL osvpro(wkst4, wknd, i1, i2, i3, i4, padvo, width, messu, OUtlev, TRnkwl, MAXOPN, &
                  & OPntab, MAXOSV, OSv)
         END IF

         !         write the osv out to osvfl
         CALL putosv(keyst, keynd, MAXOSV, OSv)

      END DO
   END DO

END SUBROUTINE osvfpt


SUBROUTINE osvpro(Wkst, Wknd, Srtcol, Rowcol, Subcol, Typ, Padvo, Width, Messu, Outlev, Trnkwl, &
      & Maxopn, Opntab, Maxosv, Osv)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a group of records from workfl, converting inpad row
   !     assignments to osv flag-pointer values.  wkst and wknd are the
   !     starting and ending keys for the search.  srtcol is the field
   !     containing the key to the next entry in workfl, field rowcol
   !     contains the inpad row and field subcol contains the location
   !     of the flag-ptr in the osv

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Srtcol
   INTEGER, INTENT(IN) :: Rowcol
   INTEGER, INTENT(IN) :: Subcol
   INTEGER, INTENT(IN) :: Typ
   INTEGER, INTENT(IN) :: Padvo
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   CHARACTER(4), INTENT(IN), DIMENSION(8) :: Trnkwl
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(OUT), DIMENSION(Maxosv) :: Osv

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WKST   - ???
   !     WKND   - ???
   !     SRTCOL - ???
   !     ROWCOL - ???
   !     SUBCOL - ???
   !     TYP    - ???
   !     PADVO  - ???
   !     WIDTH  - inpad width
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     OUTLEV - run interpreter output level
   !     TRNKWL - ???
   !     MAXOPN - ???
   !     OPNTAB - ???
   !     MAXOSV - ???
   !     OSV    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: aorig, frac, omfact, tsmult
   INTEGER :: i, j, len, mxky, newkey, osvsub, row, rowlen, rwfg, trnind, wkey
   INTEGER, DIMENSION(50) :: rec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rec(21), aorig), (rec(22), frac), (rec(45), tsmult)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL workio

   !     + + + HISTORY + + +
   !     12/7/2004 jlk&pbd - added suppemental frac for MFACT change during
   !         execution

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   len = 50
   rwfg = 0
   rowlen = Width + 1
   !     there are entries in workfl for this operation
   newkey = Wkst
   Loop_1_1: DO

      !     dountil wkey= wknd
      wkey = newkey
      mxky = 0
      CALL workio(rwfg, len, wkey, rec, mxky)
      newkey = rec(Srtcol)
      row = rec(Rowcol)

      IF (Outlev > 2) THEN
         !         WRITE (MESSU,*) "OSVPRO:AORIG,FRAC,TSMULT",AORIG,FRAC,TSMULT
         IF (abs(frac - 1.0) < 1.0E-10) THEN
            omfact = aorig
         ELSE
            omfact = aorig * frac / tsmult
         END IF
         IF (Typ == 1) THEN
            IF (rec(3) < 0) rec(3) = -rec(3)
            trnind = rec(20)
            WRITE(Messu, 99001)(rec(i), i = 1, 3), rec(19), Trnkwl(trnind), omfact, &
                  & (rec(i), i = 31, 36)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(5X, a4, a2, 1X, i4, 5X, i5, 6X, a4, 4X, 1PE10.3, 4X, a4, a2, 2X, a4, a2, &
                  & 2(1X, i3))
         ELSE IF (Typ == 2) THEN
            j = rec(3)
            WRITE(Messu, 99002)(rec(i), i = 1, 2), Opntab(3, j), (rec(i), i = 5, 10), omfact, &
                  & (rec(i), i = 31, 36)
            99002 FORMAT(5X, a4, a2, 1X, i4, 1X, a4, a2, 2X, a4, a2, 2(1X, i3), 1X, 1PE10.3, 4X, a4&
                  , a2, &
                  & 2X, a4, a2, 2(1X, i3))
         ELSE IF (Typ == 3) THEN
            j = rec(29)
            WRITE(Messu, 99003)(rec(i), i = 5, 10), omfact, (rec(i), i = 27, 28), Opntab(3, j), &
                  & (rec(i), i = 31, 36)
            99003 FORMAT(5X, a4, a2, 2X, a4, a2, 2(1X, i3), 3X, 1PE10.3, 2X, a4, a2, 1X, i4, 1X, a4&
                  , a2, &
                  & 2X, a4, a2, 2(1X, i3))
         ELSE IF (Typ == 4) THEN
            IF (rec(29) < 0) rec(29) = -rec(29)
            trnind = rec(24)
            WRITE(Messu, 99004)(rec(i), i = 5, 10), omfact, Trnkwl(trnind), (rec(i), i = 27, 30)
            99004 FORMAT(5X, a4, a2, 2X, a4, a2, 2(1X, i3), 3X, 1PE10.3, 6X, a4, 2X, a4, a2, 1X, i4&
                  , 5X, &
                  & i5)
         END IF
      END IF

      IF (row > 0) THEN
         !         a row was allocated
         osvsub = rec(Subcol)
         Osv(osvsub) = Padvo + (row - 1) * rowlen
      END IF

      IF (wkey == Wknd) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE osvpro


SUBROUTINE relese(Maxrow, Relfg, Avfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Release all rows flagged for release

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Maxrow
   INTEGER, INTENT(INOUT), DIMENSION(Maxrow) :: Relfg
   INTEGER, INTENT(OUT), DIMENSION(Maxrow) :: Avfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MAXROW - ???
   !     RELFG  - ???
   !     AVFG   - flag indicating whether or not each IMPAD row is available

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO nr = 1, Maxrow
      IF (Relfg(nr) == 1) THEN
         Avfg(nr) = 1
         Relfg(nr) = 0
      END IF
   END DO

END SUBROUTINE relese


FUNCTION row(Mrow, Messu, Msgfl, Avfg, Ecount, Maxrow)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the number of the first available row in the inpad
   !     (or expad).  return this value and mark the row "unavailable".
   !     if applicable, update the flag which indicates the maximum
   !     number of rows occupied at one time.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Mrow
   INTEGER :: Messu
   INTEGER :: Msgfl
   INTEGER, INTENT(INOUT), DIMENSION(Mrow) :: Avfg
   INTEGER :: Ecount
   INTEGER, INTENT(INOUT) :: Maxrow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MROW   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     AVFG   - flag indicating whether or not each IMPAD row is available
   !     ECOUNT - count(s) of specific errors
   !     MAXROW - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +
   INTEGER :: row

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   row = 0
   sclu = 207
   Loop_1_1: DO
      !     dountil row= mrow or avfg(row)= 1
      row = row + 1
      IF (row == Mrow .OR. Avfg(row) == 1) THEN

         IF (row == Mrow .AND. Avfg(row) == 0) THEN
            !       error - no rows are available
            CALL omsti(Mrow)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)

         END IF

         !     mark row unavailable
         Avfg(row) = 0
         IF (row > Maxrow) Maxrow = row
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END FUNCTION row


SUBROUTINE same(Extsfg, Seqcol, Rescol, Chk1, Chk2, Wkst1, Wknd1, Wkst2, Wknd2, Messu, Msgfl, &
      & Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Consider records wkst1 thru wknd1 and wkst2 thru wknd2 in
   !     workfl.  chain all occurrences of the same value in fields chk1
   !     and chk2 (for external sources also check fields 27 and 28 -
   !     stkind/sttran).  consider entries in order indicated by value
   !     in field seqcol, put result in column rescol.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Extsfg
   INTEGER, INTENT(IN) :: Seqcol
   INTEGER, INTENT(IN) :: Rescol
   INTEGER, INTENT(IN) :: Chk1
   INTEGER, INTENT(IN) :: Chk2
   INTEGER, INTENT(IN) :: Wkst1
   INTEGER, INTENT(IN) :: Wknd1
   INTEGER, INTENT(IN) :: Wkst2
   INTEGER, INTENT(IN) :: Wknd2
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXTSFG - ???
   !     SEQCOL - ???
   !     RESCOL - ???
   !     CHK1   - ???
   !     CHK2   - ???
   !     WKST1  - ???
   !     WKND1  - ???
   !     WKST2  - ???
   !     WKND2  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - ftn unit no. for hspf messages
   !     ECOUNT - count(s) of specific errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), SAVE :: cseq, ctss

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chkkey, dumkey, findfg, i4, ix, len, mxky, nxtky1, nxtky2, rwfg, sclu, sgrp, wkey, &
         & wlst
   CHARACTER(4) :: ctmp1, ctmp2
   INTEGER, DIMENSION(50) :: rec1, rec2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ctss, cseq/"TSS ", "SEQ "/

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 207
   len = 50
   i4 = 4

   IF (Wkst1 > 0) THEN
      !       first range is not null
      wkey = Wkst1

      IF (Wkst2 > 0) THEN
         !         2nd range not null
         wlst = Wknd2
      ELSE
         !         2nd range null
         wlst = Wknd1
      END IF
   ELSE IF (Wkst2 == 0) THEN
      !       both null
      wkey = 0
      wlst = 0
   ELSE
      !       neither null
      wkey = Wkst2
      wlst = Wknd2
   END IF

   !     whiledo wkey not= wlst
   DO WHILE (wkey/=wlst)
      rwfg = 0
      mxky = 0
      CALL workio(rwfg, len, wkey, rec1, mxky)
      !       find key of next record to be considered
      IF (wkey/=Wknd1) THEN
         nxtky1 = rec1(Seqcol)
      ELSE
         nxtky1 = Wkst2
      END IF

      !       initialize search "state" variables
      findfg = 0
      dumkey = wkey
      nxtky2 = nxtky1

      !       search for record with matching value
      !       whiledo findfg= 0 and dumkey not= wlst
      DO WHILE (findfg == 0 .AND. dumkey/=wlst)
         !         get key of next record, the one to be checked
         chkkey = nxtky2
         rwfg = 0
         mxky = 0
         CALL workio(rwfg, len, chkkey, rec2, mxky)
         IF (rec2(Chk1) == rec1(Chk1) .AND. rec2(Chk2) == rec1(Chk2)) THEN
            !           same time series
            IF (Extsfg/=1) THEN

               IF (Extsfg == -1) THEN
                  WRITE(ctmp1, 99001) rec1(27)
                  WRITE(ctmp2, 99001) rec2(27)
                  IF (ctmp1 == ctss .AND. ctmp2 == ctss) THEN
                     !                 whoops- can't have multiple sources for one tss target
                     CALL omstc(i4, ctss)
                     CALL omsti(rec1(Chk1))
                     sgrp = 3
                     CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
                  END IF
               END IF

               findfg = 1
            ELSE
               WRITE(ctmp1, 99001) rec1(1)
               WRITE(ctmp2, 99001) rec2(1)
               IF (ctmp1 == cseq .AND. ctmp2 == cseq) THEN
                  !               whoops - can't have one seq source going to 2 targets
                  ix = iabs(rec1(Chk1))
                  CALL omstc(i4, cseq)
                  CALL omsti(ix)
                  sgrp = 2
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF

               !             stkind/sttran/svol must also match
               !               yes
               IF (rec2(23) == rec1(23) .AND. rec2(24) == rec1(24) .AND. rec2(1) == rec1(1)) THEN
                  findfg = 1
               END IF
            END IF
         END IF

         !         get the key of the next record to be checked
         IF (chkkey/=Wknd1) THEN
            nxtky2 = rec2(Seqcol)
         ELSE
            nxtky2 = Wkst2
         END IF
         dumkey = chkkey
      END DO

      IF (findfg/=1) THEN
         rec1(Rescol) = 0
      ELSE
         !         match was found
         rec1(Rescol) = chkkey
      END IF

      rwfg = 1
      mxky = 0
      CALL workio(rwfg, len, wkey, rec1, mxky)
      wkey = nxtky1
   END DO

   IF (wlst/=0) THEN
      !       last entry needs to be processed
      rwfg = 0
      mxky = 0
      CALL workio(rwfg, len, wlst, rec1, mxky)
      rec1(Rescol) = 0
      rwfg = 1
      mxky = 0
      CALL workio(rwfg, len, wlst, rec1, mxky)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE same


SUBROUTINE source(Exttfg, Wkst, Wknd, Mrow, Messu, Msgfl, Extkw1, Prpkey, Avfg, Ecount, Maxrow, &
      & Relfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process entries from the network or ext targets block,
   !     considering operation as a source

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Exttfg
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Mrow
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   CHARACTER(1), INTENT(IN), DIMENSION(16) :: Extkw1
   INTEGER, INTENT(INOUT) :: Prpkey
   INTEGER, INTENT(INOUT), DIMENSION(Mrow) :: Avfg
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Maxrow
   INTEGER, INTENT(OUT), DIMENSION(Mrow) :: Relfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXTTFG - ???
   !     TSPUTF - ???
   !     WKST   - ???
   !     WKND   - ???
   !     MROW   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     EXTKW1 - ???
   !     PRPKEY - ???
   !     AVFG   - flag indicating whether or not each IMPAD row is available
   !     ECOUNT - count(s) of specific errors
   !     MAXROW - ???
   !     RELFG  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, aorig, b, frac, tsmult
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i, i0, i17, i18, i2, i4, kwdno, len, mxky, newkey, rwfg, samdcd, schain, sdelt, &
         & sfrc, sgapcd, snum, soffst, srow, ssnxt, stkind, stnxt, sttran, tamdcd, tchain, &
         & tdelt, tfrc, tgapcd, tnum, toffst, trow, tsnxt, ttnxt, wkey
   INTEGER, DIMENSION(50) :: rec
   INTEGER, DIMENSION(2) :: sgrpn, smemn, smemsb, svol, tgrpn, tmemn, tmemsb, tvol
   INTEGER, DIMENSION(22) :: sinf, tinf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)
   EQUIVALENCE(rec(1), sinf(1)), (rec(1), svol(1)), (rec(3), snum), (rec(4), sdelt), &
         & (rec(5), sgrpn(1)), (rec(7), smemn(1)), (rec(9), smemsb(1)), (rec(11), soffst), &
         & (rec(12), samdcd), (rec(13), sgapcd), (rec(14), sfrc), (rec(15), schain), &
         & (rec(16), stnxt), (rec(17), ssnxt), (rec(18), srow), (rec(23), stkind), &
         & (rec(24), sttran), (rec(25), a), (rec(26), b)
   EQUIVALENCE(rec(21), aorig), (rec(22), frac), (rec(45), tsmult)

   EQUIVALENCE(rec(27), tinf(1)), (rec(27), tvol(1)), (rec(29), tnum), (rec(30), tdelt), &
         & (rec(31), tgrpn(1)), (rec(33), tmemn(1)), (rec(35), tmemsb(1)), (rec(37), toffst), &
         & (rec(38), tamdcd), (rec(39), tgapcd), (rec(40), tfrc), (rec(41), tchain), &
         & (rec(42), ttnxt), (rec(43), tsnxt), (rec(44), trow)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, row

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL change, tsins, workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i2 = 2
   i4 = 4
   i17 = 17
   i18 = 18
   rwfg = 0
   len = 50
   IF (Wkst > 0) THEN
      !       there are entries for this operation
      newkey = Wkst
      Loop_1_1: DO
         !       dountil wkey= wknd
         wkey = newkey
         mxky = 0

         CALL workio(rwfg, len, wkey, rec, mxky)
         IF (srow == 0) THEN
            !           this source does not yet have a row
            srow = row(Mrow, Messu, Msgfl, Avfg, Ecount, Maxrow)

            !           change this and any subsequent references to this
            !           source (in ext targets and network blocks) to refer to
            !           this row
            CALL change(i0, i0, i0, i0, wkey, srow, i17, i18)

         END IF

         IF (Exttfg == 1) THEN
            !           ext targets block
            !           volume is 1 for tss and seq, 2 for wdms and dss
            i = 1
            !           search last two keywords
            WRITE(chstr, 99001) tvol(1)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(a4)
            chstr1(4) = " "
            kwdno = chkstr(i4, i2, chstr1, Extkw1(9))
            !             wdm or dss
            IF (kwdno/=0) i = 2
            !           AORIG is set in PAIRS to WORKFL address 21
            !           FRAC needs to be added for secondary update during run
            CALL tsins(i, tnum, tdelt, srow, toffst, stkind, sttran, i0, a, b, tmemsb, tamdcd, &
                  & tgapcd, tfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, tvol, tnum, &
                  & tgrpn, tmemn, tmemsb, Prpkey)

            !           flag the row for release - this instruction may be
            !           reversed when network entries are processed
            Relfg(srow) = 1

         ELSE
            !           network block - no action required
            !           don't release this row because that will be done when
            !           the last operation for which it is a source is processed
            Relfg(srow) = 0

         END IF
         newkey = schain

         IF (wkey == Wknd) EXIT Loop_1_1
      END DO Loop_1_1

   END IF

END SUBROUTINE source


SUBROUTINE target(Extsfg, Wkst, Wknd, Mrow, Messu, Msgfl, Extkw1, Runwid, Prgkey, Avfg, Ecount, &
      & Maxrow, Relfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     process entries in workfl, derived from ext sources or network
   !     block, considering operation as a target

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Extsfg
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Mrow
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   CHARACTER(1), INTENT(IN), DIMENSION(16) :: Extkw1
   INTEGER, INTENT(IN) :: Runwid
   INTEGER, INTENT(INOUT) :: Prgkey
   INTEGER, INTENT(INOUT), DIMENSION(Mrow) :: Avfg
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Maxrow
   INTEGER, INTENT(OUT), DIMENSION(Mrow) :: Relfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXTSFG - ???
   !     WKST   - ???
   !     WKND   - ???
   !     MROW   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     EXTKW1 - ???
   !     RUNWID - ???
   !     PRGKEY - ???
   !     AVFG   - flag indicating whether or not each IMPAD row is available
   !     ECOUNT - count(s) of specific errors
   !     MAXROW - ???
   !     RELFG  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, aorig, b, frac, tsmult
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i, i0, i1, i2, i2a, i2b, i3, i4, kwdno, len, mxky, newkey, rwfg, samdcd, schain, &
         & sdelt, sfrc, sgapcd, snum, soffst, srow, ssnxt, stkind, stnxt, sttran, tamdcd, &
         & tchain, tdelt, tfrc, tgapcd, tnum, toffst, trow, tsnxt, ttnxt, wkey
   INTEGER, DIMENSION(50) :: rec
   INTEGER, DIMENSION(2) :: sgrpn, smemn, smemsb, svol, tgrpn, tmemn, tmemsb, tvol
   INTEGER, DIMENSION(22) :: sinf, tinf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)
   EQUIVALENCE(rec(1), sinf(1)), (rec(1), svol(1)), (rec(3), snum), (rec(4), sdelt), &
         & (rec(5), sgrpn(1)), (rec(7), smemn(1)), (rec(9), smemsb(1)), (rec(11), soffst), &
         & (rec(12), samdcd), (rec(13), sgapcd), (rec(14), sfrc), (rec(15), schain), &
         & (rec(16), stnxt), (rec(17), ssnxt), (rec(18), srow), (rec(23), stkind), &
         & (rec(24), sttran), (rec(25), a), (rec(26), b)
   EQUIVALENCE(rec(21), aorig), (rec(22), frac), (rec(45), tsmult)

   EQUIVALENCE(rec(27), tinf(1)), (rec(27), tvol(1)), (rec(29), tnum), (rec(30), tdelt), &
         & (rec(31), tgrpn(1)), (rec(33), tmemn(1)), (rec(35), tmemsb(1)), (rec(37), toffst), &
         & (rec(38), tamdcd), (rec(39), tgapcd), (rec(40), tfrc), (rec(41), tchain), &
         & (rec(42), ttnxt), (rec(43), tsnxt), (rec(44), trow)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, row

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL change, tsins, workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   len = 50
   rwfg = 0

   IF (Wkst > 0) THEN
      !       there are entries for this operation
      newkey = Wkst

      IF (Extsfg == 1) THEN
         Loop_1_1: DO
            !         move external sources into inpad where necessary

            !         dountil wkey= wknd
            wkey = newkey
            mxky = 0
            CALL workio(rwfg, len, wkey, rec, mxky)
            IF (srow == 0) THEN
               !             this source is not yet in the inpad
               IF ((stnxt/=0) .OR. (Runwid/=0)) THEN
                  !               it's not required again in this ingroup, with same
                  !               functional
                  !               deal with this later

                  !               allocate a row and move it in, replacing present
                  !               contents of row
                  srow = row(Mrow, Messu, Msgfl, Avfg, Ecount, Maxrow)
                  !               volume is 1 for tss and seq, 2 for wdms and dss
                  i = 1
                  !               search last two keywords
                  WRITE(chstr, 99001) svol(1)
                  chstr1(4) = " "
                  kwdno = chkstr(i4, i2, chstr1, Extkw1(9))
                  !                 wdm or dss
                  IF (kwdno/=0) i = 2
                  !               AORIG is set in PAIRS to WORKFL address 21
                  CALL tsins(i, snum, sdelt, srow, soffst, stkind, sttran, i0, 1.0, 0.0, smemsb, &
                        & samdcd, sgapcd, sfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, &
                        & tvol, tnum, tgrpn, tmemn, tmemsb, Prgkey)

                  !               change this, and other references to this source, to
                  !               reflect its new location and, possibly, form
                  IF (stkind == 3) stkind = 2
                  sttran = 1
                  i2a = 16
                  i2b = 18
                  CALL change(i1, tdelt, stkind, sttran, wkey, srow, i2a, i2b)

               END IF

            END IF
            newkey = tchain

            IF (wkey == Wknd) EXIT Loop_1_1
         END DO Loop_1_1

      END IF

      !       get sources to the target operations
      newkey = Wkst
      Loop_1_2: DO
         !       dountil wkey= wknd
         wkey = newkey
         mxky = 0
         CALL workio(rwfg, len, wkey, rec, mxky)
         IF (srow == 0) THEN
            !           source is not yet in inpad (and it's not required again
            !           in this ingroup, else it would have been moved in already)
            IF (trow == 0) THEN
               !             target doesn't have a row
               trow = row(Mrow, Messu, Msgfl, Avfg, Ecount, Maxrow)

               !             change this and any future references to this target
               !             to refer to trow
               i2a = 42
               i2b = 44
               CALL change(i0, i0, i0, i0, wkey, trow, i2a, i2b)

               !             move in the source, replacing existing values in row
               i = 1
               !             search last two keywords
               WRITE(chstr, 99001) svol(1)
               chstr1(4) = " "
               kwdno = chkstr(i4, i2, chstr1, Extkw1(9))
               !               wdm or dss
               IF (kwdno/=0) i = 2
               !             AORIG is set in PAIRS to WORKFL address 21
               CALL tsins(i, snum, sdelt, trow, soffst, stkind, sttran, i0, a, b, smemsb, samdcd, &
                     & sgapcd, sfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, tvol, tnum, &
                     & tgrpn, tmemn, tmemsb, Prgkey)

               !             mark the row for later release
               Relfg(trow) = 1

            ELSE
               !             target already has a row
               !             move in the source, adding to existing values
               i = 1
               !             search last two keywords
               WRITE(chstr, 99001) svol(1)
               chstr1(4) = " "
               kwdno = chkstr(i4, i2, chstr1, Extkw1(9))
               !               wdm or dss
               IF (kwdno/=0) i = 2
               !             AORIG is set in PAIRS to WORKFL address 21
               CALL tsins(i, snum, sdelt, trow, soffst, stkind, sttran, i1, a, b, smemsb, samdcd, &
                     & sgapcd, sfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, tvol, tnum, &
                     & tgrpn, tmemn, tmemsb, Prgkey)

            END IF

            !           source is already in inpad
         ELSE IF (trow == 0) THEN
            !             target doesn't yet have a row
            IF ((stnxt == 0) .AND. (Runwid == 0)) THEN
               !               target uses same row as source
               trow = srow
            ELSE
               !               target needs a row
               trow = row(Mrow, Messu, Msgfl, Avfg, Ecount, Maxrow)
            END IF

            !             mark row for later release
            Relfg(trow) = 1

            !             alter this, and any subsequent references to this
            !             target to refer to trow
            i2a = 42
            i2b = 44
            CALL change(i0, i0, i0, i0, wkey, trow, i2a, i2b)

            !             move source from srow to trow, replacing existing
            !             values
            !             AORIG is set in PAIRS to WORKFL address 21
            CALL tsins(i3, srow, sdelt, trow, soffst, stkind, sttran, i0, a, b, smemsb, samdcd, &
                  & sgapcd, sfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, tvol, tnum, &
                  & tgrpn, tmemn, tmemsb, Prgkey)

         ELSE
            !             target has a row
            !             add source to target
            !             AORIG is set in PAIRS to WORKFL address 21
            CALL tsins(i3, srow, sdelt, trow, soffst, stkind, sttran, i1, a, b, smemsb, samdcd, &
                  & sgapcd, sfrc, svol, snum, sgrpn, smemn, smemsb, aorig, frac, tvol, tnum, &
                  & tgrpn, tmemn, tmemsb, Prgkey)
            !               release the source row now
            IF ((stnxt == 0) .AND. (Runwid == 0)) Avfg(srow) = 1

         END IF
         newkey = tchain

         IF (wkey == Wknd) EXIT Loop_1_2
      END DO Loop_1_2

   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4)

END SUBROUTINE target


SUBROUTINE tsins(Volume, Num, Deltat, Row, Offset, Stkind, Sttran, Inmode, A, B, Memsb, Amdcd, &
      & Gapcd, Frc, Svol, Snum, Sgrpn, Smemn, Smemsb, Aorig, Abarea, Tvol, Tnum, Tgrpn, &
      & Tmemn, Tmemsb, Prkey)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write a primitive tsget/tsput instruction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Volume
   INTEGER, INTENT(IN) :: Num
   INTEGER, INTENT(IN) :: Deltat
   INTEGER, INTENT(IN) :: Row
   INTEGER, INTENT(IN) :: Offset
   INTEGER, INTENT(IN) :: Stkind
   INTEGER, INTENT(IN) :: Sttran
   INTEGER, INTENT(IN) :: Inmode
   REAL, INTENT(IN) :: A
   REAL, INTENT(IN) :: B
   INTEGER, INTENT(IN), DIMENSION(2) :: Memsb
   INTEGER, INTENT(IN) :: Amdcd
   INTEGER, INTENT(IN) :: Gapcd
   INTEGER, INTENT(IN) :: Frc
   INTEGER, INTENT(IN), DIMENSION(2) :: Svol
   INTEGER, INTENT(IN) :: Snum
   INTEGER, INTENT(IN), DIMENSION(2) :: Sgrpn
   INTEGER, INTENT(IN), DIMENSION(2) :: Smemn
   INTEGER, INTENT(IN), DIMENSION(2) :: Smemsb
   REAL, INTENT(IN) :: Aorig
   REAL, INTENT(IN) :: Abarea
   INTEGER, INTENT(IN), DIMENSION(2) :: Tvol
   INTEGER, INTENT(IN) :: Tnum
   INTEGER, INTENT(IN), DIMENSION(2) :: Tgrpn
   INTEGER, INTENT(IN), DIMENSION(2) :: Tmemn
   INTEGER, INTENT(IN), DIMENSION(2) :: Tmemsb
   INTEGER, INTENT(INOUT) :: Prkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOLUME - ???
   !     NUM    - ???
   !     DELTAT - time step in minutes for source/target
   !     ROW    - ???
   !     OFFSET - ???
   !     STKIND - ???
   !     STTRAN - ???
   !     INMODE - ???
   !     A      - multiplying factor for the linear transform A*X + B
   !     B      - shift value for the linear transform
   !     MEMSB  - ???
   !     AMDCD  - ???
   !     GAPCD  - ???
   !     FRC    - ???
   !     PRKEY  - ???
   !     SVOL   - source volume name
   !     SNUM   - source volume number
   !     SGRPN  - source group name
   !     SMEMN  - source member name
   !     SMEMSB - source member subscripts
   !     AORIG  - original multiplication factor
   !     ABAREA - internal (and MASS-LINK) part of multiplication factor
   !     TVOL   - target volume name
   !     TNUM   - target volume number
   !     TGRPN  - target group name
   !     TMEMN  - target member name
   !     TMEMSB - target member subscripts

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: file, i35, nullfg, volcod
   INTEGER, DIMENSION(2) :: formt
   INTEGER, DIMENSION(35) :: rec
   REAL, DIMENSION(35) :: rrec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rec(1), rrec(1))

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL puttsi

   !     + + + HISTORY + + +
   !     12/6/2004 - jlk&pbd - add additional information for MFACT
   !       change during execution

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i35 = 35

   IF (Volume == 1) THEN
      !       may be tss or seq
      IF (Num < 0) THEN
         !         sequential file
         file = -Num
         volcod = 1
      ELSE
         !         tss dataset
         file = Num
         volcod = 4
      END IF

   ELSE IF (Volume == 2) THEN
      !       may be wdms or dss
      IF (Num < 0) THEN
         !         dss dataset
         file = -Num
         volcod = 6
      ELSE
         !         wdms dataset
         file = Num
         volcod = -Memsb(2)
      END IF

   ELSE
      !       scratch pad
      volcod = Volume
      file = Num

   END IF

   !     2004/12/9 jlk-force no null for MFACT changes during exec
   !        only a subset of possible nulls were being identified
   !        PerPerRch SOLRAD only caught PerRch, not all 3
   !        PerPer PREC, GATMP, etc did not catch anything
   !        we need the detailed info from the null instructions later
   nullfg = 0
   !     IF (VOLCOD .EQ. 3) THEN
   !       inpad to inpad - check for null instruction
   !       IF (FILE .EQ. ROW) THEN
   !         IF (STKIND .LT. 3 .AND. STTRAN .EQ. 1) THEN
   !           IF (INMODE .EQ. 0) THEN
   !             if (a .ne. 1.0 .or. b .ne. 0.0) go to 10
   !             IF ((ABS(A-1.0)) .GT. 1.0E-5 .OR. (ABS(B)) .GT. 0.0)
   !    $                GO TO 10
   !               null instruction
   !               NULLFG= 1
   !10           CONTINUE
   !           END IF
   !         END IF
   !       END IF
   !     END IF

   IF (volcod == 1) THEN
      !       format codes (for seq input) have been stored in member
      !       subscript fields
      formt(1) = Memsb(1)
      formt(2) = Memsb(2)
   ELSE IF (volcod < 0) THEN
      !       quality of data for wdms was stored in member
      !       subscript field
      formt(1) = Memsb(1)
      formt(2) = 0
   ELSE
      !       format field is not meaningful
      formt(1) = 0
      formt(2) = 0
   END IF

   IF (nullfg == 0) THEN
      !       write primitive instruction
      Prkey = Prkey + 1
      rec(1) = volcod
      rec(2) = file
      rec(3) = Deltat
      rec(4) = Row
      rec(5) = Offset
      rec(6) = Stkind
      rec(7) = Sttran
      rec(8) = Inmode
      rrec(9) = A
      rrec(10) = B
      rec(11) = formt(1)
      rec(12) = formt(2)
      rec(13) = Amdcd
      rec(14) = Gapcd
      rec(15) = Frc
      rec(16) = Svol(1)
      rec(17) = Svol(2)
      rec(18) = Snum
      rec(19) = Sgrpn(1)
      rec(20) = Sgrpn(2)
      rec(21) = Smemn(1)
      rec(22) = Smemn(2)
      rec(23) = Smemsb(1)
      rec(24) = Smemsb(2)
      rrec(25) = Aorig
      rec(26) = Tvol(1)
      rec(27) = Tvol(2)
      rec(28) = Tnum
      rec(29) = Tgrpn(1)
      rec(30) = Tgrpn(2)
      rec(31) = Tmemn(1)
      rec(32) = Tmemn(2)
      rec(33) = Tmemsb(1)
      rec(34) = Tmemsb(2)
      rec(35) = INT(Abarea, KIND=KIND(rec(35)))
      CALL puttsi(i35, Prkey, rec)
   END IF

END SUBROUTINE tsins


SUBROUTINE wkdmp1(Wkst, Wknd, Messu)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dump a specified range of the workfl to messu

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Messu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WKST   - ???
   !     WKND   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, aorig, b, frac
   INTEGER :: j, len, mxky, rwfg, wkey
   INTEGER, DIMENSION(50) :: rec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rec(25), a), (rec(26), b)
   EQUIVALENCE(rec(21), aorig), (rec(22), frac)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL workio

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WRITE(Messu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " RECORDS WRITTEN TO WRKSPA ARE:")
   rwfg = 0
   len = 50

   wkey = Wkst
   !     whiledo wkey<= wknd
   DO WHILE (wkey <= Wknd)
      mxky = 0
      CALL workio(rwfg, len, wkey, rec, mxky)
      WRITE(Messu, 99002) wkey, (rec(j), j = 1, 18), (rec(j), j = 23, 24), a, b, (rec(j), j = 27, &
            44), &
            & aorig, frac
      99002 FORMAT(" RECORD", i5, /, " ", a4, a2, i3, i4, a4, a2, a4, a2, 2I2, i4, 2I2, i4, 4I3, &
            2I2, &
            & 2E10.3, a4, a2, i3, i4, a4, a2, a4, a2, 2I2, i4, 2I2, i4, 4I3, 2E10.3)
      wkey = wkey + 1
   END DO

END SUBROUTINE wkdmp1


SUBROUTINE wkdmp2(Wkst, Wknd, Messu)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dump a set of primitive tsget or tsput instructions

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wkst
   INTEGER, INTENT(IN) :: Wknd
   INTEGER, INTENT(IN) :: Messu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WKST   - ???
   !     WKND   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a, aorig, b
   INTEGER :: i35, j, wkey
   INTEGER, DIMENSION(35) :: rec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rec(9), a), (rec(10), b), (rec(25), aorig)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gettsi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i35 = 35

   wkey = Wkst
   !     whiledo wkey<= wknd
   DO WHILE (wkey <= Wknd)
      CALL gettsi(i35, wkey, rec)
      WRITE(Messu, 99001) wkey, (rec(j), j = 1, 8), a, b, (rec(j), j = 11, 15), aorig

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" RECORD", i5, /, " ", 8I4, 2E10.3, 4I4, i8, 1E10.3)
      wkey = wkey + 1
   END DO

END SUBROUTINE wkdmp2
