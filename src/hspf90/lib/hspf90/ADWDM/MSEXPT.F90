!

SUBROUTINE prwmme(wdmsfl, sucifl, clu)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export message file clusters (data sets)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: clu

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for output file
   !  CLU    - cluster number being exported from WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(24), SAVE :: cltyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, class, dpos, drec, dstyp, gnum, i, id, ipos, order, qchk, qcnt, qucnt, &
         & retcod, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cltyp/"P", "R", "M", "1", "P", "R", "M", "2", "T", "E", "X", "T", "M", "E", "N", "U", "F", &
         &"I", "L", "E", "A", "T", "T", "R"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsfe, prmsme, prmspe, prmste, wdschk, wmsbcs, wmsfbc, wmsqck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check cluster existence
   dstyp = 9
   CALL wdschk(wdmsfl, clu, dstyp, i, qucnt, retcod)

   IF (retcod == 0) THEN
      !     write beginning data header
      WRITE(sucifl, 99002) clu
      99002 FORMAT("  DATA   CLU ", i5)
      gnum = 0
      qcnt = 0
      !     loop through cluster until exported all questions
      50 gnum = gnum + 1
      CALL wmsqck(wdmsfl, clu, gnum, qchk)
      IF (qchk == 1) THEN
         !        group exists, export it
         qcnt = qcnt + 1
         CALL wmsfbc(wdmsfl, clu, gnum, drec, dpos, bcword)
         !        determine class being exported
         CALL wmsbcs(bcword, class, id, order, tlen)
         !        export group number and class
         ipos = 4 * (class - 1) + 1
         WRITE(sucifl, 99001) gnum, (cltyp(i), i = ipos, ipos + 3)

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT("#GROUP", i5, "  TYPE ", 4A1)

         SELECT CASE (class)
         CASE (1)
         CASE (2)

            !           2-dimensional parameter (PRM2)
            CALL prmspe(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
            GOTO 100
         CASE (3)

            !           text (TEXT)
            CALL prmste(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
            GOTO 100
         CASE (4)

            !           menu (MENU)
            CALL prmsme(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
            GOTO 100
         CASE (5)

            !           file specifications (FILE)
            CALL prmsfe(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
            GOTO 100
         END SELECT

         !        1-dimensional parameter (PRM1)
         CALL prmspe(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)

      END IF
      100 IF (qcnt < qucnt) GOTO 50

      !     write end data
      WRITE(sucifl, 99003)
      99003 FORMAT("  END DATA")
   END IF

END SUBROUTINE prwmme


SUBROUTINE prmspe(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export 1-dimensional and 2-dimensional type groups.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: class
   INTEGER, INTENT(INOUT) :: id
   INTEGER, INTENT(INOUT) :: order
   INTEGER, INTENT(INOUT) :: tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  DREC   - record on WDM file
   !  DPOS   - position on record
   !  CLASS  - class of block
   !  ID     - identifier of block
   !  ORDER  - order of block
   !  TLEN   - total length of block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   INTEGER, SAVE :: decpla, i10, i8, sigdig
   CHARACTER(1), DIMENSION(192), SAVE :: hdbuff

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, fcol, flen, forder, fprot, ftyp, i, ij, j, k, opbox, opdef, ophide, opset, &
         & opwid
   INTEGER, DIMENSION(2) :: ival
   REAL, DIMENSION(2) :: rval
   CHARACTER(1), DIMENSION(31) :: tmpstr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rval, ival)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i8, i10, sigdig, decpla/8, 10, 5, 3/
   DATA blnk/" "/
   DATA hdbuff/"$", "S", "C", "R", "E", "E", "N", " ", "$", "F", "I", "E", "L", "D", " ", " ", &
         & "_", "D", "E", "F", "A", "U", "L", "T", "_", "R", "A", "N", "G", "E", " ", " ", "_", "V"&
         , &
         &"A", "L", "I", "D", " ", " ", "_", "I", "N", "V", "A", "L", "I", "D", "_", "R", "E", "C",&
         &"O", "R", "D", " ", "_", "S", "L", "O", "T", " ", " ", " ", "_", "P", "A", "C", "K", " ",&
         &" ", " ", "_", "H", "E", "L", "P", " ", " ", " ", "_", "P", "C", "O", "D", "E", " ", " ",&
         &"_", "U", "C", "O", "D", "E", " ", " ", "_", "F", "O", "R", "M", "A", "T", " ", "$", "O",&
         &"U", "T", "P", "U", "T", " ", "_", "H", "E", "A", "D", "E", "R", " ", "_", "T", "R", "A",&
         &"I", "L", "E", "R", "$", "H", "E", "L", "P", " ", " ", " ", "$", "H", "E", "A", "D", "E",&
         &"R", " ", "$", "W", "I", "N", "D", "O", "W", " ", "$", "T", "N", "A", "M", "E", " ", " ",&
         &"_", "A", "C", "L", "U", "S", "T", " ", "_", "A", "G", "R", "O", "U", "P", " ", "_", "P",&
         &"N", "A", "M", "E", " ", " ", "_", "H", "I", "D", "E", " ", " ", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, decchx, intchr, prmsta, prtstr, wdnxdv, wmsbcs, wmsgto, wmsp2s, wmspis, &
         & wmspos, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  loop to export blocks
   100 SELECT CASE (id)
   CASE (1)
   CASE (2)

      !     field name
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(9), tlen, drec, dpos)
      GOTO 200
   CASE (3)

      !     get integer parms off next data position
      CALL wdnxdv(wdmsfl, drec, dpos, ival(1))
      !     split word into integer parms
      CALL wmsp2s(ival(1), ftyp, flen, forder, fprot, fcol)
      !     field type
      IF (ftyp == 1) THEN
         WRITE(sucifl, 99001)

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT("_TYPE INTEGER")
      ELSE IF (ftyp == 2) THEN
         WRITE(sucifl, 99002)
         99002 FORMAT("_TYPE REAL")
      ELSE IF (ftyp == 3) THEN
         WRITE(sucifl, 99003)
         99003 FORMAT("_TYPE DOUBLE PRECISION")
      ELSE IF (ftyp == 4) THEN
         WRITE(sucifl, 99004)
         99004 FORMAT("_TYPE CHARACTER")
      ELSE IF (ftyp == 5) THEN
         WRITE(sucifl, 99005)
         99005 FORMAT("_TYPE OPTION")
      ELSE IF (ftyp == 6) THEN
         WRITE(sucifl, 99006)
         99006 FORMAT("_TYPE FILE")
      END IF
      IF (class == 2) THEN
         !        output parameters specific to PRM2 type, starting with field width
         WRITE(sucifl, 99009) flen
         !        field order
         IF (forder == 1) THEN
            WRITE(sucifl, 99011)
            99011 FORMAT("_ORDER ASCENDING")
         ELSE IF (forder == 2) THEN
            WRITE(sucifl, 99012)
            99012 FORMAT("_ORDER DESCENDING")
         END IF
         !        starting column
         WRITE(sucifl, 99015) fcol
         99015 FORMAT("_COLUMN ", i5)
      END IF
      !     field protection allowed for PRM1 or PRM2
      IF (fprot == 1) THEN
         WRITE(sucifl, 99013)
         99013 FORMAT("_PROTECT CORRECT")
      ELSE IF (fprot == 2) THEN
         WRITE(sucifl, 99014)
         99014 FORMAT("_PROTECT PROTECTED")
      END IF
      GOTO 200
   CASE (4)

      !     default value, get from next data value
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(17), tlen, drec, dpos)
      GOTO 200
   CASE (5)

      !     value range
      k = 31
      CALL zipc(k, blnk, tmpstr)
      !     put header buffer into temp string
      CALL chrchr(i8, hdbuff(25), tmpstr)
      k = 0
      DO i = 1, 2
         !        read min and max
         CALL wdnxdv(wdmsfl, drec, dpos, ival(i))
         j = 9 + k
         IF (ftyp == 1) THEN
            !           put integer form of range into temp string
            ij = 1
            CALL intchr(ival(i), i10, ij, k, tmpstr(j))
         ELSE
            !           put real form of range into temp string
            CALL decchx(rval(i), i10, sigdig, decpla, tmpstr(j))
            k = 10
         END IF
         IF (i == 1) THEN
            !           put ':' separater between numbers
            k = k + 1
            tmpstr(j + k) = ":"
            k = k + 2
         END IF
      END DO
      WRITE(sucifl, 99008) tmpstr
      GOTO 200
   CASE (6)

      !     valid responses
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(33), tlen, drec, dpos)
      GOTO 200
   CASE (7)

      !     invalid responses
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(41), tlen, drec, dpos)
      GOTO 200
   CASE (8)

      CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      IF (class == 1) THEN
         !        PRM1, record and slot on output file
         !        split integer value into record and slot
         CALL wmspis(bcword, ival(1), ival(2))
         !        output record
         WRITE(sucifl, 99007)(hdbuff(i), i = 49, 56), ival(1)
         !        split slot value into beginning and end
         j = ival(2) / 1000
         k = ival(2) - 1000 * j
         WRITE(sucifl, 99008)(hdbuff(i), i = 57, 64), j, k
      ELSE
         !        PRM2, number of values to pack on data record
         WRITE(sucifl, 99007)(hdbuff(i), i = 65, 72), bcword
      END IF
      GOTO 200
   CASE (9)

      !     help for this field
      CALL prtstr(sucifl, i8, hdbuff(73))
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (10)

      !     parameter and units code for field
      CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      !     split integer value into pcode and ucode
      CALL wmspis(bcword, ival(1), ival(2))
      WRITE(sucifl, 99007)(hdbuff(i), i = 81, 88), ival(1)
      WRITE(sucifl, 99007)(hdbuff(i), i = 89, 96), ival(2)
      GOTO 200
   CASE (11)

      !     format for field
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(97), tlen, drec, dpos)
      GOTO 200
   CASE (12)

      !     name of output file
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(105), tlen, drec, dpos)
      GOTO 200
   CASE (13)

      !     header at beginning of output file
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(113), tlen, drec, dpos)
      GOTO 200
   CASE (14)

      !     trailer at end of output file
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(121), tlen, drec, dpos)
      GOTO 200
   CASE (15)

      !     general help for question
      CALL prtstr(sucifl, i8, hdbuff(129))
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (16)

      !     header for PRM2 screen
      CALL prtstr(sucifl, i8, hdbuff(137))
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (17)

      !     table name
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(153), tlen, drec, dpos)
      GOTO 200
   CASE (18)

      !     associated cluster and group numbers
      CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      !     split integer value into cluster and group
      CALL wmspis(bcword, ival(1), ival(2))
      WRITE(sucifl, 99007)(hdbuff(i), i = 161, 168), ival(1)
      WRITE(sucifl, 99007)(hdbuff(i), i = 169, 176), ival(2)
      GOTO 200
   CASE (19)

      !     name for screen of data
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(145), tlen, drec, dpos)
      GOTO 200
   CASE (20)

      !     table parameter name
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(177), tlen, drec, dpos)
      GOTO 200
   CASE (21)

      !     get integer parms for option type field off next data position
      CALL wdnxdv(wdmsfl, drec, dpos, ival(1))
      !     split word into integer parms
      CALL wmspos(ival(1), opset, i, opdef, opwid, ophide, opbox)
      WRITE(sucifl, 99016) opset
      99016 FORMAT("_SET", i5)
      IF (opdef == 0) THEN
         WRITE(sucifl, 99017)
         99017 FORMAT("_DEFAULT OFF")
      ELSE
         WRITE(sucifl, 99018)
         99018 FORMAT("_DEFAULT ON")
      END IF
      IF (opwid > 0) THEN
         !        output width of field to highlight
         IF (ophide == 0) THEN
            WRITE(sucifl, 99009) opwid
         ELSE
            !           output QUIET keyword for hidden field
            WRITE(sucifl, 99010) opwid
            99010 FORMAT("_WIDTH ", i5, "  QUIET")
         END IF
      END IF
      IF (opbox == 1) THEN
         !        output Box subdirective
         WRITE(sucifl, 99019)
         99019 FORMAT("_BOX")
      END IF
      GOTO 200
   CASE (22)

      !     output conditional record
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (23)

      !     output hidden field record
      CALL prmsta(wdmsfl, sucifl, i8, hdbuff(185), tlen, drec, dpos)
      GOTO 200
   END SELECT

   !  screen information
   CALL prtstr(sucifl, i8, hdbuff)
   !  export screen info
   CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)

   !  get next block control word
   200 CALL wdnxdv(wdmsfl, drec, dpos, bcword)
   IF (bcword > 0) THEN
      !     more info to come, split block control word
      CALL wmsbcs(bcword, class, id, order, tlen)
   ELSE
      class = 0
   END IF
   IF (class == 1 .OR. class == 2) GOTO 100
   99007 FORMAT(8A1, i10)
   99008 FORMAT(31A1)
   99009 FORMAT("_WIDTH ", i5)

END SUBROUTINE prmspe


SUBROUTINE prmste(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export text type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: class
   INTEGER, INTENT(INOUT) :: id
   INTEGER, INTENT(INOUT) :: order
   INTEGER, INTENT(INOUT) :: tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  DREC   - record on WDM file
   !  DPOS   - position of block control word on WDM file record
   !  CLASS  - class of block
   !  ID     - identifier of block
   !  ORDER  - order of block
   !  TLEN   - length of block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(21), SAVE :: hdbuff

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, i7

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA hdbuff/"$", "T", "E", "X", "T", " ", " ", "$", "H", "E", "L", "P", " ", " ", "$", "W", &
         & "I", "N", "D", "O", "W"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsta, prtstr, wdnxdv, wmsbcs, wmsgto

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i7 = 7

   !  loop to export blocks
   !         reset 'name' id
   100 IF (id == 19) id = 9
   SELECT CASE (id)
   CASE (1)
   CASE (2)

      !     export help for text
      CALL prtstr(sucifl, i7, hdbuff(8))
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (3)
      GOTO 200
   CASE (4)
      GOTO 200
   CASE (5)
      GOTO 200
   CASE (6)
      GOTO 200
   CASE (7)
      GOTO 200
   CASE (8)
      GOTO 200
   CASE (9)

      !     export window name
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(15), tlen, drec, dpos)
      GOTO 200
   END SELECT

   !  export text
   CALL prtstr(sucifl, i7, hdbuff)
   CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)

   !  get next block control word
   200 CALL wdnxdv(wdmsfl, drec, dpos, bcword)
   IF (bcword > 0) THEN
      !     more info to come, split block control word
      CALL wmsbcs(bcword, class, id, order, tlen)
   ELSE
      class = 0
   END IF
   IF (class == 3) GOTO 100

END SUBROUTINE prmste


SUBROUTINE prmsme(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export menu type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: class
   INTEGER, INTENT(INOUT) :: id
   INTEGER, INTENT(INOUT) :: order
   INTEGER, INTENT(INOUT) :: tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  DREC   - record on WDM file
   !  DPOS   - position on record
   !  CLASS  - class of block
   !  ID     - identifier of block
   !  ORDER  - order of block
   !  TLEN   - total length of block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(108), SAVE :: hdbuff
   INTEGER, SAVE :: i0, i12, i3, i9

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, clen, dans, i, lans, numb, width
   CHARACTER(1), DIMENSION(12) :: obuff

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i3, i9, i12/0, 3, 9, 12/
   DATA hdbuff/"$", "T", "I", "T", "L", "E", " ", " ", " ", "$", "D", "E", "F", "A", "U", "L", &
         & "T", " ", "$", "L", "E", "N", "G", "T", "H", " ", " ", "$", "N", "U", "M", "B", "E", "R"&
         , &
         &" ", " ", "$", "W", "I", "D", "T", "H", " ", " ", " ", "$", "C", "O", "L", "E", "N", "G",&
         &"T", "H", "$", "O", "P", "T", "I", "O", "N", " ", " ", "_", "D", "E", "S", "C", " ", " ",&
         &" ", " ", "_", "H", "E", "L", "P", " ", " ", " ", " ", "$", "H", "E", "L", "P", " ", " ",&
         &" ", " ", "$", "W", "I", "N", "D", "O", "W", " ", " ", "$", "S", "C", "R", "E", "E", "N",&
         &" ", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, intchr, prmsta, prtstr, wdnxdv, wmsbcs, wmsgto, wmsmns

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  loop to export blocks
   100 IF (id == 19) THEN
      !     reset 'name' id
      id = 7
   ELSE IF (id == 21) THEN
      !     reset 'Screen' id
      id = 8
   END IF
   SELECT CASE (id)
   CASE (1)
   CASE (2)

      !     integer parms, get the data value
      CALL wdnxdv(wdmsfl, drec, dpos, bcword)
      !     split word into integer parms
      CALL wmsmns(bcword, dans, lans, numb, width, clen)
      IF (dans > 0) THEN
         !        export default
         CALL chrchr(i9, hdbuff(10), obuff)
         CALL intchr(dans, i3, i0, i, obuff(10))
         CALL prtstr(sucifl, i12, obuff)
      END IF
      !     export option length
      CALL chrchr(i9, hdbuff(19), obuff)
      CALL intchr(lans, i3, i0, i, obuff(10))
      CALL prtstr(sucifl, i12, obuff)
      !           export numbering flag
      IF (numb > 0) CALL prtstr(sucifl, i9, hdbuff(28))
      IF (width > 0) THEN
         !        export column width
         CALL chrchr(i9, hdbuff(37), obuff)
         CALL intchr(width, i3, i0, i, obuff(10))
         CALL prtstr(sucifl, i12, obuff)
      END IF
      IF (clen > 0) THEN
         !        export column length
         CALL chrchr(i9, hdbuff(46), obuff)
         CALL intchr(clen, i3, i0, i, obuff(10))
         CALL prtstr(sucifl, i12, obuff)
      END IF
      GOTO 200
   CASE (3)

      !     option
      CALL prmsta(wdmsfl, sucifl, i9, hdbuff(55), tlen, drec, dpos)
      GOTO 200
   CASE (4)

      !     option description
      CALL prmsta(wdmsfl, sucifl, i9, hdbuff(64), tlen, drec, dpos)
      GOTO 200
   CASE (5)

      !     option help
      i = 5
      CALL prtstr(sucifl, i, hdbuff(73))
      !     export help
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (6)

      !     general help
      CALL prtstr(sucifl, i9, hdbuff(82))
      !     export help
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (7)

      !     name for screen of data
      CALL prmsta(wdmsfl, sucifl, i9, hdbuff(91), tlen, drec, dpos)
      GOTO 200
   CASE (8)

      !     screen text
      CALL prtstr(sucifl, i9, hdbuff(100))
      !     export screen text
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   END SELECT

   !  menu title
   CALL prmsta(wdmsfl, sucifl, i9, hdbuff, tlen, drec, dpos)

   !  get next block control word
   200 CALL wdnxdv(wdmsfl, drec, dpos, bcword)
   IF (bcword > 0) THEN
      !     more info to come, split block control word
      CALL wmsbcs(bcword, class, id, order, tlen)
   ELSE
      class = 0
   END IF
   IF (class == 4) GOTO 100

END SUBROUTINE prmsme


SUBROUTINE prmsfe(wdmsfl, sucifl, drec, dpos, class, id, order, tlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Export file type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos
   INTEGER, INTENT(INOUT) :: class
   INTEGER, INTENT(INOUT) :: id
   INTEGER, INTENT(INOUT) :: order
   INTEGER, INTENT(INOUT) :: tlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  DREC   - record on WDM file
   !  DPOS   - position on record
   !  CLASS  - class of block
   !  ID     - identifier of block
   !  ORDER  - order of block
   !  TLEN   - total length of block

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(56), SAVE :: hdbuff
   INTEGER, SAVE :: i0, i12, i5, i7

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcword, i, irecl
   CHARACTER(1), DIMENSION(12) :: obuff

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i5, i7, i12/0, 5, 7, 12/
   DATA hdbuff/"$", "S", "C", "R", "E", "E", "N", "$", "N", "A", "M", "E", " ", " ", "$", "S", &
         & "T", "A", "T", "U", "S", "$", "A", "C", "C", "E", "S", "S", "$", "F", "O", "R", "M", " "&
         , &
         &" ", "$", "H", "E", "L", "P", " ", " ", "$", "R", "E", "C", "L", " ", " ", "$", "W", "I",&
         &"N", "D", "O", "W"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, intchr, prmsta, prtstr, wdnxdv, wmsbcs, wmsgto

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  loop to export blocks
   !         reset window 'name' id
   100 IF (id == 19) id = 9
   SELECT CASE (id)
   CASE (1)
   CASE (2)

      !     name of file
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(8), tlen, drec, dpos)
      GOTO 200
   CASE (3)

      !     file status
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(15), tlen, drec, dpos)
      GOTO 200
   CASE (4)

      !     file access
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(22), tlen, drec, dpos)
      GOTO 200
   CASE (5)

      !     file format
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(29), tlen, drec, dpos)
      GOTO 200
   CASE (6)

      !     help for question
      CALL prtstr(sucifl, i7, hdbuff(36))
      !     export help
      CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)
      GOTO 200
   CASE (7)

      !     file record length
      CALL wdnxdv(wdmsfl, drec, dpos, irecl)
      CALL chrchr(i7, hdbuff(43), obuff)
      CALL intchr(irecl, i5, i0, i, obuff(8))
      CALL prtstr(sucifl, i12, obuff)
      GOTO 200
   CASE (8)
      GOTO 200
   CASE (9)

      !     name for screen of data
      CALL prmsta(wdmsfl, sucifl, i7, hdbuff(50), tlen, drec, dpos)
      GOTO 200
   END SELECT

   !  text to prompt user for file name
   CALL prtstr(sucifl, i7, hdbuff)
   !  export text
   CALL wmsgto(wdmsfl, sucifl, tlen, drec, dpos)

   !  get next block control word
   200 CALL wdnxdv(wdmsfl, drec, dpos, bcword)
   IF (bcword > 0) THEN
      !     more info to come, split block control word
      CALL wmsbcs(bcword, class, id, order, tlen)
   ELSE
      class = 0
   END IF
   IF (class == 5) GOTO 100

END SUBROUTINE prmsfe


SUBROUTINE prmsta(wdmsfl, sucifl, ilen, chdr, tlen, drec, dpos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  export block with header (CHDR) and information on same line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(IN), DIMENSION(ilen) :: chdr
   INTEGER, INTENT(IN) :: tlen
   INTEGER, INTENT(INOUT) :: drec
   INTEGER, INTENT(INOUT) :: dpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for export file
   !  ILEN   - length of header
   !  CHDR   - header for info being exported
   !  TLEN   - total length of information
   !  DREC   - record number on WDM file
   !  DPOS   - position on record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: clen, cont, glen, hlen, i, i120, i130, more, olen
   CHARACTER(1), DIMENSION(130) :: obuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrins, prtstr, wmsgte

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i120 = 120
   i130 = 130
   blnk = " "
   !  get buffer of information
   glen = 0
   clen = 0
   more = 0
   loop_1_1: DO

      CALL wmsgte(wdmsfl, tlen, i120, drec, dpos, glen, clen, olen, obuff, cont)

      IF (more == 0) THEN
         !        will be outputting header, put blank in first position
         i = 1
         CALL chrins(i130, i, blnk, obuff)
         !        now insert header at beginning of buffer
         hlen = lenstr(ilen, chdr)
         DO i = 1, hlen
            CALL chrins(i130, i, chdr(i), obuff)
         END DO
         more = 1
      ELSE
         !        more than one line of output, won't need header
         hlen = -1
      END IF

      !     export buffer
      olen = olen + hlen + 1
      CALL prtstr(sucifl, olen, obuff)

      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE prmsta
