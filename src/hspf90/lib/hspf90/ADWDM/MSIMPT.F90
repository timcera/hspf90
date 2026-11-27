!

SUBROUTINE prwmsi(wdmsfl, sucifl, clu, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Import message file clusters (data sets)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for input file
   !  CLU    - cluster number being imported to WDM file
   !  RETCOD - return code
   !        0 - no problem,
   !     -150 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(5), SAVE :: cgrou, chclas
   CHARACTER(1), DIMENSION(4), SAVE :: chtyp
   CHARACTER(1), DIMENSION(20), SAVE :: cltyp
   INTEGER, SAVE :: i4, i40, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cont, gnum, i, ierr, ioff, itmp, itype
   CHARACTER(40) :: ebuff, ibuff, xbuff
   CHARACTER(1), DIMENSION(40) :: ibuf1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i4, i5, i40/4, 5, 40/
   DATA blnk, cgrou/" ", "#", "G", "R", "O", "U"/
   DATA chtyp, chclas/"T", "Y", "P", "E", "C", "L", "A", "S", "S"/
   DATA cltyp/"P", "R", "M", "1", "P", "R", "M", "2", "T", "E", "X", "T", "M", "E", "N", "U", "F", &
         &"I", "L", "E"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsfi, prmsmi, prmspa, prmsti, wmsqck, zipc, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cont = 1
   retcod = 0
   loop_1_1: DO

      !     find first question, read until #GROUP
      READ(sucifl, 99001) ibuff
      IF (strfnd(i5, ibuf1, i5, cgrou)/=0) EXIT loop_1_1
   END DO loop_1_1

   !  import until END DATA
   100 ierr = 0
   ebuff = ibuff
   !  question found
   ibuff = ibuff(7:40)
   !  find start of 'TYPE'
   itmp = strfnd(i40, ibuf1, i4, chtyp)
   ioff = 4
   IF (itmp == 0) THEN
      !     check for 'CLASS' also (legacy)
      itmp = strfnd(i40, ibuf1, i5, chclas)
      !     need to skip over 5 characters instead of 4
      ioff = 5
   END IF
   IF (itmp > 0) THEN
      !     find end of group number value
      i = lenstr(itmp - 1, ibuf1)
      !     determine group number
      gnum = chrint(i, ibuf1)
      IF (gnum > 0) THEN
         !        valid group number, determine type
         i = itmp + ioff
         xbuff = ibuff(i:40)
         ibuff = xbuff
         CALL zljust(ibuff)
         !        search for current type in valid types string
         i = 20
         itmp = strfnd(i, cltyp, i4, ibuf1)
         IF (itmp > 0) THEN
            !           valid type found
            itype = (itmp / 4) + 1
            WRITE(99, 99002) gnum, ibuff(1:4)

            !           + + + OUTPUT FORMATS + + +
            99002 FORMAT(" For group number", i4, " type is ", a4)
         ELSE
            !           couldn't find valid type
            ierr = 2
         END IF
      ELSE
         !        invalid group number
         ierr = 2
      END IF
   ELSE
      !     'TYPE' and 'CLASS' not found
      ierr = 2
   END IF
   !  clear out buffer
   CALL zipc(i40, blnk, ibuf1)

   !  check valid cluster and existence of current group number
   CALL wmsqck(wdmsfl, clu, gnum, ierr)

   IF (ierr == 0) THEN
      !     put question on WDM file

      SELECT CASE (itype)
      CASE (1)
      CASE (2)

         !        multiple numeric (PRM2)
         CALL prmspa(wdmsfl, clu, gnum, sucifl, itype, ibuff, cont, retcod)
         GOTO 200
      CASE (3)

         !        text
         CALL prmsti(wdmsfl, clu, gnum, sucifl, ibuff, cont, retcod)
         GOTO 200
      CASE (4)

         !        menu (logical)
         CALL prmsmi(wdmsfl, clu, gnum, sucifl, ibuff, cont, retcod)
         GOTO 200
      CASE (5)

         !        file
         CALL prmsfi(wdmsfl, clu, gnum, sucifl, ibuff, cont, retcod)
         GOTO 200
      END SELECT

      !     single numeric (PRM1)
      CALL prmspa(wdmsfl, clu, gnum, sucifl, itype, ibuff, cont, retcod)

   ELSE IF (ierr < 0) THEN
      !     WDM file problem
      WRITE(99, 99003) wdmsfl, clu, gnum
      99003 FORMAT("  WDM FILE PROBLEMS, WDMSFL,CLU,GNUM", 3I4)
      retcod = -150
   ELSE IF (ierr == 1) THEN
      !     question already exists
      WRITE(99, 99004) clu, gnum
      99004 FORMAT("  FOR CLUSTER", i4, " GROUP", i4, " ALREADY EXISTS")
      retcod = -150
   ELSE IF (ierr == 2) THEN
      !     problems with import file, find next question or END DATA
      WRITE(99, 99005) gnum
      99005 FORMAT("  FILE PROBLEMS ON GROUP", i4)
      WRITE(99, 99006) ebuff
      99006 FORMAT("  Buffer is ", a40)
      retcod = -150
   END IF

   200 IF (ierr/=0) THEN
      loop_1_2: DO
         !        find start of next question (or end of data)
         READ(sucifl, 99001) ibuff
         IF (ibuff(1:5) == "#GROU" .OR. ibuff(1:5) == "  END" .OR. ibuff(1:4) == "END ") THEN
            IF (ibuff(1:4) == "END " .OR. ibuff(1:5) == "  END") cont = 0
            EXIT loop_1_2
         END IF
      END DO loop_1_2
   END IF

   IF (cont > 0) GOTO 100

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a40)

END SUBROUTINE prwmsi


SUBROUTINE prmspa(wdmsfl, clu, gnum, sucifl, class, obuff, cont, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Import 1-dimensional and 2-dimensional type groups.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: class
   CHARACTER(40), INTENT(OUT) :: obuff
   INTEGER, INTENT(OUT) :: cont
   INTEGER, INTENT(INOUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  CLU    - cluster number on WDM file
   !  GNUM   - group number to put on WDM file
   !  SUCIFL - Fortran unit number for import file
   !  CLASS  - class of question being imported
   !     1 - 1-dimensional
   !     2 - 2-dimensional
   !  OBUFF  - output buffer, returns last line read to calling routine
   !  CONT   - indicator to continue reading sequential file
   !     0 - end of cluster
   !     1 - more groups to import
   !  RETCOD - return code
   !        0 - no problem,
   !     -150 - errors found and reported on unit 99

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(1), SAVE :: atsign, blnk, ccomma
   CHARACTER(1), SAVE :: cblnk
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: i0, i1, i10, i120, i5, i64, i78

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aclu, agrp, cnmset, curset, fcol, flen, forder, fprot, fstfg, ftyp, i, id, ilen, &
         & ipos, irec, irecl, islot, j, k, l, lnlin, nxtfg, opbox, opdef, ophide, opset, &
         & optflg, opwid, order, pcode, pflg, scnfg, tlen, ucode, uflg, valfg, wdmflg
   CHARACTER(10) :: cacces
   CHARACTER(11) :: cform
   CHARACTER(7) :: cstat
   CHARACTER(30) :: fldnam
   CHARACTER(1), DIMENSION(120) :: ibuf1, xbuf1
   CHARACTER(120) :: ibuff, xbuff
   INTEGER, DIMENSION(4) :: ival
   CHARACTER(1), DIMENSION(78, 16) :: lbuf1
   CHARACTER(78), DIMENSION(16) :: lbuff
   CHARACTER(80) :: names
   REAL :: rmax, rmin
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff), (lbuf1, lbuff), (xbuf1, xbuff)
   EQUIVALENCE(rmin, ival(1)), (rmax, ival(2))

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, cknblv, lenstr, strfnd, wmsp2v, wmspiv, wmspov, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10, i64, i78, i120/0, 1, 5, 10, 64, 78, 120/
   DATA cend, atsign, ccomma, blnk, cblnk/"E", "N", "D", " ", "D", "@", ",", " ", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL fspars, prmsit, wmsadi, zljust, ztrim

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  read and parse each record
   ival(1) = 0
   ival(2) = 0
   order = 0
   nxtfg = 0
   scnfg = 0
   curset = 0
   cnmset = 0

   !  look for next directive
   100 IF (nxtfg == 0 .OR. ibuf1(1)/="$") THEN
      loop_1_1: DO
         !        read next record
         i = 0
         READ(sucifl, 99001) ibuff
         irec = irec + 1
         !        left justify
         CALL zljust(ibuff)
         IF (ibuf1(1)/="$" .AND. ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) THEN
            !           cant import it and we're not at the end
            tbuff = "ERROR: The following record is not " // "recognized as a directive."
            WRITE(99, 99002) tbuff
            tbuff = "Record is >> " // ibuff(1:65)
            WRITE(99, 99002) tbuff
            retcod = -150
            i = 1
         END IF
         IF (i/=1) EXIT loop_1_1
      END DO loop_1_1
   END IF
   !  processing current directive
   nxtfg = 0
   !  which directive
   IF (ibuff(1:7) == "$SCREEN") THEN
      !     fill in the screen text or header
      scnfg = 1
      lnlin = 0
      loop_1_2: DO
         READ(sucifl, 99001) ibuff
         IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend) > 0) THEN
            !           done menu
            nxtfg = 1
            IF (lnlin == 1) THEN
               !              there wasn't anything in SCREEN directive
               tbuff = "WARNING: Nothing in $SCREEN " // "directive to import."
               WRITE(99, 99002) tbuff
               retcod = -150
            END IF
         ELSE
            !           put screen text on WDM file
            lnlin = lnlin + 1
            IF (lnlin <= 10 .OR. strfnd(i120, ibuf1, i1, atsign) == 0) THEN
               id = 1
               CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
               !              put text in local buffer
               lbuff(lnlin) = ibuff
            ELSE
               !              cant have parameter fields past line 10
               nxtfg = 1
               tbuff = "ERROR: Parameter fields must appear " // "in line numbers 1 through 10 of"
               WRITE(99, 99002) tbuff
               WRITE(99, 99003) lnlin
               99003 FORMAT(" the $SCREEN directive.  The following ", &
                     "directive appears in line ", &
                     & i4)
               tbuff = "Directive is >> " // ibuff(1:62)
               WRITE(99, 99002) tbuff
               retcod = -150
            END IF
         END IF
         IF (lnlin >= 16 .OR. nxtfg/=0) EXIT loop_1_2
      END DO loop_1_2
   ELSE IF (ibuff(1:6) == "$FIELD") THEN
      !     field information
      ibuff = ibuff(7:80)
      CALL zljust(ibuff)
      l = lenstr(i64, ibuf1)
      IF (l < 1) THEN
         !        bad field name
         tbuff = "WARNING: Problem with $FIELD directive."
         WRITE(99, 99002) tbuff
         tbuff = "Directive is >> " // ibuff(1:62)
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE IF (scnfg == 0) THEN
         !        screen directive not added yet
         tbuff = "WARNING: $SCREEN directive has not been" // " imported yet."
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE IF (order >= mxfld) THEN
         !        cant add any more fields
         tbuff = 'WARNING: Can''T IMPORT ANY MORE' // " Fields for this group."
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE
         !        add this field
         fldnam = ibuff(1:l)
         order = order + 1
         id = 2
         CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
         IF (class == 1) THEN
            !           verify field name is in screen buffer
            i = 0
            k = 0
            loop_1_3: DO
               i = i + 1
               j = strfnd(i78, lbuf1(1, i), l, ibuf1)
               !                 field found in screen text
               IF (j > 0) k = k + 1
               IF (i >= lnlin) THEN
                  IF (k == 0) THEN
                     !                    field was not found, let 'em know
                     WRITE(99, 99004) ibuff(1:l)
                     99004 FORMAT(" ERROR: Field", a, " not found in screen text.")
                     retcod = -150
                  ELSE IF (k > 1) THEN
                     !                    field found more than once
                     WRITE(99, 99005) ibuff(1:l)
                     99005 FORMAT(" WARNING: Field ", a, &
                           " was found multiple times in screen text.")
                     retcod = -150
                  END IF
                  EXIT loop_1_3
               END IF
            END DO loop_1_3
         END IF
         !        initialize integer parms which may be used
         irec = 1
         islot = 1
         pcode = 0
         ucode = 0
         pflg = 0
         uflg = 0
         !        init option type field parameters
         opset = 0
         opdef = 0
         opwid = 0
         ophide = 0
         opbox = 0
         optflg = 0
         !        initialize PRM2 parameters
         flen = 0
         forder = 0
         fprot = 0
         fcol = 0
         ftyp = 0

         fstfg = 0
         valfg = 0
         loop_1_8: DO
            !           look for option subdirectives
            IF (nxtfg == 0) THEN
               !              read next record
               READ(sucifl, 99001) ibuff
               CALL zljust(ibuff)
            END IF
            nxtfg = 0
            !           process current subdirective
            IF (ibuff(1:5) == "_TYPE") THEN
               !              parameter data type
               IF (fstfg/=0) THEN
                  !                 too late to specify type
                  tbuff = "The _TYPE subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  ibuff = ibuff(6:80)
                  CALL zljust(ibuff)
                  IF (ibuf1(1) == "I") THEN
                     ftyp = 1
                  ELSE IF (ibuf1(1) == "R") THEN
                     ftyp = 2
                  ELSE IF (ibuf1(1) == "D") THEN
                     ftyp = 3
                  ELSE IF (ibuf1(1) == "C") THEN
                     ftyp = 4
                  ELSE IF (ibuf1(1) == "O") THEN
                     !                    option type field
                     ftyp = 5
                  ELSE IF (ibuf1(1) == "F") THEN
                     !                    file type field
                     ftyp = 6
                     !                    init file specifications
                     cstat = "OLD"
                     cacces = "SEQUENTIAL"
                     cform = "FORMATTED"
                     irecl = 0
                     wdmflg = 0
                  END IF
               END IF
            ELSE IF (ibuff(1:6) == "_WIDTH" .AND. class == 2) THEN
               !              field width for PRM2 type screen
               IF (fstfg/=0) THEN
                  !                 too late to specify width
                  tbuff = "The _WIDTH subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  ibuff = ibuff(7:80)
                  CALL zljust(ibuff)
                  l = lenstr(i10, ibuf1)
                  flen = chrint(l, ibuf1)
               END IF
            ELSE IF (ibuff(1:6) == "_WIDTH" .AND. ftyp == 5) THEN
               !              field width for PRM1 type screen, option field only
               IF (optflg/=0) THEN
                  !                 too late to specify Width subdirective
                  tbuff = "The _WIDTH subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  !                 process Width subdirective
                  xbuff = ibuff(7:80)
                  ibuff = xbuff
                  CALL zljust(ibuff)
                  j = 2
                  ilen = lenstr(j, ibuf1)
                  !                   determine width of field to highlight
                  IF (ilen > 0) opwid = chrint(ilen, ibuf1)
                  !                   field name is to be hidden on output
                  IF (index(ibuff(3:80), "QUIET") > 0) ophide = 1
               END IF
            ELSE IF (ibuff(1:6) == "_ORDER" .AND. class == 2) THEN
               !              ordering for field
               IF (fstfg/=0) THEN
                  !                 too late to specify order
                  tbuff = "The _ORDER subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  ibuff = ibuff(7:80)
                  CALL zljust(ibuff)
                  IF (ibuf1(1) == "A") THEN
                     !                    ascending order
                     forder = 1
                  ELSE IF (ibuf1(1) == "D") THEN
                     !                    descending order
                     forder = 2
                  END IF
               END IF
            ELSE IF (ibuff(1:8) == "_PROTECT") THEN
               !              protection for field
               IF (fstfg/=0) THEN
                  !                 too late to specify protection
                  tbuff = "The _PROTECT subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  ibuff = ibuff(9:80)
                  CALL zljust(ibuff)
                  IF (ibuf1(1) == "C") THEN
                     !                    correct range for value required
                     fprot = 1
                  ELSE IF (ibuf1(1) == "P") THEN
                     !                    field is protected, cant change value
                     fprot = 2
                  END IF
               END IF
            ELSE IF (ibuff(1:7) == "_COLUMN" .AND. class == 2) THEN
               !              starting column for field
               IF (fstfg/=0) THEN
                  !                 too late to specify column
                  tbuff = "The _COLUMN subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  ibuff = ibuff(8:80)
                  CALL zljust(ibuff)
                  l = lenstr(i10, ibuf1)
                  fcol = chrint(l, ibuf1)
               END IF
            ELSE IF (ibuff(1:8) == "_DEFAULT") THEN
               !              default value
               IF (fstfg == 0) THEN
                  !                 need to put id 3 parms on WDM file first
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (valfg == 0 .AND. ftyp/=5) THEN
                  !                 need to put valid or range on before default
                  tbuff = 'ERROR: Can''T IMPORT DEFAULT VALUE'
                  WRITE(99, 99002) tbuff
                  tbuff = "No data range or valid values have" // " been specified"
                  WRITE(99, 99002) tbuff
                  retcod = -150
               END IF
               IF (fstfg > 0 .AND. (valfg > 0 .OR. ftyp == 5)) THEN
                  !                 type and valid range of values already set, default ok
                  ibuff = ibuff(9:80)
                  CALL zljust(ibuff)
                  IF (ftyp <= 4 .OR. ftyp == 6) THEN
                     !                    character, numeric, or file field
                     id = 4
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
                     !                    option field, save default for later storage
                  ELSE IF (ibuff(1:2) == "ON") THEN
                     !                    default is for option to be on
                     opdef = 1
                  ELSE
                     !                    default is for option to be off
                     opdef = 0
                  END IF
               END IF
            ELSE IF (ibuff(1:6) == "_RANGE") THEN
               !              range for numeric values
               IF (ftyp <= 3) THEN
                  !                 valid subdirective for this field type
                  ibuff = ibuff(7:80)
                  CALL zljust(ibuff)
                  j = index(ibuff, ":")
                  IF (fstfg == 0) THEN
                     !                    need to put parms on WDM file first
                     ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                     id = 3
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                     fstfg = 1
                     IF (ftyp == 0 .AND. class == 1) THEN
                        !                       no field type for this parm 1 field
                        WRITE(99, 99006) order
                        retcod = -150
                     ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                        !                       bad parameters for parm 2 screen
                        WRITE(99, 99007) order
                        WRITE(99, 99008) ftyp
                        WRITE(99, 99009) flen
                        WRITE(99, 99010) fcol
                        retcod = -150
                     END IF
                  END IF
                  IF (j > 0) THEN
                     !                    all ok, min value
                     ibuff(j:j) = " "
                     l = lenstr(j, ibuf1)
                     IF (ftyp == 1) THEN
                        !                       store as integer
                        ival(1) = chrint(l, ibuf1)
                     ELSE
                        !                       store as real
                        rmin = chrdec(l, ibuf1)
                     END IF
                     xbuff = ibuff(j + 1:80)
                     ibuff = xbuff
                     !                    max value
                     CALL zljust(ibuff)
                     l = lenstr(i10, ibuf1)
                     IF (ftyp == 1) THEN
                        !                       store as integer
                        ival(2) = chrint(l, ibuf1)
                        IF (ival(2) < ival(1) .AND. ival(2) > -999) THEN
                           !                          invalid range values
                           tbuff = "ERROR: Invalid Range values."
                           WRITE(99, 99002) tbuff
                           WRITE(99, 99011) ival(1), ival(2)
                           99011 FORMAT(" Minimum =", i8, "    Maximum =", i8)
                           retcod = -150
                        END IF
                     ELSE
                        !                       store as real
                        rmax = chrdec(l, ibuf1)
                        IF (rmax < rmin .AND. rmax > -999.0) THEN
                           !                          invalid range values
                           tbuff = "ERROR: Invalid Range values."
                           WRITE(99, 99002) tbuff
                           WRITE(99, 99012) rmin, rmax
                           99012 FORMAT(" Minimum =", f10.2, "    Maximum =", f10.2)
                           retcod = -150
                        END IF
                     END IF
                     i = 2
                     id = 5
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i, ival, i1)
                     ival(1) = 0
                     ival(2) = 0
                     valfg = 1
                  ELSE
                     !                    bad range record
                     tbuff = "ERROR: problem with _RANGE record"
                     WRITE(99, 99002) tbuff
                     tbuff = "Record is >> " // ibuff(1:65)
                     WRITE(99, 99002) tbuff
                     retcod = -150
                  END IF
               ELSE
                  !                 '_RANGE' not valid subdirective for this type field
                  tbuff = "WARNING: _RANGE subdirective being ignored," // &
                        &" not valid for this field type."
                  WRITE(99, 99002) tbuff
                  retcod = -150
               END IF
            ELSE IF (ibuff(1:6) == "_VALID") THEN
               !              valid values
               IF (fstfg == 0) THEN
                  !                 need to put parms on WDM file first
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (fstfg > 0) THEN
                  !                 type already set, ok
                  ibuff = ibuff(7:80)
                  CALL zljust(ibuff)
                  id = 6
                  CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
                  valfg = 1
                  IF (ftyp == 6) THEN
                     !                    check validity of file specification parameters
                     CALL fspars(ibuff, cstat, cacces, cform, irecl, names, wdmflg, retcod)
                     IF (retcod/=0) THEN
                        !                       problem with file specifications
                        tbuff = "Problem with _VALID file specifications" // &
                              &" for File type data field."
                        WRITE(99, 99002) tbuff
                        tbuff = "Record is >> " // ibuff(1:65)
                        WRITE(99, 99002) tbuff
                     END IF
                  END IF
               END IF
            ELSE IF (ibuff(1:8) == "_INVALID") THEN
               !              invalid values
               IF (fstfg == 0) THEN
                  !                 need to put parms on WDM file first
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (fstfg > 0) THEN
                  !                 type already set, ok
                  ibuff = ibuff(9:80)
                  CALL zljust(ibuff)
                  id = 7
                  CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
               END IF
            ELSE IF (ibuff(1:4) == "_SET") THEN
               !              set number for this option
               IF (ftyp/=5) THEN
                  !                 ignore _SET subdirective if not type OPTION
                  tbuff = "WARNING: _SET subdirective being ignored as" // &
                        &" field type is not OPTION."
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE IF (optflg/=0) THEN
                  !                 too late to specify set subdirective
                  tbuff = "The _SET subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  !                 save set number for later storage
                  xbuff = ibuff(5:80)
                  ibuff = xbuff
                  CALL zljust(ibuff)
                  l = lenstr(i10, ibuf1)
                  opset = chrint(l, ibuf1)
                  IF (opset/=curset) THEN
                     !                    new set number, this will be the first field in set
                     cnmset = 1
                     curset = opset
                  ELSE
                     !                    another field for this set, increment order number
                     cnmset = cnmset + 1
                  END IF
               END IF
            ELSE IF (ibuff(1:6) == "_ONOFF" .OR. ibuff(1:5) == "_ONON" .OR. ibuff(1:6) == &
                     "_OFFON" .OR. &
                     & ibuff(1:7) == "_OFFOFF") THEN
               !              option conditionals for other option fields
               IF (ftyp/=5) THEN
                  !                 ignore directive if not type OPTION
                  tbuff = "WARNING: This subdirective being ignored as" // &
                        &" field type is not OPTION."
                  WRITE(99, 99002) tbuff
                  tbuff = "Directive is >> " // ibuff(1:62)
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  !                 ok to process conditional records
                  IF (fstfg == 0) THEN
                     !                    need to put id 3 parms on WDM file first
                     ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                     id = 3
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                     fstfg = 1
                  END IF
                  IF (optflg == 0) THEN
                     !                    must put integer parms on WDM file first
                     id = 21
                     ival(1) = wmspov(opset, cnmset, opdef, opwid, ophide, opbox)
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                     optflg = 1
                  END IF
                  !                 make sure conditional fields exist in screen text
                  tlen = lenstr(i78, ibuf1)
                  ipos = strfnd(tlen, ibuf1, i1, blnk) + 1
                  loop_2_5: DO
                     !                    find start of next conditional field
                     i = cknblv(tlen - ipos + 1, ibuf1(ipos))
                     IF (i > 0) THEN
                        !                       start of another conditional field found
                        ipos = ipos + i - 1
                        !                       determine its length
                        ilen = strfnd(tlen - ipos + 1, ibuf1(ipos), i1, ccomma)
                        IF (ilen == 0) THEN
                           !                          no comma found, last conditional name on this
                           ! record
                           ilen = tlen - ipos + 1
                        ELSE
                           !                          comma found, dont include in string to search
                           ! for
                           ilen = ilen - 1
                        END IF
                        l = lenstr(ilen, ibuf1(ipos))
                        !                       look for conditional field in screen text
                        i = 0
                        k = 0
                        loop_3_4: DO
                           i = i + 1
                           j = strfnd(i78, lbuf1(1, i), l, ibuf1(ipos))
                           !                         field found in screen text
                           IF (j > 0) k = k + 1
                           IF (i >= lnlin .OR. k/=0) THEN
                              IF (k == 0) THEN
                                 !                                field was not found, let 'em know
                                 WRITE(99, 99013) ibuff(ipos:ipos + l - 1)
                                 99013 FORMAT(" ERROR: Conditional field", a, &
                                       &" not found in screen text.")
                                 retcod = -150
                              END IF
                              ipos = ipos + ilen + 1
                              EXIT loop_3_4
                           END IF
                        END DO loop_3_4
                     ELSE
                        !                       no more conditional fields on record
                        ipos = tlen
                     END IF
                     IF (ipos >= tlen) THEN
                        !                       put all of record on WDM file
                        id = 22
                        CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, &
                              & i0)
                        EXIT loop_2_5
                     END IF
                  END DO loop_2_5
               END IF
            ELSE IF (ibuff(1:5) == "_BOX") THEN
               !              this field to have a box next to it
               IF (optflg/=0) THEN
                  !                 too late to specify Box subdirective
                  tbuff = "The _BOX subdirective for field " // fldnam
                  WRITE(99, 99002) tbuff
                  tbuff = "must be specified earlier in this " // 'field''S DEFINITION.'
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  !                 process Box subdirective
                  opbox = 1
               END IF
            ELSE IF (ibuff(1:5) == "_HIDE") THEN
               !              hide another field based on this fields value
               IF (ftyp/=5) THEN
                  !                 ignore directive if not type OPTION
                  tbuff = "WARNING: This subdirective being ignored as" // &
                        &" field type is not OPTION."
                  WRITE(99, 99002) tbuff
                  tbuff = "Directive is >> " // ibuff(1:62)
                  WRITE(99, 99002) tbuff
                  retcod = -150
               ELSE
                  !                 ok to do hidden fields
                  IF (fstfg == 0) THEN
                     !                    need to put id 3 parms on WDM file first
                     ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                     id = 3
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                     fstfg = 1
                  END IF
                  IF (optflg == 0) THEN
                     !                    must put integer parms on WDM file first
                     id = 21
                     ival(1) = wmspov(opset, cnmset, opdef, opwid, ophide, opbox)
                     CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                     optflg = 1
                  END IF
                  !                 parse record and make sure parts are defined correctly
                  ibuff = ibuff(6:80)
                  CALL zljust(ibuff)
                  IF (ibuff(1:3) == "ON " .OR. ibuff(1:3) == "OFF") THEN
                     !                    format good so far
                     xbuff = ibuff(4:80)
                     CALL zljust(xbuff)
                     ipos = index(xbuff, cblnk)
                     IF (ipos > 1) THEN
                        !                       field specified, is it in screen text
                        i = 0
                        k = 0
                        loop_2_7: DO
                           i = i + 1
                           j = index(lbuff(i), xbuff(1:ipos - 1))
                           !                         field found in screen text
                           IF (j > 0 .AND. xbuff(1:1) == "@") k = k + 1
                           IF (i >= lnlin .OR. k/=0) THEN
                              IF (k > 0) THEN
                                 !                                field to hide was found, check
                                 ! row/column specs
                                 tlen = zlntxt(xbuff)
                                 IF (tlen > 0) THEN
                                    !                                   parse out upper left r/c,
                                    ! then lower right r/c
                                    k = 0
                                    j = 0
                                    loop_3_6: DO
                                       j = j + 1
                                       !                                      find start of number
                                       i = cknblv(tlen - ipos + 1, xbuf1(ipos))
                                       ipos = ipos + i - 1
                                       !                                      find length of number
                                       ilen = strfnd(tlen - ipos + 1, xbuf1(ipos), i1, blnk) - 1
                                       !                             last number, no trailing blank
                                       ! to find
                                       IF (j == 4 .AND. ilen <= 0) ilen = tlen - ipos + 1
                                       IF (ilen > 0) THEN
                                          !                                        get the value
                                          ival(j) = chrint(ilen, xbuf1(ipos))
                                          !                               bad value, problem
                                          IF (ival(j) < 1 .OR. ival(j) > 120) k = 1
                                       ELSE
                                          !                                        no value there,
                                          ! problem
                                          k = 1
                                       END IF
                                       ipos = ipos + ilen
                                       IF (j >= 4 .OR. k/=0) THEN
                                          IF (k/=0 .OR. ival(1) > ival(3) .OR. ival(2) > ival(4)) &
                                                & THEN
                                             !                                        problem with
                                             ! row/column specs
                                             tbuff = "ERROR:  Invalid row/column spec" // &
                                                   &"ifications for _HIDE subdirective."
                                             WRITE(99, 99002) tbuff
                                             retcod = -150
                                          END IF
                                          EXIT loop_3_6
                                       END IF
                                    END DO loop_3_6
                                 ELSE
                                    !                                   no row/column specs for
                                    ! hidden field
                                    tbuff = "ERROR:  No row/column specifica" // &
                                          &"tions for _HIDE subdirective."
                                    WRITE(99, 99002) tbuff
                                    retcod = -150
                                 END IF
                              ELSE
                                 !                                field was not found, let 'em know
                                 WRITE(99, 99014) xbuff(1:ipos - 1)
                                 99014 FORMAT(" ERROR: For _HIDE subdirective, field ", a, &
                                       &" not found in screen text.")
                                 retcod = -150
                              END IF
                              EXIT loop_2_7
                           END IF
                        END DO loop_2_7
                     ELSE
                        !                       no field specified
                        tbuff = "ERROR:  No field specified for " // "_HIDE subdirective."
                        WRITE(99, 99002) tbuff
                        retcod = -150
                     END IF
                  ELSE
                     !                    no condition specified for hiding field
                     tbuff = "ERROR:  No condition specified for " // "_HIDE subdirective."
                     WRITE(99, 99002) tbuff
                     retcod = -150
                  END IF
                  !                 put on WDM file as text
                  id = 23
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
               END IF
            ELSE IF (ibuff(1:7) == "_RECORD") THEN
               !              output record info
               ibuff = ibuff(8:80)
               CALL zljust(ibuff)
               l = lenstr(i10, ibuf1)
               READ(ibuff(1:l), 99001) irec
            ELSE IF (ibuff(1:5) == "_SLOT") THEN
               !              output slot info
               ibuff = ibuff(6:80)
               CALL ztrim(ibuff)
               i = index(ibuff, ":")
               READ(ibuff(1:i - 1), 99001) j
               l = lenstr(i10, ibuf1)
               READ(ibuff(i + 1:l), 99001) islot
               islot = 1000 * j + islot
            ELSE IF (ibuff(1:5) == "_PACK") THEN
               !              number of values on a data record
               ibuff = ibuff(6:80)
               CALL zljust(ibuff)
               l = lenstr(i10, ibuf1)
               ival(1) = chrint(l, ibuf1)
               id = 8
               CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
               ival(1) = 0
            ELSE IF (ibuff(1:5) == "_HELP") THEN
               !              parameter help info
               ibuff = ibuff(6:80)
               CALL zljust(ibuff)
               id = 9
               CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
            ELSE IF (ibuff(1:7) == "_PNAME") THEN
               !              table parameter name
               ibuff = ibuff(7:80)
               CALL zljust(ibuff)
               id = 20
               CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
            ELSE IF (ibuff(1:6) == "_PCODE") THEN
               !              parameter code
               ibuff = ibuff(7:80)
               CALL zljust(ibuff)
               l = lenstr(i10, ibuf1)
               pcode = chrint(l, ibuf1)
               pflg = 1
            ELSE IF (ibuff(1:6) == "_UCODE") THEN
               !              units code
               ibuff = ibuff(7:80)
               CALL zljust(ibuff)
               l = lenstr(i10, ibuf1)
               ucode = chrint(l, ibuf1)
               uflg = 1
            ELSE IF (ibuff(1:7) == "_FORMAT") THEN
               !              input/output format info
               IF (fstfg == 0) THEN
                  !                 need to put parms on WDM file first
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (fstfg > 0) THEN
                  !                 type already set, ok
                  ibuff = ibuff(8:80)
                  CALL zljust(ibuff)
                  id = 11
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
               END IF
            ELSE IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend) > 0) &
                     THEN
               !              done subdirectives
               nxtfg = 1
               !              need to add integer parms?
               IF (fstfg == 0) THEN
                  !                 PRM2 type, need to put parms on WDM file
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (irec > 1 .OR. islot > 1) THEN
                  !                 add record and slot parms
                  id = 8
                  ival(1) = wmspiv(irec, islot)
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  ival(1) = 0
               END IF
               IF (pflg/=0 .OR. uflg/=0) THEN
                  !                 add table parameter/units codes
                  id = 10
                  ival(1) = wmspiv(pcode, ucode)
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  ival(1) = 0
               END IF
            ELSE
               !              subdirective not importable
               tbuff = "ERROR: The following record is not " // "recognized as a subdirective."
               WRITE(99, 99002) tbuff
               tbuff = "Record is >> " // ibuff(1:65)
               WRITE(99, 99002) tbuff
               retcod = -150
            END IF
            IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend)/=0) THEN

               !              need to add integer parms?
               IF (fstfg == 0) THEN
                  !                 PRM2 type, need to put parms on WDM file
                  ival(1) = wmsp2v(ftyp, flen, forder, fprot, fcol)
                  id = 3
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  fstfg = 1
                  IF (ftyp == 0 .AND. class == 1) THEN
                     !                    no field type for this parm 1 field
                     WRITE(99, 99006) order
                     retcod = -150
                  ELSE IF (class == 2 .AND. (ftyp == 0 .OR. flen == 0 .OR. fcol == 0)) THEN
                     !                    bad parameters for parm 2 screen
                     WRITE(99, 99007) order
                     WRITE(99, 99008) ftyp
                     WRITE(99, 99009) flen
                     WRITE(99, 99010) fcol
                     retcod = -150
                  END IF
               END IF
               IF (ftyp == 5 .AND. optflg == 0) THEN
                  !                 field type is option, store integer parameters
                  id = 21
                  ival(1) = wmspov(opset, cnmset, opdef, opwid, ophide, opbox)
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
                  optflg = 1
               END IF
               EXIT loop_1_8
            END IF
         END DO loop_1_8
      END IF
   ELSE IF (ibuff(1:7) == "$OUTPUT") THEN
      ibuff = ibuff(8:80)
      IF (lenstr(i64, ibuf1) > 0) THEN
         !        process output file info
         CALL zljust(ibuff)
         id = 12
         CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
         loop_1_9: DO
            !           look for option subdirectives
            !               read next record
            IF (nxtfg == 0) READ(sucifl, 99001) ibuff
            nxtfg = 0
            !           process current subdirective
            IF (ibuff(1:7) == "_HEADER") THEN
               !              read text of header
               READ(sucifl, 99001) ibuff
               ibuff = ibuff(8:80)
               CALL zljust(ibuff)
               id = 13
               CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
            ELSE IF (ibuff(1:8) == "_TRAILER") THEN
               !              read text of trailer
               READ(sucifl, 99001) ibuff
               ibuff = ibuff(9:80)
               CALL zljust(ibuff)
               id = 14
               CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
            ELSE IF (ibuf1(1) == "$") THEN
               !              done subdirectives
               nxtfg = 1
            END IF
            IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. ibuff(1:3) == "END") EXIT loop_1_9
         END DO loop_1_9
      END IF
   ELSE IF (ibuff(1:5) == "$HELP") THEN
      !     general help for question
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 15
      order = 0
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
   ELSE IF (ibuff(1:7) == "$HEADER") THEN
      !     header for PRM2 type
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      id = 16
      order = 0
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
      scnfg = 1
   ELSE IF (ibuff(1:6) == "$TNAME") THEN
      !     table name
      ibuff = ibuff(7:80)
      CALL zljust(ibuff)
      id = 17
      order = 0
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
      !     init cluster and group numbers
      aclu = 0
      agrp = 0
      loop_1_10: DO
         !        look for option subdirectives
         !             read next record
         IF (nxtfg == 0) READ(sucifl, 99001) ibuff
         nxtfg = 0
         !        process current subdirective
         IF (ibuff(1:9) == "_ACLUSTER") THEN
            !           get cluster number
            ibuff = ibuff(10:80)
            j = lenstr(i78, ibuf1)
            aclu = chrint(j, ibuf1)
         ELSE IF (ibuff(1:7) == "_AGROUP") THEN
            !           get group number
            ibuff = ibuff(8:80)
            j = lenstr(i78, ibuf1)
            agrp = chrint(j, ibuf1)
         ELSE IF (ibuf1(1) == "$") THEN
            !           done subdirectives
            nxtfg = 1
         END IF
         IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. ibuff(1:3) == "END") THEN
            !           now add associated cluster and group
            id = 18
            ival(1) = wmspiv(aclu, agrp)
            CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i1)
            EXIT loop_1_10
         END IF
      END DO loop_1_10
   ELSE IF (ibuff(1:7) == "$WINDOW") THEN
      !     window name for data screen
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      ibuff = ibuff(1:48)
      id = 19
      order = 0
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
   ELSE IF (strfnd(i10, ibuf1, i5, cend) == 0 .AND. ibuf1(1)/="#") THEN
      !     not end of group, directive not importable
      tbuff = "ERROR: The following record is not " // "recognized as a directive."
      WRITE(99, 99002) tbuff
      tbuff = "Record is >> " // ibuff(1:65)
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF
   IF (ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) GOTO 100

   !  lastly, put terminator on WDM file
   i = -1
   CALL wmsadi(wdmsfl, i, gnum, class, id, order, i120, ibuf1, i1, ival, i0)

   !  end of cluster?
   IF (strfnd(i10, ibuf1, i5, cend) > 0) cont = 0
   obuff = ibuff(1:40)

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a120)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(1X, a78)
   99006 FORMAT(" ERROR: No field type for field:", i4)
   99007 FORMAT(" ERROR: Bad parameter values for field:", i4)
   99008 FORMAT(" Field type     =", i4)
   99009 FORMAT(" Field length   =", i4)
   99010 FORMAT(" Starting column=", i4)

END SUBROUTINE prmspa


SUBROUTINE prmsti(wdmsfl, clu, gnum, sucifl, obuff, cont, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Import text type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: sucifl
   CHARACTER(40), INTENT(OUT) :: obuff
   INTEGER, INTENT(OUT) :: cont
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  CLU    - cluster number on WDM file
   !  GNUM   - group number to put on WDM file
   !  SUCIFL - Fortran unit number for sequential message file
   !  OBUFF  - output buffer, returns last line read to calling routine
   !  CONT   - indicator to continue reading sequential file
   !     0 - end of cluster
   !     1 - more groups to import
   !  RETCOD - return code
   !        0 - no problem,
   !     -150 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: class, i0, i1, i10, i256, i5, order

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, id, nxtfg
   CHARACTER(1), DIMENSION(256) :: ibuf1
   CHARACTER(256) :: ibuff
   INTEGER, DIMENSION(1) :: idum
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10, i256/0, 1, 5, 10, 256/
   DATA class, order/3, 0/
   DATA cend/"E", "N", "D", " ", "D"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsit, wmsadi, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nxtfg = 0
   idum(1) = 0

   !  look for next directive
   100 IF (nxtfg == 0 .OR. ibuf1(1)/="$") THEN
      loop_1_1: DO
         !        read next record
         i = 0
         READ(sucifl, 99001) ibuff

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a256)
         !        left justify
         CALL zljust(ibuff)
         IF (ibuf1(1)/="$" .AND. ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) THEN
            !           cant import it and we're not at the end
            tbuff = "ERROR: The following record is not" // " recognized as a directive."
            WRITE(99, 99002) tbuff
            tbuff = "Record is >> " // ibuff(1:65)
            WRITE(99, 99002) tbuff
            retcod = -150
            i = 1
         END IF
         IF (i/=1) EXIT loop_1_1
      END DO loop_1_1
   END IF
   !  processing current directive
   nxtfg = 0
   !  which directive
   IF (ibuff(1:5) == "$TEXT") THEN
      !     text for screen
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 1
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i256, ibuf1, nxtfg)
   ELSE IF (ibuff(1:5) == "$HELP") THEN
      !     help for screen
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 2
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i256, ibuf1, nxtfg)
   ELSE IF (ibuff(1:7) == "$WINDOW") THEN
      !     window name for data screen
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      ibuff = ibuff(1:48)
      id = 19
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i256, ibuf1, i1, idum, i0)
   ELSE IF (strfnd(i10, ibuf1, i5, cend) == 0 .AND. ibuf1(1)/="#") THEN
      !     not end of group, directive not importable
      tbuff = "ERROR: The following record is not" // " recognized as a directive."
      WRITE(99, 99002) tbuff
      tbuff = "Record is >> " // ibuff(1:65)
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF
   IF (ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) GOTO 100

   !  terminate question on WDM file
   i = -1
   CALL wmsadi(wdmsfl, i, gnum, class, id, order, i256, ibuf1, i1, idum, i0)

   !  end of cluster?
   IF (strfnd(i10, ibuf1, i5, cend) > 0) cont = 0
   obuff = ibuff(1:40)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(1X, a78)

END SUBROUTINE prmsti


SUBROUTINE prmsmi(wdmsfl, clu, gnum, sucifl, obuff, cont, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Import menu type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: sucifl
   CHARACTER(40), INTENT(OUT) :: obuff
   INTEGER, INTENT(OUT) :: cont
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  CLU    - cluster number on  WDM file
   !  GNUM   - group number to put on WDM file
   !  SUCIFL - Fortran unit number for sequential message file
   !  OBUFF  - output buffer, returns last line read to calling routine
   !  CONT   - indicator to continue reading sequential file
   !     0 - end of cluster
   !     1 - more groups to import to read
   !  RETCOD - return code
   !     0 - no problem,
   !  -150 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(1), SAVE :: atsign
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: class, i0, i1, i10, i120, i5, i78

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, icol, id, idef, ilen, inopt, intfg, iwid, j, k, l, lnlin, numb, nxtfg, order, &
         & scrfg, titfg
   CHARACTER(1), DIMENSION(120) :: ibuf1
   CHARACTER(120) :: ibuff, xbuff
   INTEGER, DIMENSION(1) :: imenvl
   INTEGER, DIMENSION(5) :: ival
   CHARACTER(1), DIMENSION(78, 16) :: lbuf1
   CHARACTER(78), DIMENSION(16) :: lbuff
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff), (lbuf1, lbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd, wmsmnv, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10, i78, i120, class/0, 1, 5, 10, 78, 120, 4/
   DATA cend, atsign/"E", "N", "D", " ", "D", "@"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsit, wmsadi, zipi, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nxtfg = 0
   intfg = 0
   titfg = 0
   scrfg = 0
   inopt = 0
   ilen = 8
   idef = 1
   numb = 0
   iwid = 78
   icol = 8
   i = 5
   j = 0
   CALL zipi(i, j, ival)

   !  look for next directive
   100 IF (nxtfg == 0 .OR. ibuf1(1)/="$") THEN
      loop_1_1: DO
         !        read next record
         i = 0
         READ(sucifl, 99001) ibuff
         !        left justify
         CALL zljust(ibuff)
         IF (ibuf1(1)/="$" .AND. ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) THEN
            !           cant import it and we're not at the end
            tbuff = "ERROR: The following record is not" // " recognized as a directive."
            WRITE(99, 99002) tbuff
            tbuff = "Record is >> " // ibuff(1:65)
            WRITE(99, 99002) tbuff
            retcod = -150
            i = 1
         END IF
         IF (i/=1) EXIT loop_1_1
      END DO loop_1_1
   END IF
   !  processing current directive
   nxtfg = 0
   !  which directive
   IF (ibuff(1:6) == "$TITLE") THEN
      !     title
      IF (scrfg == 0) THEN
         !        screen method not in use, ok to process Title
         id = 1
         order = 0
         ibuff = ibuff(7:80)
         CALL zljust(ibuff)
         CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
         titfg = 1
      ELSE
         !        screen method in use, can't have Title directive
         tbuff = "ERROR: Screen directive already in use, " // "$TITLE directive is not allowed."
         WRITE(99, 99002) tbuff
         retcod = -150
      END IF
   ELSE IF (ibuff(1:7) == "$SCREEN") THEN
      !     fill in the screen text
      IF (titfg == 0) THEN
         !        original title method not in use, ok to process Screen
         scrfg = 1
         lnlin = 0
         order = 0
         loop_1_2: DO
            READ(sucifl, 99001) ibuff
            IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend) > 0) THEN
               !              done menu
               nxtfg = 1
               IF (lnlin == 0) THEN
                  !                 there wasn't anything in SCREEN directive
                  tbuff = "WARNING: Nothing in $SCREEN " // "directive to import."
                  WRITE(99, 99002) tbuff
                  retcod = -150
               END IF
            ELSE
               !              put screen text on WDM file
               lnlin = lnlin + 1
               IF (lnlin <= 10 .OR. strfnd(i120, ibuf1, i1, atsign) == 0) THEN
                  id = 21
                  CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
                  !                 put text in local buffer
                  lbuff(lnlin) = ibuff
               ELSE
                  !                 cant have parameter fields past line 10
                  nxtfg = 1
                  tbuff = "ERROR: Parameter fields must appear " // &
                        &"in line numbers 1 through 10 of"
                  WRITE(99, 99002) tbuff
                  WRITE(99, 99003) lnlin
                  99003 FORMAT(" the $SCREEN directive.  The following ", &
                        "directive appears in line ", &
                        & i4)
                  tbuff = "Directive is >> " // ibuff(1:62)
                  WRITE(99, 99002) tbuff
                  retcod = -150
               END IF
            END IF
            IF (lnlin >= 16 .OR. nxtfg/=0) EXIT loop_1_2
         END DO loop_1_2
      ELSE
         !        original title method in use, can't have Screen directive
         tbuff = "ERROR: Title directive already in use, " // "$SCREEN directive is not allowed."
         WRITE(99, 99002) tbuff
         retcod = -150
      END IF
   ELSE IF (ibuff(1:8) == "$DEFAULT") THEN
      !     default value
      ibuff = ibuff(9:80)
      CALL zljust(ibuff)
      idef = chrint(lenstr(i120, ibuf1), ibuf1)
   ELSE IF (ibuff(1:7) == "$LENGTH") THEN
      !     length of text
      IF (inopt > 0) THEN
         !        cant change length after option read
         tbuff = "ERROR: Options already defined," // ' can''T MODIFY OPTION LENGTH.'
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE
         !        save length
         ibuff = ibuff(8:80)
         CALL zljust(ibuff)
         ilen = chrint(lenstr(i120, ibuf1), ibuf1)
      END IF
   ELSE IF (ibuff(1:6) == "$NUMB") THEN
      !     numbers on menu
      numb = 1
   ELSE IF (ibuff(1:6) == "$WIDTH") THEN
      !     max width of text and description
      IF (inopt > 0) THEN
         !        cant change length after option read
         tbuff = "ERROR: Options already defined," // ' can''T MODIFY WIDTH OF COLUMNS.'
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE
         !        save column width
         ibuff = ibuff(7:80)
         CALL zljust(ibuff)
         iwid = chrint(lenstr(i120, ibuf1), ibuf1)
      END IF
   ELSE IF (ibuff(1:9) == "$COLENGTH") THEN
      !     length of text
      IF (inopt > 0) THEN
         !        cant change column length after option read
         tbuff = "ERROR: Options already defined," // ' can''T MODIFY LENGTH OF COLUMNS.'
         WRITE(99, 99002) tbuff
         retcod = -150
      ELSE
         !        save column
         ibuff = ibuff(10:80)
         CALL zljust(ibuff)
         icol = chrint(lenstr(i120, ibuf1), ibuf1)
         IF (icol > 8) THEN
            !           cant fit on screen
            icol = 8
            tbuff = "WARNING: Column length too large," // " being set to a value of 8."
            WRITE(99, 99002) tbuff
            retcod = -150
         END IF
      END IF
   ELSE IF (ibuff(1:7) == "$OPTION") THEN
      !     option, see if integer parms need to be taken care of
      IF (intfg == 0) THEN
         !        put integer parms on WDM file
         id = 2
         order = 0
         i = 1
         ival(1) = idef
         IF (ilen < 1 .OR. ilen > 63) THEN
            !           bad length or not specified yet
            WRITE(99, 99004) ilen
            99004 FORMAT(" ERROR: Bad value for Option Length, Length is", i4)
            retcod = -150
         END IF
         ival(2) = ilen
         ival(3) = numb
         ival(4) = iwid
         ival(5) = icol
         imenvl(1) = wmsmnv(ival)
         CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i, imenvl, i1)
         ival(1) = 0
         intfg = 1
      END IF

      inopt = inopt + 1
      id = 3
      order = inopt
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      l = zlntxt(ibuff)
      IF (l > ilen) THEN
         !        option longer than specified option lengths
         tbuff = "WARNING:  Option " // ibuff(1:l)
         WRITE(99, 99002) tbuff
         tbuff = "is longer than the option length already " // "specified for this screen."
         WRITE(99, 99002) tbuff
         retcod = -150
      END IF
      IF (scrfg == 1) THEN
         !        Screen method in use, verify field name is in screen buffer
         i = 0
         k = 0
         loop_1_3: DO
            i = i + 1
            j = strfnd(i78, lbuf1(1, i), l, ibuf1)
            IF (j > 0) THEN
               !              field found in screen text
               IF (ibuf1(1) == "@" .OR. j <= 1) THEN
                  !                 we know we have a match
                  k = k + 1
                  !                 make sure not matching screen text w/out preceeding @
               ELSE IF (lbuf1(j - 1, i) == "@") THEN
                  !                 @ preceeds match, count it
                  k = k + 1
               END IF
            END IF
            IF (i >= lnlin) THEN
               IF (k == 0) THEN
                  !                 field was not found, let 'em know
                  WRITE(99, 99005) ibuff(1:l)
                  99005 FORMAT(" ERROR: Field", a10, " not found in screen text.")
                  retcod = -150
               ELSE IF (k > 1) THEN
                  !                 field found more than once
                  WRITE(99, 99006) ibuff(1:l)
                  99006 FORMAT(" WARNING: Field ", a10, &
                        " was found multiple times in screen text.")
                  retcod = -150
               END IF
               EXIT loop_1_3
            END IF
         END DO loop_1_3
      END IF
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
      loop_1_4: DO
         !        look for option subdirectives
         !             read next record
         IF (nxtfg == 0) READ(sucifl, 99001) ibuff
         nxtfg = 0
         !        process current subdirective
         IF (ibuff(1:5) == "_DESC") THEN
            !           description
            id = 4
            ibuff = ibuff(6:80)
            CALL zljust(ibuff)
            !           how much space available
            i = iwid - (ilen + numb + 3 + 1)
            IF (i > 0) THEN
               !              use as much of desc as possible
               xbuff = ibuff(1:i)
               ibuff = xbuff
            END IF
            CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
         ELSE IF (ibuff(1:5) == "_HELP") THEN
            !           help info
            ibuff = ibuff(6:80)
            CALL zljust(ibuff)
            id = 5
            CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
         ELSE IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend) > 0) THEN
            !           done directives
            nxtfg = 1
         ELSE
            !           subdirective not importable
            tbuff = "ERROR: The following record is not" // " recognized as a subdirective."
            WRITE(99, 99002) tbuff
            tbuff = "Record is >> " // ibuff(1:65)
            WRITE(99, 99002) tbuff
            retcod = -150
         END IF
         IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. ibuff(1:5) == "  END") EXIT loop_1_4
      END DO loop_1_4
   ELSE IF (ibuff(1:5) == "$HELP") THEN
      !     general help for question
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 6
      order = 0
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
   ELSE IF (ibuff(1:7) == "$WINDOW") THEN
      !     window name for data screen
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      ibuff = ibuff(1:48)
      id = 19
      order = 0
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, ival, i0)
   ELSE IF (strfnd(i10, ibuf1, i5, cend) == 0 .AND. ibuf1(1)/="#") THEN
      !     not end of group, directive not importable
      tbuff = "ERROR: The following record is not" // " recognized as a directive."
      WRITE(99, 99002) tbuff
      tbuff = "Record is >> " // ibuff(1:65)
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF
   IF (ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) GOTO 100

   !  lastly, put terminator on WDM file
   i = -1
   CALL wmsadi(wdmsfl, i, gnum, class, id, order, i120, ibuf1, i1, ival, i0)

   !  end of cluster?
   IF (strfnd(i10, ibuf1, i5, cend) > 0) cont = 0
   obuff = ibuff(1:40)

   IF (titfg == 0 .AND. scrfg == 0) THEN
      !     no title specified, assume they will do so
      tbuff = "WARNING: Did not find the $TITLE directive."
      WRITE(99, 99002) tbuff
      tbuff = "Assuming one will be provided in the application."
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF
   IF (inopt < 1) THEN
      !     oops, no options from file
      tbuff = "WARNING: Did not find any Options to import."
      WRITE(99, 99002) tbuff
      tbuff = "Assuming they will be provided in the application."
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a120)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(1X, a78)

END SUBROUTINE prmsmi


SUBROUTINE prmsfi(wdmsfl, clu, gnum, sucifl, obuff, cont, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Import file type group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: sucifl
   CHARACTER(40), INTENT(OUT) :: obuff
   INTEGER, INTENT(OUT) :: cont
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  CLU    - cluster number on  WDM file
   !  GNUM   - group number to put on WDM file
   !  SUCIFL - Fortran unit number for sequential message file
   !  OBUFF  - output buffer, returns last line read to calling routine
   !  CONT   - indicator to continue reading sequential file
   !     0 - end of cluster
   !     1 - more groups to import
   !  RETCOD - return code
   !     0 - no problem,
   !  -150 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(1), SAVE :: atsign
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: class, i0, i1, i10, i120, i5, i78, order

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, id, j, k, l, lnlin, nxtfg
   CHARACTER(1), DIMENSION(120) :: ibuf1
   CHARACTER(120) :: ibuff
   INTEGER, DIMENSION(1) :: irecl
   CHARACTER(1), DIMENSION(78, 16) :: lbuf1
   CHARACTER(78), DIMENSION(16) :: lbuff
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff), (lbuf1, lbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10, i78, i120, class, order/0, 1, 5, 10, 78, 120, 5, 0/
   DATA cend, atsign/"E", "N", "D", " ", "D", "@"/

   !  + + + EXTERNALS + + +
   EXTERNAL prmsit, wmsadi, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   irecl(1) = 0
   nxtfg = 0
   lnlin = 0

   !  look for next directive
   100 IF (nxtfg == 0 .OR. ibuf1(1)/="$") THEN
      loop_1_1: DO
         !        read next record
         i = 0
         READ(sucifl, 99001) ibuff
         !        left justify
         CALL zljust(ibuff)
         IF (ibuf1(1)/="$" .AND. ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) THEN
            !           cant import it and we're not at the end
            tbuff = "ERROR: The following record is not " // "recognized as a directive."
            WRITE(99, 99002) tbuff
            tbuff = "Record is >> " // ibuff(1:59)
            WRITE(99, 99002) tbuff
            retcod = -150
            i = 1
         END IF
         IF (i/=1) EXIT loop_1_1
      END DO loop_1_1
   END IF
   !  processing current directive
   nxtfg = 0
   !  which directive
   IF (ibuff(1:7) == "$SCREEN") THEN
      !     fill in the screen text for prompting user for file name
      i = 0
      loop_1_2: DO
         i = i + 1
         READ(sucifl, 99001) ibuff
         IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend) > 0) THEN
            !           done menu
            nxtfg = 1
            IF (i == 1) THEN
               !              there wasn't anything in SCREEN directive
               tbuff = "WARNING: Nothing in $SCREEN" // " directive to import."
               WRITE(99, 99002) tbuff
               retcod = -150
            END IF
         ELSE
            !           put menu text on WDM file
            lnlin = lnlin + 1
            IF (lnlin <= 10 .OR. strfnd(i120, ibuf1, i1, atsign) == 0) THEN
               id = 1
               CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
               !              put text in local buffer
               lbuff(lnlin) = ibuff
            ELSE
               !              cant have parameter fields past line 10
               nxtfg = 1
               tbuff = "ERROR: Parameter fields must appear " // "in line numbers 1 through 10 of"
               WRITE(99, 99002) tbuff
               WRITE(99, 99003) lnlin
               99003 FORMAT(" the $SCREEN directive.  The following ", &
                     "directive appears in line ", &
                     & i4)
               tbuff = "Directive is >> " // ibuff(1:62)
               WRITE(99, 99002) tbuff
               retcod = -150
            END IF
         END IF
         IF (i >= 10 .OR. nxtfg/=0) EXIT loop_1_2
      END DO loop_1_2
   ELSE IF (ibuff(1:6) == "$NAME") THEN
      !     name of file or dummy field name (@FILE)
      id = 2
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      l = lenstr(i78, ibuf1)
      order = 1
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
      IF (lnlin > 0) THEN
         !        verify file name is in screen buffer
         i = 0
         k = 0
         loop_1_3: DO
            i = i + 1
            j = strfnd(i120, lbuf1(1, i), l, ibuf1)
            !               field found in screen text
            IF (j > 0) k = k + 1
            IF (i >= lnlin) THEN
               IF (k == 0) THEN
                  !                 field was not found, let 'em know
                  WRITE(99, 99004) ibuff(1:l)
                  99004 FORMAT(" ERROR: Field", a10, " not found in screen text.")
                  retcod = -150
               END IF
               EXIT loop_1_3
            END IF
         END DO loop_1_3
      END IF
      order = 0
   ELSE IF (ibuff(1:7) == "$STATUS") THEN
      !     file status
      id = 3
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
   ELSE IF (ibuff(1:7) == "$ACCESS") THEN
      !     file access
      id = 4
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
   ELSE IF (ibuff(1:5) == "$FORM") THEN
      !     file format
      id = 5
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
   ELSE IF (ibuff(1:5) == "$HELP") THEN
      !     help for question
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 6
      CALL prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, i120, ibuf1, nxtfg)
   ELSE IF (ibuff(1:5) == "$RECL") THEN
      !     record length
      id = 7
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      irecl(1) = chrint(lenstr(i120, ibuf1), ibuf1)
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i1)
   ELSE IF (ibuff(1:7) == "$WINDOW") THEN
      !     window name for data screen
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      ibuff = ibuff(1:48)
      id = 19
      CALL wmsadi(wdmsfl, clu, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)
   ELSE IF (strfnd(i10, ibuf1, i5, cend) == 0 .AND. ibuf1(1)/="#") THEN
      !     not end of group, directive not importable
      tbuff = "ERROR: The following record is not" // " recognized as a directive."
      WRITE(99, 99002) tbuff
      tbuff = "Record is >> " // ibuff(1:65)
      WRITE(99, 99002) tbuff
      retcod = -150
   END IF
   IF (ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) GOTO 100

   !  lastly, put terminator on WDM file
   i = -1
   CALL wmsadi(wdmsfl, i, gnum, class, id, order, i120, ibuf1, i1, irecl, i0)

   !  end of sequential file?
   IF (strfnd(i10, ibuf1, i5, cend) > 0) cont = 0
   obuff = ibuff(1:40)

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a120)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(1X, a78)

END SUBROUTINE prmsfi


SUBROUTINE prmsit(sucifl, wdmsfl, clu, gnum, class, id, order, ilen, ibuf1, nxtfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Put text from any ID of information on WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: sucifl
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: clu
   INTEGER, INTENT(IN) :: gnum
   INTEGER, INTENT(IN) :: class
   INTEGER, INTENT(IN) :: id
   INTEGER, INTENT(IN) :: order
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(INOUT), DIMENSION(ilen) :: ibuf1
   INTEGER, INTENT(INOUT) :: nxtfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SUCIFL - Fortran unit number for import file
   !  WDMSFL - Fortran unit number for WDM file
   !  CLU    - cluster number on  WDM file
   !  GNUM   - group number to put on WDM file
   !  CLASS  - class of information being stored
   !  ID     - id for portion of group being stored
   !  ORDER  - order of information being stored
   !  ILEN   - length of buffer being stored
   !  IBUF1  - character array of size ILEN to store
   !  NXTFG  - indicator to calling program that buffer
   !           contains new information to process

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: i0, i1, i10, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   INTEGER, DIMENSION(1) :: idum

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10/0, 1, 5, 10/
   DATA cend/"E", "N", "D", " ", "D"/

   !  + + + EXTERNALS + + +
   EXTERNAL wmsadi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   idum(1) = 0

   !       info begins on this line
   IF (lenstr(ilen, ibuf1) > 0) CALL wmsadi(wdmsfl, clu, gnum, class, id, order, ilen, ibuf1, i1, &
         & idum, i0)
   loop_1_1: DO

      !     continue to look for more info
      READ(sucifl, 99001)(ibuf1(i), i = 1, ilen)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(256A1)
      IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. ibuf1(1) == "_" .OR. strfnd(i10, ibuf1, i5, &
            cend)/=0) &
            & THEN
         !        done with this info
         nxtfg = 1
      ELSE
         !        add info
         CALL wmsadi(wdmsfl, clu, gnum, class, id, order, ilen, ibuf1, i1, idum, i0)
      END IF
      IF (nxtfg/=0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE prmsit


SUBROUTINE fspars(fsptxt, cstat, cacces, cform, irecl, names, wdmflg, retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Parse _VALID subdirective for a File type data field
   !  into file elements needed to perform Open.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: fsptxt
   CHARACTER(7), INTENT(OUT) :: cstat
   CHARACTER(10), INTENT(INOUT) :: cacces
   CHARACTER(11), INTENT(OUT) :: cform
   INTEGER, INTENT(INOUT) :: irecl
   CHARACTER(80), INTENT(OUT) :: names
   INTEGER, INTENT(OUT) :: wdmflg
   INTEGER, INTENT(OUT) :: retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FSPTXT - character array of _VALID subdirective text
   !  CSTAT  - character string containing file STATUS
   !  CACCES - character string containing file ACCESS
   !  CFORM  - character string containing file FORMAT
   !  IRECL  - length of record for direct access file
   !  NAMES  - character array of valid file names
   !  WDMFLG - WDM file indicator, for use when opening file
   !     0 - not a WDM file
   !     1 - WDM file
   !  RETCOD - return code
   !        0 - all specs ok
   !     -150 - specification mismatch

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: chacc, chstat
   CHARACTER(4), SAVE :: chform, chname, chrecl

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: ccolon, ccomma
   CHARACTER(4) :: cfmt
   INTEGER :: ipos, llen, lpos, lps2, nampos, nxtspc, tlen
   CHARACTER(20) :: tmpstr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA chname, chform, chrecl, chstat, chacc/"NAME", "FORM", "RECL", "STATUS", "ACCESS"/

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ccolon = ":"
   ccomma = ","
   names = " "
   wdmflg = 0
   retcod = 0

   tlen = zlntxt(fsptxt)

   ipos = 1
   loop_1_2: DO
      !     search through remaining text for next file spec
      lpos = index(fsptxt(ipos:tlen), ccolon)
      IF (lpos > 0) THEN
         !        colon found, something else to process, adjust by IPOS
         lpos = lpos + ipos - 1
         !        parse out element after keyword
         lps2 = index(fsptxt(lpos + 1:tlen), ccomma)
         IF (lps2 == 0) THEN
            !           no comma found, must be at end of specs
            lps2 = tlen + 1
         ELSE
            !           adjust by LPOS offset
            lps2 = lpos + lps2
         END IF
         tmpstr = fsptxt(lpos + 1:lps2 - 1)
         CALL zljust(tmpstr)
         llen = zlntxt(tmpstr)
         IF (index(fsptxt(ipos:lpos - 1), chname) > 0) THEN
            !           valid file NAMEs, put first name in output name buffer
            names(1:llen) = tmpstr(1:llen)
            nampos = llen + 1
            !           see where next specification is
            nxtspc = index(fsptxt(lpos + 1:tlen), ccolon)
            IF (nxtspc > 0) THEN
               !              adjust by LPOS offset
               nxtspc = nxtspc + lpos
               loop_2_1: DO
                  !                 look for more NAMEs
                  !                 parse out any other NAMEs
                  lpos = lps2 + 1
                  lps2 = index(fsptxt(lpos:tlen), ccomma)
                  IF (lps2 == 0) THEN
                     !                    at end of specification text
                     lps2 = tlen + 1
                  ELSE
                     !                    adjust by LPOS offset
                     lps2 = lpos + lps2 - 1
                  END IF
                  IF (lps2 <= nxtspc) THEN
                     !                    more NAMEs to process
                     tmpstr = fsptxt(lpos:lps2 - 1)
                     CALL zljust(tmpstr)
                     llen = zlntxt(tmpstr)
                     IF (llen > 0) THEN
                        !                       add this name to output name buffer
                        names(nampos:nampos) = ","
                        nampos = nampos + 1
                        names(nampos:nampos + llen) = tmpstr(1:llen)
                        nampos = nampos + llen
                     END IF
                  END IF
                  IF (lps2 >= tlen .OR. lps2 >= nxtspc) THEN
                     !               more specifications to parse, reset end position
                     IF (lps2 < tlen) lps2 = lpos - 1
                     EXIT loop_2_1
                  END IF
               END DO loop_2_1
            END IF
         ELSE IF (index(fsptxt(ipos:lpos - 1), chstat) > 0) THEN
            !           file STATUS information
            cstat = tmpstr(1:llen)
         ELSE IF (index(fsptxt(ipos:lpos - 1), chacc) > 0) THEN
            !           file ACCESS information
            cacces = tmpstr(1:llen)
         ELSE IF (index(fsptxt(ipos:lpos - 1), chform) > 0) THEN
            !           file FORMAT information
            cform = tmpstr(1:llen)
         ELSE IF (index(fsptxt(ipos:lpos - 1), chrecl) > 0) THEN
            !           file record length information
            IF (index(tmpstr, "WDM") > 0) THEN
               !              use record length for WDM file depending on machine type
               wdmflg = 1
            ELSE
               !              read record length
               WRITE(cfmt, 99001) llen

               !              + + + OUTPUT FORMATS + + +
               99001 FORMAT("(I", i1, ")")
               READ(tmpstr, cfmt) irecl
            END IF
         ELSE
            !           can't process this keyword
            WRITE(99, *) "Unable to process FILE type field identifier", &
                  &" in _VALID subdirective."
            WRITE(99, *) "Subdirective is >> ", fsptxt(ipos:lpos - 1)
         END IF
         ipos = lps2 + 1
      ELSE
         !        no more separators found, nothing left to parse
         lps2 = tlen
      END IF
      IF (lps2 >= tlen) THEN

         !       direct access file, but no record length specified
         IF (index(cacces, "DIRECT") > 0 .AND. irecl == 0) retcod = -150
         EXIT loop_1_2
      END IF
   END DO loop_1_2

END SUBROUTINE fspars
