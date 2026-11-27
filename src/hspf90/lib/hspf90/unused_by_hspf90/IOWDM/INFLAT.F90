!

SUBROUTINE inflat(messfl, wdmfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: maxat = 14
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: wdmfl
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: afmt
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(maxat) :: clen
   INTEGER :: cnum, fdsn, i, i0, i1, i4, i64, ihead, intfg, iret, retcod, rplcfg, sclu, sfile, &
         & sgrp, sorc, tlen
   INTEGER, DIMENSION(3) :: ival
   INTEGER, DIMENSION(2) :: mnsel, mxsel, opval
   CHARACTER(1), DIMENSION(6, maxat) :: sanams
   CHARACTER(1), DIMENSION(64) :: tbuff
   EXTERNAL atflat, atnuds, carvar, cvarar, distop, infree, prntxt, q1edit, q1init, qfclos, &
         & qgetco, qgetct, qgetf, qgeti, qgetop, qgtcob, qgtctf, qsetco, qsetct, qseti, qsetop, &
         & qstctf, qupcas, wddsck, zipc, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Input attributes from a flat file to WDM.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     WDMFL  - Fortran unit number for WDM file

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i64 = 64
   blnk = " "

   sclu = 126

   tlen = 6 * maxat
   CALL zipc(tlen, blnk, sanams)
   afmt = " "
   intfg = 1
   loop_1_3: DO

      !       back here on previous from ensuing screens
      !       specify source flat file
      sgrp = 10
      CALL q1init(messfl, sclu, sgrp)
      !       set attribute entry and data-set procesing options
      i = 2
      CALL zipi(i, i1, mxsel)
      CALL zipi(i, i1, mnsel)
      opval(1) = 1
      opval(2) = intfg + 1
      CALL qsetop(i, i, mxsel, mnsel, opval)
      CALL zstcma(i4, i1)
      CALL q1edit(iret)
      CALL zstcma(i4, i0)
      IF (iret == 1) THEN
         !         continue, get file name
         CALL qgetf(i1, ival)
         sfile = ival(1)
         !         get header lines
         CALL qgeti(i1, ival)
         ihead = ival(1)
         !         get attribute entry option
         i = 2
         CALL qgetop(i, opval)
         sorc = opval(1)
         intfg = opval(2) - 1
         IF (sorc == 1) THEN
            loop_2_1: DO
               !           single entry of attributes
               !             back here on previous from new data set screen
               sgrp = 20
               CALL q1init(messfl, sclu, sgrp)
               !             get next available dsn
               CALL infree(wdmfl, i1, i1, i1, ival(1), retcod)
               !             set data-set number
               CALL qseti(i1, ival)
               !             set data set status and attribute overwrite flag
               ival(1) = 1
               ival(2) = 1
               cnum = 2
               CALL qsetco(cnum, ival)
               !             edit screen
               CALL zstcma(i4, i1)
               CALL q1edit(iret)
               CALL zstcma(i4, i0)
               IF (iret == 1) THEN
                  !               continue, get data-set number
                  CALL qgeti(i1, ival)
                  fdsn = ival(1)
                  !               get data set status and attribute overwrite flag
                  CALL qgetco(cnum, ival)
                  rplcfg = ival(2) - 1
                  afmt = "(A6,V80)"
                  IF (ival(1) == 1) THEN
                     !                 new data set for attributes
                     CALL atnuds(messfl, sclu, wdmfl, fdsn, intfg, iret)
                     IF (iret == 0 .OR. iret == 2) THEN
                        !                   data-set already exists or user wants previous screen
                        IF (iret == 0) THEN
                           !                     tell user DSN already exists
                           sgrp = 41
                           CALL prntxt(messfl, sclu, sgrp)
                        END IF
                        !                   back to Single attribute entry screen
                        iret = -2
                     ELSE IF (intfg == 1) THEN
                        !                   data set created, no interaction for ensuing new data
                        ! sets
                        intfg = 0
                     END IF
                  ELSE
                     !                 old data set, make sure it exists
                     CALL wddsck(wdmfl, fdsn, i, retcod)
                     IF (retcod/=0) THEN
                        !                   data set does not exist
                        sgrp = 43
                        CALL prntxt(messfl, sclu, sgrp)
                        iret = -2
                     END IF
                  END IF
               END IF
               IF (iret/=-2) EXIT loop_2_1
            END DO loop_2_1
         ELSE
            loop_2_2: DO
               !           column entry of attributes
               !             back here on problem with column specs
               sgrp = 30
               CALL q1init(messfl, sclu, sgrp)
               !             set attribute name fields
               cnum = maxat
               i = 6
               CALL zipi(cnum, i, clen)
               tlen = 6 * maxat
               CALL qsetct(cnum, clen, tlen, sanams)
               CALL cvarar(i64, afmt, i64, tbuff)
               !             set format field
               i = maxat + 1
               CALL qstctf(i, i64, tbuff)
               !             set attribute overwrite flag
               ival(1) = 1
               CALL qsetco(i1, ival)
               !             display top of source file
               i = 9
               CALL distop(sfile, ihead, i)
               CALL zstcma(i4, i1)
               CALL q1edit(iret)
               CALL zstcma(i4, i0)
               IF (iret == 1) THEN
                  !               continue, get attribute names
                  CALL qgetct(cnum, clen, tlen, sanams)
                  !               get format
                  i = maxat + 1
                  CALL qgtctf(i, i64, tbuff)
                  !               convert format to upper case
                  CALL qupcas(i64, tbuff)
                  CALL carvar(i64, tbuff, i64, afmt)
                  !               get attribute overwrite flag
                  i = maxat + 2
                  CALL qgtcob(i1, i, ival)
                  rplcfg = ival(1) - 1
                  IF (afmt == " ") THEN
                     !                 can't process w/out format
                     sgrp = 31
                     CALL prntxt(messfl, sclu, sgrp)
                     iret = -2
                  END IF
               END IF
               IF (iret/=-2) EXIT loop_2_2
            END DO loop_2_2
         END IF
         !           time to process attributes
         IF (iret == 1) CALL atflat(messfl, sclu, wdmfl, sfile, ihead, intfg, sorc, fdsn, rplcfg, &
               & maxat, sanams, afmt, iret)
         !         close flat file
         CALL qfclos(sfile, i0)
      ELSE
         !         back to Input screen
         iret = 1
      END IF
      IF (iret/=2) EXIT loop_1_3
   END DO loop_1_3

END SUBROUTINE inflat


SUBROUTINE atflat(messfl, sclu, wdmsfl, sfile, ihead, intfg, sorc, fdsn, rplcfg, maxat, sanams, &
      & afmt, iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: mxsa = 14
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: maxat
   INTEGER :: messfl
   INTEGER :: sclu
   INTEGER :: wdmsfl
   INTEGER, INTENT(IN) :: sfile
   INTEGER, INTENT(IN) :: ihead
   INTEGER, INTENT(IN) :: intfg
   INTEGER, INTENT(IN) :: sorc
   INTEGER, INTENT(IN) :: fdsn
   INTEGER, INTENT(IN) :: rplcfg
   CHARACTER(1), DIMENSION(6, maxat) :: sanams
   CHARACTER(64) :: afmt
   INTEGER, INTENT(INOUT) :: iret
   !
   ! Local variable declarations
   !
   CHARACTER(255) :: buff, lbuff
   CHARACTER(1) :: cblnk
   INTEGER :: cdsn, donfg, dsnpos, i, i0, i1, i6, i78, icnt, ilen, init, ipos, j, lhead, lintfg, &
         & mulcnt, nrval, retcod, rpos, sacnt
   INTEGER, EXTERNAL :: chrint, lenstr
   CHARACTER(1), DIMENSION(78) :: ebuf1
   CHARACTER(78) :: ebuff
   INTEGER, DIMENSION(10) :: ival
   CHARACTER(6) :: lsanam
   CHARACTER(1), DIMENSION(6) :: lsanm1
   REAL, DIMENSION(mxsa) :: rval
   CHARACTER(1), DIMENSION(80) :: sabuf
   INTEGER, DIMENSION(mxsa), SAVE :: saind
   INTEGER, DIMENSION(mxsa) :: salen, satyp
   REAL, DIMENSION(10) :: trval
   EXTERNAL atnuds, chrchr, cvarar, gfmval, qupcas, wdbsac, wdbsai, wdbsar, wdbsgc, wdbsgi, &
         & wdbsgr, wdbsgx, zbldwr, zljust, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process attributes from flat file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     SFILE  - Fortran unit number for source flat file
   !     IHEAD  - number of header lines in source file
   !     INTFG  - interaction flag,
   !              0 - no user interaction, just create new data set
   !             >0 - allow user to specify data-set type and space allocations
   !     SORC   - single (1) or column (2) attribute entry
   !     FDSN   - first data-set number to add attributes to (single entry only)
   !     RPLCFG - replace existing attributes flat
   !              0 - no, 1 -yes
   !     MAXAT  - max number of attributes allowed in column entry
   !     SANAMS - character array of attributes being added (column entry only)
   !     AFMT   - format of attribute values on source file
   !     IRET   - screen exit command code

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(lsanm1, lsanam), (ebuf1, ebuff)

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA saind/mxsa*0/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   i78 = 78
   cblnk = " "
   init = 1
   iret = 1

   IF (sorc == 1) THEN
      !       single attribute entry
      cdsn = fdsn
   ELSE
      !       column attribute entry
      dsnpos = 0
      icnt = 0
      i = 0
      loop_1_1: DO
         i = i + 1
         !         look for next attribute name
         IF (lenstr(i6, sanams(1, i)) > 0) THEN
            !           something in name buffer to process
            icnt = icnt + 1
            !           copy input name to local array and convert to upper case
            CALL chrchr(i6, sanams(1, i), lsanm1)
            CALL qupcas(i6, lsanm1)
            IF (lsanam == "DSN") THEN
               !             data-set numbers are in this column
               dsnpos = icnt
               satyp(icnt) = 0
               WRITE(99, *) "  DSN in positon", icnt
            ELSE
               !             get info about this attribute
               CALL wdbsgx(messfl, lsanm1, saind(icnt), satyp(icnt), salen(icnt))
               IF (saind(icnt) == 0) THEN
                  !               bad attribute
                  icnt = icnt - 1
                  dsnpos = -1
                  !               let user know
                  WRITE(ebuff, 99003) lsanam
                  99003 FORMAT("  Attribute name ", a6, " is unknown.")
                  CALL zbldwr(i78, ebuf1, init, i1, j)
                  init = 0
                  !               kick out of loop
                  i = maxat
               END IF
            END IF
         END IF
         IF (i >= maxat) THEN
            !       final checks
            IF (dsnpos == -1) THEN
               !         bad attribute name, kick out of processing
               WRITE(ebuff, 99004)
               99004 FORMAT("  Correct attribute name(s) and try again.")
               CALL zbldwr(i78, ebuf1, init, i0, j)
               iret = 2
            ELSE IF (dsnpos == 0) THEN
               !         must specify dsn in column mode
               WRITE(ebuff, 99005)
               99005 FORMAT("  Problem, DSN not found in attribue NAMES")
               CALL zbldwr(i78, ebuf1, init, i0, j)
               iret = 2
            ELSE
               !         ok so far, display number of attributes and position of DSN
               mulcnt = icnt
               WRITE(ebuff, 99006) mulcnt - 1, dsnpos
               99006 FORMAT("  Processed", i3, " name(s) of attributes, DSN in pos:", i6)
               !         allow previous in case they want to bail out
               i = 4
               CALL zstcma(i, i1)
               CALL zbldwr(i78, ebuf1, init, i0, iret)
               CALL zstcma(i, i0)
            END IF
            init = 1
            EXIT loop_1_1
         END IF
      END DO loop_1_1
   END IF

   IF (iret == 1) THEN
      !       add attribute values
      ebuff = "Processing attributes on flat file."
      CALL zbldwr(i78, ebuf1, init, i1, iret)
      lintfg = intfg
      donfg = 0
      retcod = 0
      lhead = ihead
      !         get next source file record
      !           skip any header lines
      50 READ(sfile, 99001, end=100) buff

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a255)
      lhead = lhead - 1
      GOTO 150
      !             get here on end of file
      100 donfg = 1
      sacnt = 0
      150 IF (lhead >= 0) GOTO 50
      IF (donfg == 0) THEN
         !           continue with attribute processing
         lbuff = buff
         !           process attribute(s)
         IF (sorc == 1) THEN
            !             processing one attribute per record
            CALL zljust(lbuff)
            IF (lbuff(1:3) == "DSN") THEN
               !               change data set
               lbuff = lbuff(4:255)
               CALL zljust(lbuff)
               ilen = index(lbuff, cblnk)
               cdsn = chrint(ilen - 1, lbuff)
               !               see if data set needs creating
               CALL atnuds(messfl, sclu, wdmsfl, cdsn, lintfg, iret)
               !                 new data set created, no interaction on ensuing new data sets
               IF (iret == 1 .AND. lintfg == 1) lintfg = 0
               saind(1) = -1
            ELSE
               !               another attribute name/value pair
               ilen = index(lbuff, cblnk)
               lsanam = lbuff(1:ilen - 1)
               CALL wdbsgx(messfl, lsanm1, saind(1), satyp(1), salen(1))
            END IF
            IF (saind(1) > 0) THEN
               sacnt = 1
            ELSE
               sacnt = 0
            END IF
         ELSE
            sacnt = mulcnt
         END IF
      END IF
      IF (sacnt > 0) THEN
         !           valid attributes to process, read record containing value(s)
         CALL gfmval(afmt, lbuff, satyp, ival, nrval, rval)
         IF (nrval/=sacnt) THEN
            !             number of values read not the same as number expected
            ebuff = "Number of attribute values read differs " // "from number defined by FORMAT."
            CALL zbldwr(i78, ebuf1, init, i1, j)
            init = 0
         ELSE
            IF (sorc == 2) THEN
               !               get data-set number for this record of attribute values
               cdsn = rval(dsnpos)
               !               see if data set needs creating
               CALL atnuds(messfl, sclu, wdmsfl, cdsn, lintfg, iret)
               !                 new data set created, no interaction on ensuing new data sets
               IF (iret == 1 .AND. lintfg == 1) lintfg = 0
            END IF
            icnt = 1
            rpos = 1
            loop_1_2: DO
               !               process next value from buffer
               IF (satyp(icnt) == 0) THEN
                  !                 data-set number, skip to next value
                  rpos = rpos + 1
               ELSE IF (satyp(icnt) == 1) THEN
                  !                 integer attribute, see if it already is on this data set
                  CALL wdbsgi(wdmsfl, cdsn, saind(icnt), salen(icnt), ival, retcod)
                  IF (retcod == -107 .OR. rplcfg == 1) THEN
                     !                   ok to store attribute on data set
                     DO i = 1, salen(icnt)
                        !                     process attribute values
                        ival(i) = rval(rpos + i - 1)
                     END DO
                     CALL wdbsai(wdmsfl, cdsn, messfl, saind(icnt), salen(icnt), ival, retcod)
                  END IF
                  rpos = rpos + salen(icnt)
               ELSE IF (satyp(icnt) == 2) THEN
                  !                 real attribute, see if it already is on this data set
                  CALL wdbsgr(wdmsfl, cdsn, saind(icnt), salen(icnt), trval, retcod)
                  !                   ok to store attribute on data set
                  IF (retcod == -107 .OR. rplcfg == 1) CALL wdbsar(wdmsfl, cdsn, messfl, saind(icnt&
                        ) &
                        & , salen(icnt), rval(rpos), retcod)
                  rpos = rpos + salen(icnt)
               ELSE IF (satyp(icnt) == 3) THEN
                  !                 character attribute, see if it already is on this data set
                  CALL wdbsgc(wdmsfl, cdsn, saind(icnt), salen(icnt), sabuf, retcod)
                  IF (retcod == -107 .OR. rplcfg == 1) THEN
                     !                   ok to store attribute on data set
                     ilen = mod(int(rval(rpos)), 100)
                     ipos = int(rval(rpos) / 100)
                     CALL cvarar(ilen, lbuff(ipos:ipos + ilen - 1), salen(icnt), sabuf)
                     CALL wdbsac(wdmsfl, cdsn, messfl, saind(icnt), salen(icnt), sabuf, retcod)
                  END IF
                  rpos = rpos + 1
               END IF
               icnt = icnt + 1
               IF (icnt > sacnt) EXIT loop_1_2
            END DO loop_1_2
         END IF
      ELSE IF (donfg == 0 .AND. saind(1) == 0) THEN
         !           unknown attribute
         retcod = 1
      END IF

      IF (retcod/=0) THEN
         !           problem writing out attributes
         WRITE(ebuff, 99002) lsanam, retcod

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT("  Problem adding attribute ", a6, "   RETCOD ", i4)
         CALL zbldwr(i78, ebuf1, init, i1, j)
         init = 0
         retcod = 0
      END IF
      IF (donfg == 0) GOTO 50
      ebuff = "Completed processing of attributes from source file."
      CALL zbldwr(i78, ebuf1, init, i0, j)
   END IF

END SUBROUTINE atflat


SUBROUTINE atnuds(messfl, sclu, wdmfl, dsn, intfg, iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: messfl
   INTEGER :: sclu
   INTEGER :: wdmfl
   INTEGER :: dsn
   INTEGER, INTENT(IN) :: intfg
   INTEGER, INTENT(INOUT) :: iret
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: dstype, ndp, nsa, nsasp
   INTEGER :: i, i0, i1, idum, retcod, sgrp
   INTEGER, DIMENSION(3) :: ival
   EXTERNAL pmxtxi, q1edit, q1init, qgetco, qgeti, qsetco, qseti, wddsck, wdlbax, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Create new data set DSN if it does not exist already.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMFL  - Fortran unit number for WDM file
   !     DSN    - number of data set being created
   !     INTFG  - interaction flag,
   !              0 - no user interaction, just create new data set
   !             >0 - allow user to specify data-set type and space allocations
   !     IRET   - user exit command value from screen OR
   !              indicator that DSN already exists (IRET = 0)

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA dstype, nsa, nsasp, ndp/1, 100, 120, 10/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   CALL wddsck(wdmfl, dsn, idum, retcod)
   IF (retcod/=0 .AND. intfg > 0) THEN
      !       data set does not exist, get parameters for creating it
      sgrp = 42
      ival(1) = dsn
      CALL pmxtxi(messfl, sclu, sgrp, i1, i1, -i1, i1, ival)
      CALL zmnsst
      sgrp = 40
      CALL q1init(messfl, sclu, sgrp)
      !       set data-set type
      ival(1) = dstype
      i = 1
      CALL qsetco(i, ival)
      !       set pointer values
      ival(1) = nsa
      ival(2) = nsasp
      ival(3) = ndp
      i = 3
      CALL qseti(i, ival)
      !       allow previous
      i = 4
      CALL zstcma(i, i1)
      CALL q1edit(iret)
      !       turn off previous
      CALL zstcma(i, i0)
      IF (iret == 1) THEN
         !         get data-set type
         i = 1
         CALL qgetco(i, ival)
         dstype = ival(1)
         i = 3
         CALL qgeti(i, ival)
         nsa = ival(1)
         nsasp = ival(2)
         ndp = ival(3)
      ELSE
         !         set return code to not create new data set
         retcod = 0
      END IF
   ELSE IF (retcod == 0) THEN
      !       data set already exists can't create it
      retcod = 0
      iret = 0
   END IF

   IF (retcod/=0) THEN
      !       create new data set
      i = 1
      CALL wdlbax(wdmfl, dsn, dstype, i, i, nsa, nsasp, ndp, idum)
   END IF

END SUBROUTINE atnuds
