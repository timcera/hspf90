!

SUBROUTINE dsnsel(Messfl, Mxdsn, Spsen, Sploc, Spcon, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxdsn
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN) :: Spsen
   CHARACTER(8), INTENT(IN) :: Sploc
   CHARACTER(8), INTENT(IN) :: Spcon
   INTEGER, INTENT(OUT) :: Dsncnt
   INTEGER, INTENT(OUT), DIMENSION(Mxdsn) :: Dsnbuf
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER, DIMENSION(4) :: clen
   CHARACTER(1), DIMENSION(4), SAVE :: cnone
   INTEGER :: cnum, i, i0, i1, i4, i8, ilen, ipos, iret, olen, sclu, sgrp, tlen
   CHARACTER(1), DIMENSION(94) :: ctxt
   INTEGER, DIMENSION(1) :: ival
   INTEGER, EXTERNAL :: strfnd
   EXTERNAL carvar, cvarar, dsmtch, intchr, q1edsc, q1init, qgetct, qsetct, qseti, qstctf, tsespc, &
         & tsparf, zipc, zipi, zrfrsh
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Select data set(s) by specifying scenario, location, and constituent.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     MXDSN  - max number of data sets to select
   !     SPSEN  - scenario specification
   !     SPLOC  - location specification
   !     SPCON  - constituent specification
   !     DSNCNT - count of data sets selected
   !     DSNBUF - array of data-set numbers selected

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i8 = 8
   blnk(1) = " "

   sclu = 201

   cnum = 3
   CALL zipi(cnum, i8, clen)
   clen(4) = 70
   tlen = i8 * cnum + clen(4)
   sgrp = 1
   CALL q1init(Messfl, sclu, sgrp)
   !     set current text field values
   CALL cvarar(i8, Spsen, i8, ctxt(1))
   CALL cvarar(i8, Sploc, i8, ctxt(9))
   CALL cvarar(i8, Spcon, i8, ctxt(17))
   CALL qsetct(cnum, clen, tlen, ctxt)
   !     allow partial name matching
   CALL tsparf(i1)
   !       set current match specs
   100 CALL tsespc(Spsen, Sploc, Spcon)
   !       search for matches
   CALL dsmtch(Mxdsn, Dsncnt, Dsnbuf)
   ival(1) = Dsncnt
   CALL qseti(i1, ival)
   CALL zipc(clen(4), blnk, ctxt(25))
   IF (Dsncnt > 0) THEN
      !         display data-set numbers
      ilen = 5
      ipos = 25
      i = 0
      Loop_1_1: DO
         !           put data-set numbers into text buffer
         i = i + 1
         CALL intchr(Dsnbuf(i), ilen, i1, olen, ctxt(ipos))
         ipos = ipos + olen
         IF (i < Dsncnt) THEN
            !             more data sets to come
            ctxt(ipos) = ","
            ipos = ipos + 2
            IF (ipos > 84) THEN
               !               no more room, use '...'
               ctxt(ipos) = "."
               ipos = ipos + 1
               ctxt(ipos) = "."
               ipos = ipos + 1
               ctxt(ipos) = "."
               i = Dsncnt
            END IF
         END IF
         IF (i >= Dsncnt) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   CALL qstctf(i4, clen(4), ctxt(25))
   CALL zrfrsh(i1)
   CALL q1edsc(iret)
   !       get edited text fields
   CALL qgetct(cnum, clen, tlen, ctxt)
   !         not 'none', use whats in field for spec
   IF (strfnd(i8, ctxt(1), i4, cnone) == 0) CALL carvar(i8, ctxt(1), i8, Spsen)
   !         not 'none', use whats in field for spec
   IF (strfnd(i8, ctxt(9), i4, cnone) == 0) CALL carvar(i8, ctxt(9), i8, Sploc)
   !         not 'none', use whats in field for spec
   IF (strfnd(i8, ctxt(17), i4, cnone) == 0) CALL carvar(i8, ctxt(17), i8, Spcon)
   IF (iret/=1 .AND. iret/=2) GOTO 100

   !     turn off partial name matching flag
   CALL tsparf(i0)

   !       limit count to max allowable
   IF (Dsncnt > Mxdsn) Dsncnt = Mxdsn

END SUBROUTINE dsnsel


SUBROUTINE dsmtch(Mxdsn, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxdsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, DIMENSION(Mxdsn) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER :: i, idsn
   EXTERNAL tsdsm, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Search for data sets matching specified
   !     scenario, location, constituent

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MXDSN  - max number of data sets to select
   !     DSNCNT - number of data sets matching criteria
   !     DSNBUF - array of selected data set numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     init output args
   Dsncnt = 0
   i = 0
   CALL zipi(Mxdsn, i, Dsnbuf)

   idsn = 0
   Loop_1_1: DO
      !       check for next matching data set
      CALL tsdsm(idsn)
      IF (idsn > 0) THEN
         !         found another match
         Dsncnt = Dsncnt + 1
         !           room for more in buffer
         IF (Dsncnt <= Mxdsn) Dsnbuf(Dsncnt) = idsn
         !         resume search starting at next data-set number
         idsn = idsn + 1
      END IF
      IF (idsn == 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE dsmtch
