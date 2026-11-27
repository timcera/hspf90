!

SUBROUTINE inaloc(messfl, fe, wname, alloc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: fe
   CHARACTER(16), INTENT(IN) :: wname
   INTEGER, INTENT(INOUT), DIMENSION(5) :: alloc
   !
   ! Local variable declarations
   !
   INTEGER :: again, len, num, rtcmnd, sgrp, space
   INTEGER, DIMENSION(5), SAVE :: allocd
   INTEGER, SAVE :: alocmx, sclu
   EXTERNAL copyi, prntxt, q1edit, q1init, qgeti, qseti, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allocate pointer space for a new data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WNAME  - window name
   !     FE     - Fortran unit number for messages and warnings
   !     ALLOC  - array containing space allocations
   !              (1) number of attributes (nsa)
   !              (2) total space for attributes (nsasp)
   !              (3) number of group pointers (ndp)
   !              (4) number of upward pointers (ndn)
   !              (5) number of downward pointers (nup)

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     ALLOCD - default allocation
   !     ALOCMX - maximum space to allor for pointers and attributes
   !     AGAIN  - indicator to repeat question
   !              0 - do not repeat
   !              1 - repeat question

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                   nsa nsasp ndp ndn nup
   DATA allocd/50, 90, 150, 1, 1/
   DATA sclu, alocmx/104, 400/

   !     + + + END SPECIFICATIONS + + +

   IF (alloc(1) == 0) THEN
      !       initialize allocation to defaults
      len = 5
      CALL copyi(len, allocd, alloc)
   END IF
   loop_1_1: DO
      !       set window name
      CALL zwnset(wname)
      !       ask user for space allocation
      again = 0
      sgrp = 21
      CALL q1init(messfl, sclu, sgrp)
      num = 3
      CALL qseti(num, alloc)
      CALL q1edit(rtcmnd)
      IF (rtcmnd == 1) THEN
         !         user wants to continue, get values
         CALL qgeti(num, alloc)
         !         check allocation for problems
         space = 2 * alloc(1) + alloc(2) + alloc(3)
         IF (space > alocmx .AND. alloc(1) > alloc(2)) THEN
            !           total space exceeded, # attributes exceeds attribute space
            sgrp = 25
            CALL prntxt(messfl, sclu, sgrp)
            again = 1
         ELSE IF (space < alocmx) THEN
            !           total space exceeded
            sgrp = 26
            CALL prntxt(messfl, sclu, sgrp)
            again = 1
         ELSE IF (alloc(1) > alloc(2)) THEN
            !           # attributes exceeds attribute space
            sgrp = 27
            CALL prntxt(messfl, sclu, sgrp)
            again = 1
         END IF
      ELSE
         !         user does not want to contiue
         again = 0
      END IF
      IF (again/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inaloc


SUBROUTINE inbca(messfl, wdmfl, fe, dsn, abval, kndx, index, abndx, abname, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: kndx
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER, INTENT(IN) :: fe
   INTEGER :: dsn
   REAL, DIMENSION(kndx) :: abval
   INTEGER, INTENT(IN), DIMENSION(kndx) :: index
   INTEGER, DIMENSION(200) :: abndx
   CHARACTER(1), INTENT(IN), DIMENSION(6, 200) :: abname
   INTEGER, INTENT(INOUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: i, k, len, ndx, ret
   EXTERNAL wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Write basin characteristics attriubes to data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMFL  - Fortran unit number of the wdm data file
   !     FE     - Fortran unit number for summary ouput,
   !     DSN    - data-set number for the attributes
   !     ABVAL  - values of attributes to be added
   !     KNDX   - number of attributes to be added
   !     INDEX  - array of pointers to the ABNDX array for attribute
   !              index numbers
   !     ABNDX  - array containing the corresponding attribute index
   !              number for the 200 basin characteristics
   !     ABNAME - array containing the corresponding attribute name
   !              for the 200 basin characteristics
   !     RETC   - return code

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC   - return code from putting attributes
   !               -81 - data set does not exist
   !              -102 - attribute already in data set
   !              -103 - no room in data set for attribute
   !              -104 - data present, can't update attribute
   !              -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     write out heading and dsn
   WRITE(fe, 99001) dsn

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(//, 2X, "DSN", i6, ":    adding basin characteristics ", "attributes", //, 2X, &
         &"              Name    Value")

   !     add basin characteristics attributes
   retc = 0
   len = 1
   DO k = 1, kndx
      ndx = index(k)
      CALL wdbsar(wdmfl, dsn, messfl, abndx(ndx), len, abval(k), ret)
      IF (ret == 0) THEN
         !         document the add
         WRITE(fe, 99002)(abname(i, ndx), i = 1, 6), abval(k)
         99002 FORMAT(2X, "              ", 6A1, 2X, g12.6)
      ELSE
         !         error in putting attribute
         WRITE(fe, 99003)(abname(i, ndx), i = 1, 6), ret, abval(k)
         99003 FORMAT(2X, "    --->      ", 6A1, 2X, "return code = ", i3, ",  value =", g12.6)
         retc = retc + 1
      END IF
   END DO

END SUBROUTINE inbca


SUBROUTINE insvtb(messfl, wdmfl, dsn, mxcol, mxrow, trbuff, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: mxcol
   INTEGER, INTENT(IN) :: mxrow
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: dsn
   REAL, DIMENSION(mxcol, mxrow) :: trbuff
   INTEGER, INTENT(INOUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: aclu, afld, agrp, aspa, nrows, ret, tfld, tgrppt, tspa
   INTEGER, DIMENSION(30) :: acol, alen, tcol, tlen
   INTEGER, DIMENSION(4) :: anum, tnum
   CHARACTER(1), DIMENSION(30) :: atyp, ttyp
   INTEGER, SAVE :: datflg, ffld, frow, tabid, tbclu, tbgrp
   CHARACTER(1), DIMENSION(2), SAVE :: mfid
   CHARACTER(16) :: tnam
   EXTERNAL wdtbtm, wtbput
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the table array to a table data set.
   !     Warning and error messages are written to Fortran unit 99.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of file containig the description
   !              of the table template
   !     WDMFL  - Fortran unit number of the wdm file
   !     DSN    - data-set number for data
   !     RETC   - return code
   !              0 - successful

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA mfid, tabid, tbclu, tbgrp, datflg, frow, ffld/"X", "X", 1, 20, 1, 1, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   retc = 0
   !     add table template to data set
   CALL wdtbtm(messfl, mfid, tbclu, tbgrp, wdmfl, dsn, tabid, npt, tfld, tnum, ttyp, tlen, tcol, &
         & tspa, tnam, tgrppt, afld, anum, atyp, alen, acol, aspa, aclu, agrp, ret)
   IF (ret/=0) THEN
      !       problem adding template
      retc = ret
      WRITE(99, 99001) dsn, wdmfl, tabid, npt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, "in insvtb, after call to wdtbtm", /, 1X, "         ", i5, " = dsn", /, 1X, &
            &"         ", i5, " = wdmfl", /, 1X, "         ", i5, " = tabid", /, 1X, &
            "         ", &
            & i5, " = npt")
      WRITE(99, 99002) messfl, mfid, tbclu, tbgrp
      99002 FORMAT(1X, "         ", i5, " = messfl", /, 1X, "         ", 2A1, "= mfid"/, 1X, &
            &"         ", i5, " = tbclu", /, 1X, "         ", i5, " = tbgrp")
      WRITE(99, 99003) retc
      99003 FORMAT(1X, "         ", i5, " = retc")
   ELSE
      !       template added, now add table
      nrows = npt
      tfld = 14
      CALL wtbput(wdmfl, dsn, tnam, tabid, datflg, frow, nrows, ffld, tfld, trbuff, ret)
      !         problem adding table of data
      IF (ret/=0) retc = ret
   END IF

END SUBROUTINE insvtb


SUBROUTINE inrdst(messfl, lpth, pthnam, flag, sta, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(IN) :: flag
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER :: dsn
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(2), SAVE :: clen
   INTEGER, SAVE :: cnum, iwrt, justl, kount, maxl, sclu, scnic, scnin, sgrp
   CHARACTER(1), DIMENSION(20) :: ctxt
   INTEGER :: i, len, leno
   EXTERNAL intchr, pmxtxa, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Prints a status report to screen for the input process.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of the message file
   !     LPTH   - number of window paths
   !     PTHNAM - array of window paths
   !     FLAG   - indicator flag for status updating
   !              1 - new status
   !              2 - continue status
   !     STA    - station being processed
   !     DSN    - date set being processed

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALZATIONS + + +
   DATA sclu, sgrp, maxl, scnin, scnic, iwrt, cnum, clen, justl/104, 5, 1, 1, -1, 1, 2, 15, 5, &
         & 1/
   DATA kount/0/

   !     + + + END SPECIFICATIONS + + +

   !     get text for write
   READ(sta, 99001)(ctxt(i), i = 1, 15)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(15A1)
   len = 5
   CALL intchr(dsn, len, justl, leno, ctxt(16))
   !     write message
   IF (flag == 1 .OR. kount > 49) THEN
      !       new status or full screen buffer
      CALL zwnsop(lpth, pthnam)
      CALL pmxtxa(messfl, sclu, sgrp, maxl, scnin, iwrt, cnum, clen, ctxt)
      kount = 1
   ELSE IF (flag == 2) THEN
      !       continue status
      CALL pmxtxa(messfl, sclu, sgrp, maxl, scnic, iwrt, cnum, clen, ctxt)
      kount = kount + 1
   END IF

END SUBROUTINE inrdst
