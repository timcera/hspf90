!

SUBROUTINE hgetia(Itmnam, Num, Idno, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN), DIMENSION(Num) :: Idno
   INTEGER, INTENT(OUT), DIMENSION(Num) :: Ival
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hgeti
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get an integer item from hspf card image data structure
   !     for all operations of one type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     NUM    - number of ids to get data for
   !     IDNO   - ids to get data for
   !     IVAL   - array of integer values retrieved

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       get value from hspf data structure for each operation
      CALL hgeti(Itmnam, Idno(i), Ival(i))
   END DO

END SUBROUTINE hgetia


SUBROUTINE hgeti(Itmnam, Idno, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(OUT) :: Ival
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint
   CHARACTER(80) :: ctxt
   INTEGER :: idum, len
   EXTERNAL hget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get one integer item from hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     IDNO   - id to get data for
   !     IVAL   - integer value retrieved

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL hget(Itmnam, Idno, idum, len, ctxt)
   Ival = chrint(len, ctxt)

END SUBROUTINE hgeti


SUBROUTINE hgetra(Itmnam, Num, Idno, Idum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN), DIMENSION(Num) :: Idno
   INTEGER, INTENT(IN) :: Idum
   REAL, INTENT(OUT), DIMENSION(Num) :: Rval
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hgetr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get a real item from hspf card image data structure
   !     for all operations of one type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     NUM    - number of ids to get data for
   !     IDNO   - ids to get data for
   !     RVAL   - array of real values retrieved
   !     IDUM   - dummy integer value used to pass oper id when needed

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       get value from hspf data structure for each operation
      CALL hgetr(Itmnam, Idno(i), Idum, Rval(i))
   END DO

END SUBROUTINE hgetra


SUBROUTINE hgetr(Itmnam, Idno, Idum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Idum
   REAL, INTENT(OUT) :: Rval
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: chrdec
   CHARACTER(80) :: ctxt
   INTEGER :: len
   EXTERNAL hget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get one real item from hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     IDNO   - ids to get data for
   !     RVAL   - real value retrieved
   !     IDUM   - dummy integer value used to pass oper id when needed

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get value from hspf data structure
   CALL hget(Itmnam, Idno, Idum, len, ctxt)
   Rval = chrdec(len, ctxt)

END SUBROUTINE hgetr


SUBROUTINE hgetca(Itmnam, Num, Idno, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN), DIMENSION(Num) :: Idno
   CHARACTER(*), INTENT(OUT), DIMENSION(Num) :: Ctxt
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hgetc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get a character item from hspf card image data structure
   !     for all operations of this type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     IDNO   - ids to get data for
   !     CTXT   - character value retrieved
   !     NUM    - number of values to retrieve

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       get value from hspf data structure for each operation
      CALL hgetc(Itmnam, Idno(i), Ctxt(i))
   END DO

END SUBROUTINE hgetca


SUBROUTINE hgetc(Itmnam, Idno, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(IN) :: Idno
   CHARACTER(*), INTENT(OUT) :: Ctxt
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctmp
   INTEGER :: idum, len
   EXTERNAL hget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get one character item from hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     IDNO   - ids to get data for
   !     CTXT   - character value retrieved

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   WRITE(99, *) "in hgetc, looking for ", Itmnam, Idno
   !     get value from hspf data structure
   CALL hget(Itmnam, Idno, idum, len, ctmp)
   Ctxt = ctmp(1:len)

END SUBROUTINE hgetc


SUBROUTINE hputia(Itmnam, Num, Idno, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8) :: Itmnam
   INTEGER, DIMENSION(Num) :: Idno
   INTEGER, DIMENSION(Num) :: Ival
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hputi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put an integer item from hspf card image data structure
   !     for all operations of one type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to put to data structure
   !     NUM    - number of ids to put
   !     IDNO   - ids to put data for
   !     IVAL   - array of integer values to put

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       put value to hspf data structure for each operation
      CALL hputi(Itmnam, Idno(i), Ival(i))
   END DO

END SUBROUTINE hputia


SUBROUTINE hputi(Itmnam, Idno, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Itmnam
   INTEGER :: Idno
   INTEGER :: Ival
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(20) :: cstr1
   CHARACTER(80) :: ctxt
   INTEGER :: i, i0, idum, ilen, vtype
   EXTERNAL carvar, hput, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put one integer item to hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to put to data structure
   !     IDNO   - id to put data for
   !     IVAL   - integer value put to data structure

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   ilen = 20
   CALL intchr(Ival, ilen, i0, i, cstr1)
   ctxt = " "
   CALL carvar(ilen, cstr1, ilen, ctxt)
   vtype = 1
   CALL hput(Itmnam, Idno, idum, vtype, ctxt)

END SUBROUTINE hputi


SUBROUTINE hputra(Itmnam, Num, Idno, Idum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8) :: Itmnam
   INTEGER, DIMENSION(Num) :: Idno
   INTEGER :: Idum
   REAL, DIMENSION(Num) :: Rval
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hputr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put a real item from hspf card image data structure
   !     for all operations of one type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to put to data structure
   !     NUM    - number of ids to put data for
   !     IDNO   - ids to put data for
   !     RVAL   - array of real values to put
   !     IDUM   - dummy integer value used to pass oper id when needed

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       put value to hspf data structure for each operation
      CALL hputr(Itmnam, Idno(i), Idum, Rval(i))
   END DO

END SUBROUTINE hputra


SUBROUTINE hputr(Itmnam, Idno, Idum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Itmnam
   INTEGER :: Idno
   INTEGER :: Idum
   REAL :: Rval
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(20) :: cstr1
   CHARACTER(80) :: ctxt
   INTEGER :: i, i0, ilen, vtype
   EXTERNAL carvar, decchr, hput
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get one real item from hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to get from data structure
   !     IDNO   - ids to get data for
   !     RVAL   - real value to put
   !     IDUM   - dummy integer value used to pass oper id when needed

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   ilen = 20
   CALL decchr(Rval, ilen, i0, i, cstr1)
   ctxt = " "
   CALL carvar(ilen, cstr1, ilen, ctxt)
   !     put value to hspf data structure
   vtype = 2
   CALL hput(Itmnam, Idno, Idum, vtype, ctxt)

END SUBROUTINE hputr


SUBROUTINE hputca(Itmnam, Num, Idno, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(8) :: Itmnam
   INTEGER, DIMENSION(Num) :: Idno
   CHARACTER(*), DIMENSION(Num) :: Ctxt
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL hputc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put a character item to hspf card image data structure
   !     for all operations of this type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to put to data structure
   !     IDNO   - ids to put data for
   !     CTXT   - character value to put
   !     NUM    - number of values to put

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      !       put value to hspf data structure for each operation
      CALL hputc(Itmnam, Idno(i), Ctxt(i))
   END DO

END SUBROUTINE hputca


SUBROUTINE hputc(Itmnam, Idno, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Itmnam
   INTEGER :: Idno
   CHARACTER(*), INTENT(IN) :: Ctxt
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctmp
   INTEGER :: idum, vtype
   EXTERNAL hput
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put one character item to hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - name of item to put to data structure
   !     IDNO   - ids to put data for
   !     CTXT   - character value to put

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ctmp = " "
   ctmp = Ctxt
   !     put value to hspf data structure
   vtype = 3
   CALL hput(Itmnam, Idno, idum, vtype, ctmp)

END SUBROUTINE hputc


SUBROUTINE hput(Litem, Idno, Idum, Vtype, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMESFL.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Litem
   INTEGER :: Idno
   INTEGER :: Idum
   INTEGER, INTENT(IN) :: Vtype
   CHARACTER(80) :: Ctxt
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: blkid, erec, isav, itab, len, operno, srec, stpos
   CHARACTER(80), SAVE :: cdef
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(80) :: ctmp, ucibf
   INTEGER :: dsn, found, i, i0, i1, i10, i20, i4, ifield, istart, itmp, just, key, reccnt, sclu, &
         & sgrp, terec, tlen, tsrec
   CHARACTER(8), SAVE :: itmnam
   CHARACTER(4) :: memnam, wdid
   CHARACTER(6) :: opname
   REAL :: rtmp
   INTEGER, DIMENSION(10) :: sedat
   CHARACTER(12) :: tname
   EXTERNAL addbat, carvar, cvarar, decchr, delblk, delkwd, deluci, getse, getuci, hgetlc, intchr, &
         & preuci, putuci, repuci, wid2ua
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put an item to hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LITEM  - name of item to put to data structure
   !     IDNO   - id number of specific operation desired
   !     IDUM   - dummy integer value used to pass oper id when needed
   !     VTYPE  - variable type 1-integer,2-real,3-character
   !              if -1 drop this type of record
   !     CTXT   - text of data item

   !     + + + INCLUDE FILES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + SAVES + + +
   !     CDEF   - character string containing default values
   !     OPERNO - operation number (0 if not an operation)
   !     LEN    - actual length to write
   !     STPOS  - starting position to write
   !     SREC   - starting record of this table
   !     EREC   - ending record of this table
   !     BLKID  - block id (global-2,opnseq-3,operation-100)
   !     ITAB   - current operation table number, also used as flag
   !     ISAV   - int value to save for future calculations, used for
   !              storing ingrp time step for ext targs mfactr

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA itmnam/"        "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i10 = 10
   i20 = 20

   IF (Litem/=itmnam) THEN
      !       first time through for this item name,
      !       look up this name in data dictionary to find out details
      itmnam = Litem
      CALL hgetlc(itmnam, blkid, operno, len, stpos, cdef, itab, sgrp, ifield)
      !       get starting and ending keys
      IF (blkid/=100) THEN
         !         not an operation table
         CALL getse(blkid, i1, srec, erec)
      ELSE
         !         an operation table
         i = operno * 1000 + itab
         CALL getse(i, i1, srec, erec)
      END IF
   END IF

   !     start here if not first time through for this item
   IF (blkid == 100) THEN
      !       operation table to put
      IF (srec/=0) THEN
         !         this table exists
         key = srec
         CALL getuci(i0, key, ucibf)
         found = 0
         Loop_1_1: DO
            !           look at starting number for this record
            WRITE(99, *) "In HPUT ", ucibf
            READ(ucibf, 99001) istart

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(i5, 75X)
            IF (istart == Idno) THEN
               !             yes, this is the one we want
               !             write desired info
               IF (Vtype == 1 .OR. Vtype == 2) THEN
                  !               integer or real value right justified
                  ucibf(stpos:stpos + len - 1) = Ctxt(20 - len + 1:20)
               ELSE IF (Vtype == 3) THEN
                  !               character left justified
                  ucibf(stpos:stpos + len - 1) = Ctxt(1:len)
               END IF
               found = 1
               !             replace this record in memory
               CALL repuci(key, ucibf)
            END IF
            !           get next record
            CALL getuci(i0, key, ucibf)
            IF (key == erec .OR. found/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   ELSE IF (blkid == 2) THEN
      !       put info to global block
      key = srec
      CALL getuci(i0, key, ucibf)
      IF (len == 80) THEN
         !         put description
         ucibf = Ctxt
         !         replace this record in memory
         CALL repuci(key, ucibf)
      ELSE IF (len == 30) THEN
         !         put dates and times
         CALL getuci(i0, key, ucibf)
         READ(ucibf, 99002) sedat
         99002 FORMAT(10X, i8, 4(1X, i2), 5X, i8, 4(1X, i2))
         CALL cvarar(len, Ctxt, len, cstr1)
         i = 5
         sedat(1) = chrint(i, cstr1(1))
         sedat(2) = chrint(i, cstr1(6))
         sedat(3) = chrint(i, cstr1(11))
         sedat(6) = chrint(i, cstr1(16))
         sedat(7) = chrint(i, cstr1(21))
         sedat(8) = chrint(i, cstr1(26))
         WRITE(ucibf, 99004) sedat

         !     + + + OUTPUT FORMATS + + +
         99004 FORMAT(2X, "START   ", i8, 4(1X, i2), "  END", i8, 4(1X, i2))
         CALL repuci(key, ucibf)
      END IF
   ELSE IF (blkid == 5) THEN
      !       external sources, put if evap or prec considered
      IF (Vtype/=-1) THEN
         !         add a record for wdm to rchres connection
         IF (srec == 0) THEN
            !           ext sources block does not exist, add it
            sclu = 53
            sgrp = 150
            tname = "EXT SOURCES "
            CALL addbat(MESSFL, sclu, sgrp, blkid, i0, tname, srec, erec)
         END IF
         IF (stpos == -1) THEN
            !           want a precip record
            ucibf = "WDM        PRCP     ENGL                " // &
                  &"   RCHRES         EXTNL  PREC           "
         ELSE IF (stpos == -2) THEN
            !           add a evap record
            ucibf = "WDM        EVAP     ENGL                " // &
                  &"   RCHRES         EXTNL  POTEV          "
         END IF
         !         put target rchres id into record
         ucibf(50:50 + len - 1) = Ctxt(20 - len + 1:20)
         !         put wdm data set num into record
         CALL wid2ua(i0, Idno, i, dsn, wdid)
         CALL intchr(dsn, i4, i0, i, cstr1)
         CALL carvar(i4, cstr1, i4, ctmp)
         ucibf(7:10) = ctmp(1:4)
         ucibf(1:4) = wdid(1:4)
         key = erec
         CALL preuci(key)
         CALL putuci(ucibf, i1, key)
         !         drop this type of record
      ELSE IF (srec/=0) THEN
         !           this table exists
         key = srec
         CALL getuci(i0, key, ucibf)
         reccnt = 0
         IF (key/=erec) THEN
            Loop_1_2: DO
               !             we're not at end
               !               look for a wdm to reach record
               IF (ucibf(1:3) == "WDM" .AND. ucibf(44:49) == "RCHRES") THEN
                  !                 drop this record
                  CALL deluci(key)
               ELSE
                  !                 count number of records left
                  reccnt = reccnt + 1
               END IF
               !               get next record
               CALL getuci(i0, key, ucibf)
               IF (key == erec) EXIT Loop_1_2
            END DO Loop_1_2
         END IF
         IF (reccnt == 0) THEN
            !             no records left in this block, delete it
            CALL delblk(blkid)
            CALL delkwd(blkid)
            srec = 0
            erec = 0
         END IF
      END IF
   ELSE IF (blkid == 7) THEN
      !       network block
      IF (stpos == 0) THEN
         !         delete old reach to reach connections
         IF (srec/=0) THEN
            !           this table exists
            key = srec
            CALL getuci(i0, key, ucibf)
            IF (key/=erec) THEN
               Loop_1_3: DO
                  !             we're not at end
                  !               look for a reach to reach record
                  !                 drop this record
                  IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") CALL deluci(key)
                  !               get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == erec) EXIT Loop_1_3
               END DO Loop_1_3
            END IF
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               key = tsrec
               CALL getuci(i0, key, ucibf)
               IF (key/=erec) THEN
                  Loop_1_4: DO
                     !               we're not at end
                     !                 look for a reach to reach record
                     !                   drop this record
                     IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") CALL deluci(key)
                     !                 get next record
                     CALL getuci(i0, key, ucibf)
                     IF (key == erec) EXIT Loop_1_4
                  END DO Loop_1_4
               END IF
            END IF
         END IF
      ELSE IF (stpos == 7) THEN
         !         put source/target of reach to reach connections
         IF (srec/=0) THEN
            !           this table exists
            ucibf = "RCHRES     HYDR   ROVOL  1              " // &
                  &"   RCHRES         EXTNL  IVOL           "
            ucibf(stpos:stpos + len - 1) = Ctxt(20 - len + 1:20)
            !           put target rchres id into record
            CALL intchr(Idno, i4, i0, i, cstr1)
            CALL carvar(i4, cstr1, i4, ctmp)
            ucibf(50:53) = ctmp(1:4)
            key = erec
            CALL preuci(key)
            CALL putuci(ucibf, i1, key)
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               ucibf = "RCHRES     HYDR   ROVOL  1              " // &
                     &"   RCHRES         EXTNL  IVOL           "
               !             put source id in
               ucibf(stpos:stpos + len - 1) = Ctxt(20 - len + 1:20)
               !             put target rchres id into record
               CALL intchr(Idno, i4, i0, i, cstr1)
               CALL carvar(i4, cstr1, i4, ctmp)
               ucibf(50:53) = ctmp(1:4)
               key = erec
               CALL preuci(key)
               CALL putuci(ucibf, i1, key)
            END IF
         END IF
      ELSE IF (stpos == 29) THEN
         !         put reaches with this perlnd/implnd as source for land areas
         IF (itab == -1) THEN
            opname = "PERLND"
            memnam = "PERO"
         ELSE IF (itab == -2) THEN
            opname = "IMPLND"
            memnam = "SURO"
         END IF
         IF (Vtype == -1) THEN
            !           drop this type of record
            IF (srec/=0) THEN
               !             this table exists
               key = srec
               CALL getuci(i0, key, ucibf)
               IF (key/=erec) THEN
                  Loop_1_5: DO
                     !               we're not at end
                     !                 look for a perlnd/implnd to reach record
                     !                   drop this record
                     IF (ucibf(1:6) == opname .AND. ucibf(19:22) == memnam .AND. ucibf(44:49) &
                           &== "RCHRES") CALL deluci(key)
                     !                 get next record
                     CALL getuci(i0, key, ucibf)
                     IF (key == erec) EXIT Loop_1_5
                  END DO Loop_1_5
               END IF
            ELSE
               !             look in schematic block
               itmp = 10
               CALL getse(itmp, i1, tsrec, terec)
               IF (tsrec/=0) THEN
                  !               this table exists
                  key = tsrec
                  CALL getuci(i0, key, ucibf)
                  IF (key/=erec) THEN
                     Loop_1_6: DO
                        !                 we're not at end
                        !                   look for a perlnd/implnd to reach record
                        !                     drop this record
                        IF (ucibf(1:6) == opname .AND. ucibf(19:22) == memnam .AND. ucibf(44:49) &
                              &== "RCHRES") CALL deluci(key)
                        !                   get next record
                        CALL getuci(i0, key, ucibf)
                        IF (key == erec) EXIT Loop_1_6
                     END DO Loop_1_6
                  END IF
               END IF
            END IF
            !           put perlnd/implnd to reach record
         ELSE IF (srec/=0) THEN
            !             this table exists
            IF (itab == -1) THEN
               ucibf = "PERLND     PWATER PERO                  " // &
                     &"   RCHRES         EXTNL  IVOL           "
            ELSE IF (itab == -2) THEN
               ucibf = "IMPLND     IWATER SURO                  " // &
                     &"   RCHRES         EXTNL  IVOL           "
            END IF
            CALL cvarar(i20, Ctxt, i20, cstr1)
            rtmp = chrdec(i20, cstr1)
            IF (rtmp > 0.0) THEN
               !               we have a connection here
               tlen = 10
               ucibf(stpos:stpos + tlen - 1) = Ctxt(20 - tlen + 1:20)
               !               put implnd/perlnd id into record
               CALL intchr(Idum, i4, i0, i, cstr1)
               CALL carvar(i4, cstr1, i4, ctmp)
               ucibf(7:10) = ctmp(1:4)
               !               put rchres id into record
               CALL intchr(Idno, i4, i0, i, cstr1)
               CALL carvar(i4, cstr1, i4, ctmp)
               ucibf(50:53) = ctmp(1:4)
               key = erec
               CALL preuci(key)
               CALL putuci(ucibf, i1, key)
            END IF
         ELSE
            !             look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !               this table exists
               IF (itab == -1) THEN
                  ucibf = "PERLND     PWATER PERO                  " // &
                        &"   RCHRES         EXTNL  IVOL           "
               ELSE IF (itab == -2) THEN
                  ucibf = "IMPLND     IWATER SURO                  " // &
                        &"   RCHRES         EXTNL  IVOL           "
               END IF
               CALL cvarar(i20, Ctxt, i20, cstr1)
               rtmp = chrdec(i20, cstr1)
               IF (rtmp > 0.0) THEN
                  !                 we have a connection here
                  tlen = 10
                  ucibf(stpos:stpos + tlen - 1) = Ctxt(20 - tlen + 1:20)
                  !                 put implnd/perlnd id into record
                  CALL intchr(Idum, i4, i0, i, cstr1)
                  CALL carvar(i4, cstr1, i4, ctmp)
                  ucibf(7:10) = ctmp(1:4)
                  !                 put rchres id into record
                  CALL intchr(Idno, i4, i0, i, cstr1)
                  CALL carvar(i4, cstr1, i4, ctmp)
                  ucibf(50:53) = ctmp(1:4)
                  key = erec
                  CALL preuci(key)
                  CALL putuci(ucibf, i1, key)
               END IF
            END IF
         END IF
      END IF
   ELSE IF (blkid == 8) THEN
      !       external targets block
      IF (Vtype == -1) THEN
         !         drop this type of record
         reccnt = 0
         IF (srec/=0) THEN
            !           this table exists
            key = srec
            CALL getuci(i0, key, ucibf)
            IF (key/=erec) THEN
               Loop_1_7: DO
                  !             we're not at end
                  !               look for a reach to wdm record
                  IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:46) == "WDM") THEN
                     !                 drop this record
                     CALL deluci(key)
                  ELSE
                     !                 count this record as a record not dropped
                     reccnt = reccnt + 1
                  END IF
                  !               get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == erec) EXIT Loop_1_7
               END DO Loop_1_7
            END IF
            IF (reccnt == 0) THEN
               !             no records left in this block, delete it
               CALL delblk(blkid)
               CALL delkwd(blkid)
               srec = 0
               erec = 0
            END IF
         END IF
         !         get ingroup time step to use in putting ext targs records
         i = 3
         CALL getse(i, i1, tsrec, terec)
         IF (tsrec/=0) THEN
            !           this block exists to modify
            key = tsrec
            CALL getuci(i0, key, ucibf)
            !           get from this line ingrp time step
            READ(ucibf, 99003) isav
            99003 FORMAT(33X, i2)
         END IF
      ELSE
         !         put wdm data set for analysis
         CALL cvarar(i20, Ctxt, i20, cstr1)
         IF (chrint(i20, cstr1)/=0) THEN
            !           we want a rchres to wdm record for this reach
            IF (srec == 0) THEN
               !             ext targets block does not exist, add it
               sclu = 53
               sgrp = 180
               tname = "EXT TARGETS "
               CALL addbat(MESSFL, sclu, sgrp, blkid, i0, tname, srec, erec)
            END IF
            ucibf = "RCHRES     HYDR   ROVOL  1 0          SAME WDM" // &
                  &"        SFLO     ENGL      REPL   "
            CALL wid2ua(i0, chrint(i20, cstr1), i, dsn, wdid)
            ucibf(44:47) = wdid(1:4)
            just = 0
            CALL intchr(dsn, i20, just, i, cstr1)
            CALL carvar(i20, cstr1, i20, ctmp)
            ucibf(stpos:stpos + len - 2) = ctmp(22 - len:20)
            !           put rchres id into record
            just = 0
            CALL intchr(Idno, i4, just, i, cstr1)
            CALL carvar(i4, cstr1, i4, ctmp)
            ucibf(7:10) = ctmp(1:4)
            !           build mfactor from ingroup time step
            rtmp = 12.1 * (60 / float(isav))
            CALL decchr(rtmp, i10, just, i, cstr1)
            CALL carvar(i10, cstr1, i10, ctmp)
            ucibf(29:38) = ctmp(1:10)
            !           build record to in-memory uci
            key = erec
            CALL preuci(key)
            CALL putuci(ucibf, i1, key)
         END IF
      END IF
   END IF

END SUBROUTINE hput


SUBROUTINE hget(Litem, Idno, Idum, Ilen, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMESFL.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Litem
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Idum
   INTEGER, INTENT(OUT) :: Ilen
   CHARACTER(80), INTENT(INOUT) :: Ctxt
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(30) :: apos, flen, idef, imax, imin, scol
   INTEGER, SAVE :: blkid, erec, idkey, itab, len, operno, srec, stpos
   CHARACTER(80), SAVE :: cdef
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint
   CHARACTER(4) :: cmet, memnam
   CHARACTER(6) :: coper, opname
   CHARACTER(1), DIMENSION(80) :: cstr1, ctmp1
   CHARACTER(80) :: ctmp, rninfo, ucibf
   INTEGER :: dsn, found, i, i0, i1, i4, i5, id, ifield, ifrst, istart, itmp, itmp2, j, just, key, &
         & nflds, nmhdrw, retcod, sclu, serec, sgrp, ssrec, terec, tkey, tlen, tsrec
   CHARACTER(1), DIMENSION(30) :: ftyp
   CHARACTER(1), DIMENSION(78, 5) :: hdrbuf
   CHARACTER(8), SAVE :: itmnam
   REAL, DIMENSION(30) :: rdef, rmax, rmin
   REAL :: rtmp
   INTEGER, DIMENSION(10) :: sedat
   INTEGER :: idum_local
   EXTERNAL carvar, cvarar, decchr, getse, getuci, hgetlc, intchr, rngchk, rtschk, wmsgtx, wua2id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get an item from hspf card image data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LITEM  - name of item to get from data structure
   !     IDNO   - id number of specific operation desired
   !     IDUM   - dummy integer value used to pass oper id when needed
   !     ILEN   - actual length of item
   !     CTXT   - text of data item

   !     + + + INCLUDE FILES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + SAVES + + +
   !     CDEF   - character string containing default values
   !     OPERNO - operation number (0 if not an operation)
   !     LEN    - actual length to read
   !     STPOS  - starting position to read
   !     SREC   - starting record of this table
   !     EREC   - ending record of this table
   !     BLKID  - block id (global-2,opnseq-3,operation-100)
   !     IDKEY  - current key for uci get routines
   !     ITAB   - current operation table number, also used as flag

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA itmnam/"        "/

   !     + + + END SPECIFICATIONS + + +

   idum_local = Idum

   i0 = 0
   i1 = 1
   i4 = 4
   i5 = 5

   ifrst = 0
   IF (Litem/=itmnam) THEN
      !       first time through for this item name,
      !       look up this name in data dictionary to find out details
      itmnam = Litem
      CALL hgetlc(itmnam, blkid, operno, len, stpos, cdef, itab, sgrp, ifield)
      IF (sgrp == 0) THEN
         !         no default to get
         cdef = " "
         !         need to see about getting default values
      ELSE IF (operno > 0) THEN
         !           look up blkid, operno, sgrp, fldno
         sclu = 120 + operno
         CALL wmsgtx(MESSFL, sclu, sgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, &
               & rmax, rdef, nmhdrw, hdrbuf, retcod)
         len = flen(ifield)
         stpos = scol(ifield)
         IF (ftyp(ifield) == "R") THEN
            !             set default for real field
            just = 0
            CALL decchr(rdef(ifield), len, just, i, cstr1)
            CALL carvar(len, cstr1, len, cdef)
         ELSE IF (ftyp(ifield) == "I") THEN
            !             set default for integer field
            just = 0
            CALL intchr(idef(ifield), len, just, i, cstr1)
            CALL carvar(len, cstr1, len, cdef)
         ELSE IF (ftyp(ifield) == "C") THEN
            !             no default for character field
            cdef = " "
         END IF
      END IF
      !       get starting and ending keys
      IF (blkid/=100) THEN
         !         not an operation table
         CALL getse(blkid, i1, srec, erec)
      ELSE
         !         an operation table
         i = operno * 1000 + itab
         CALL getse(i, i1, srec, erec)
      END IF
      idkey = srec
      ifrst = 1
   END IF

   !     start here if not first time through for this item
   Ilen = len
   IF (blkid == 100) THEN
      !       operation table to read
      !       initialize to take default
      Ctxt = cdef
      IF (srec/=0) THEN
         !         this table exists
         key = srec
         CALL getuci(i0, key, ucibf)
         found = 0
         Loop_1_1: DO
            !           expand range of operations if needed
            CALL rngchk(operno, key, ucibf)
            !           look at starting number for this record
            READ(ucibf, 99001) istart

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(i5, 75X)
            IF (istart == Idno) THEN
               !             yes, this is the one we want
               !             read desired info
               Ctxt = ucibf(stpos:stpos + len - 1)
               found = 1
            END IF
            !           get next record
            CALL getuci(i0, key, ucibf)
            IF (key == erec .OR. found/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   ELSE IF (blkid == 3) THEN
      !       look at operation sequence block
      IF (operno > 0) THEN
         !         want to return an operation id
         IF (operno == 1) THEN
            !           look for perlnd
            coper = "PERLND"
         ELSE IF (operno == 2) THEN
            !           look for implnd
            coper = "IMPLND"
         ELSE IF (operno == 3) THEN
            !           look for rchres
            coper = "RCHRES"
         ELSE IF (operno == 10) THEN
            !           look for bmprac
            coper = "BMPRAC"
         ELSE IF (operno == 11) THEN
            !           look for report
            coper = "REPORT"
         END IF
         Loop_1_2: DO
            found = 0
            CALL getuci(i0, idkey, ucibf)
            IF (srec == 0 .OR. idkey == erec) THEN
               !             this table does not exist or we're at end
               Ctxt = "  -99"
               !             this table exists and we're not at end
            ELSE IF (ucibf(7:12) == coper) THEN
               !               we've found an operation of this type
               !               return starting number for this record
               Ctxt = ucibf(stpos:stpos + len - 1)
               found = 1
            END IF
            IF (idkey == erec .OR. found/=0) THEN
               !           no more to find
               IF (found == 0) Ctxt = "  -99"
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
   ELSE IF (blkid == 2) THEN
      !       get info from global block
      key = srec
      CALL getuci(i0, key, ucibf)
      rninfo = ucibf
      !       read dates and times, as user supplied them
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99005) sedat
      99005 FORMAT(10X, i8, 4(1X, i2), 5X, i8, 4(1X, i2))
      IF (len == 30) THEN
         !         get dates
         just = 0
         i = 5
         CALL intchr(sedat(1), i, just, j, cstr1(1))
         just = 0
         CALL intchr(sedat(2), i, just, j, cstr1(6))
         just = 0
         CALL intchr(sedat(3), i, just, j, cstr1(11))
         just = 0
         CALL intchr(sedat(6), i, just, j, cstr1(16))
         just = 0
         CALL intchr(sedat(7), i, just, j, cstr1(21))
         just = 0
         CALL intchr(sedat(8), i, just, j, cstr1(26))
         CALL carvar(len, cstr1, len, Ctxt)
      ELSE IF (len == 80) THEN
         !         get description
         Ctxt = rninfo
      END IF
   ELSE IF (blkid == 5) THEN
      !       external sources, see if evap or prec considered
      Ctxt = " -99"
      IF (srec/=0) THEN
         !         this table exists
         key = srec
         CALL getuci(i0, key, ucibf)
         IF (key/=erec) THEN
            !           some records exist
            !           if range of operations here expand
            CALL rtschk(key, ucibf)
            found = 0
            Loop_1_3: DO
               !             look for this rchres id
               READ(ucibf, 99004) itmp
               IF (ucibf(1:3) == "WDM" .AND. itmp == Idno .AND. ucibf(44:49) == "RCHRES") THEN
                  !               yes, this is the one we want
                  IF (ucibf(12:15) == "PRCP") THEN
                     !                 precip considered
                     IF (Ctxt(1:4) == " -99") THEN
                        Ctxt = "   1"
                        !                   precip only so far
                     ELSE IF (Ctxt(1:4) == "   2") THEN
                        !                   precip and evap considered
                        Ctxt = "   3"
                     END IF
                  ELSE IF (ucibf(12:15) == "EVAP") THEN
                     !                 evap considered
                     IF (Ctxt(1:4) == " -99") THEN
                        !                   evap only so far
                        Ctxt = "   2"
                     ELSE IF (Ctxt(1:4) == "   1") THEN
                        !                   precip and evap considered
                        Ctxt = "   3"
                     END IF
                  END IF
               END IF
               !             get next record
               CALL getuci(i0, key, ucibf)
               !             if range of operations here expand
               CALL rtschk(key, ucibf)
               IF (key == erec) EXIT Loop_1_3
            END DO Loop_1_3
         END IF
      END IF
   ELSE IF (blkid == 7) THEN
      !       network block
      IF (stpos == 0) THEN
         !         find number of reach to reach connections
         found = 0
         IF (srec/=0) THEN
            !           this table exists
            key = srec
            CALL getuci(i0, key, ucibf)
            !           if range of operations here expand
            CALL rtschk(key, ucibf)
            Loop_1_4: DO
               !             look for a reach to reach connection
               !               yes, this is one
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") found = found + 1
               !             get next record
               CALL getuci(i0, key, ucibf)
               !             if range of operations here expand
               CALL rtschk(key, ucibf)
               IF (key == erec) EXIT Loop_1_4
            END DO Loop_1_4
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               key = tsrec
               CALL getuci(i0, key, ucibf)
               Loop_1_5: DO
                  !               look for reach to reach connection
                  !                 yes, this is one
                  IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") found = found + 1
                  !               get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == terec) EXIT Loop_1_5
               END DO Loop_1_5
            END IF
         END IF
         just = 0
         CALL intchr(found, len, just, i, ctmp1)
         CALL carvar(len, ctmp1, len, Ctxt)
      ELSE IF (stpos == 7 .OR. stpos == 50) THEN
         !         find source/target of reach to reach connections
         IF (srec/=0) THEN
            !           this table exists
            CALL getuci(i0, idkey, ucibf)
            found = 0
            Loop_1_6: DO
               !             look for a reach to reach connection
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") THEN
                  !               store source/target of this reach to reach conn
                  Ctxt = ucibf(stpos:stpos + len - 1)
                  found = 1
               END IF
               !               get next record
               IF (found == 0) CALL getuci(i0, idkey, ucibf)
               IF (idkey == erec .OR. found/=0) EXIT Loop_1_6
            END DO Loop_1_6
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               key = tsrec
               CALL getuci(i0, key, ucibf)
               Loop_1_7: DO
                  !               look for reach to reach connection
                  found = 1
                  IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") THEN
                     !                 found one
                     found = found + 1
                     !                   store source/target of this reach to reach conn
                     IF (found == Idno) Ctxt = ucibf(stpos:stpos + len - 1)
                  END IF
                  !               get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == terec .OR. found == Idno) EXIT Loop_1_7
               END DO Loop_1_7
            END IF
         END IF
      ELSE IF (stpos == 1) THEN
         !         find input operations to this reach
         Ctxt = "       -99"
         found = 0
         IF (srec/=0) THEN
            !           this table exists
            CALL getuci(i0, idkey, ucibf)
            Loop_1_8: DO
               !             look for this reach
               IF (ucibf(44:49) == "RCHRES") THEN
                  !               store input to this reach
                  READ(ucibf, 99004) itmp
                  IF (itmp == Idno) THEN
                     Ctxt = ucibf(1:10)
                     found = 1
                  END IF
               END IF
               !               get next record
               IF (found == 0) CALL getuci(i0, idkey, ucibf)
               IF (idkey == erec .OR. found/=0) EXIT Loop_1_8
            END DO Loop_1_8
         END IF
      ELSE IF (stpos == 29) THEN
         !         find reach with perlnd/implnd as source for land areas
         IF (itab == -1) THEN
            opname = "PERLND"
            memnam = "PERO"
         ELSE IF (itab == -2) THEN
            opname = "IMPLND"
            memnam = "SURO"
         END IF
         IF (srec/=0) THEN
            !           this table exists
            CALL getuci(i0, idkey, ucibf)
            found = 0
            Loop_1_9: DO
               !             look for rchres
               IF (ucibf(1:6) == opname .AND. ucibf(19:22) == memnam .AND. ucibf(44:49) == &
                     "RCHRES") &
                     & THEN
                  !               read mfactr
                  found = 1
                  tlen = 10
                  ctmp = ucibf(stpos:stpos + tlen - 1)
                  CALL cvarar(tlen, ctmp, tlen, ctmp1)
                  rtmp = chrdec(tlen, ctmp1) * 12
                  just = 0
                  CALL decchr(rtmp, tlen, just, i, ctmp1)
                  CALL carvar(tlen, ctmp1, tlen, ctmp)
                  Ctxt = " " // ucibf(50:53) // " " // ucibf(7:10) // ctmp(1:10)
               END IF
               !               get next record
               IF (found == 0 .AND. idkey/=erec) CALL getuci(i0, idkey, ucibf)
               IF (found/=0 .OR. idkey == erec) THEN
                  !             no more of this type available
                  IF (found == 0) Ctxt = "  -99"
                  EXIT Loop_1_9
               END IF
            END DO Loop_1_9
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               !               first time through
               IF (ifrst == 1) idkey = tsrec
               CALL getuci(i0, idkey, ucibf)
               found = 0
               Loop_1_10: DO
                  !               look for perlnd/implnd to rchres
                  IF (ucibf(1:6) == opname .AND. ucibf(19:22) == memnam .AND. ucibf(44:49) &
                        & == "RCHRES") THEN
                     !                 read mfactr
                     found = 1
                     Ctxt = " " // ucibf(50:53) // " " // ucibf(7:10) // ucibf(29:38)
                  END IF
                  !                 get next record
                  IF (found == 0 .AND. idkey/=erec) CALL getuci(i0, idkey, ucibf)
                  IF (found/=0 .OR. idkey == erec) THEN
                     !               no more of this type available
                     IF (found == 0) Ctxt = "  -99"
                     EXIT Loop_1_10
                  END IF
               END DO Loop_1_10
            END IF
         END IF
      ELSE IF (stpos == -1 .OR. stpos == -2) THEN
         !         look for met segments associated with reaches
         Ctxt = "  -99"
         IF (stpos == -1) THEN
            cmet = "PRCP"
         ELSE IF (stpos == -2) THEN
            cmet = "EVAP"
         END IF
         IF (srec/=0) THEN
            !           this table exists
            key = srec
            CALL getuci(i0, key, ucibf)
            IF (key/=erec) THEN
               !             some records exist
               !               look for this rchres id
               5 READ(ucibf, 99003) idum_local, itmp2
               IF (ucibf(44:49) == "RCHRES" .AND. itmp2 == Idno) THEN
                  !                 found this reach in network block
                  opname = ucibf(1:6)
                  !                 now look in external sources block for this land segment
                  itmp = 5
                  CALL getse(itmp, i1, tsrec, terec)
                  IF (tsrec/=0) THEN
                     !                   this table exists
                     tkey = tsrec
                     CALL getuci(i0, tkey, ucibf)
                     Loop_1_11: DO
                        !                     look for this land segment id
                        READ(ucibf, 99004) itmp
                        IF (ucibf(1:3) == "WDM" .AND. itmp == idum_local .AND. ucibf(44:49) == &
                              opname &
                              .AND. &
                              & ucibf(12:15) == cmet) THEN
                           !                       yes, found this land segment
                           CALL cvarar(i4, ucibf(7:10), i4, cstr1)
                           dsn = chrint(i4, cstr1)
                           !                       convert dsn to id
                           IF (ucibf(4:4) == " ") ucibf(4:4) = "1"
                           CALL wua2id(i, dsn, ucibf(1:4), id)
                           just = 0
                           CALL intchr(id, i5, just, i, cstr1)
                           CALL carvar(i5, cstr1, i5, ctmp)
                           IF (Ctxt(1:5) == "  -99") THEN
                              !                         only connection so far
                              Ctxt(1:5) = ctmp(1:5)
                           ELSE IF (Ctxt(1:5)/=" -99" .AND. Ctxt(1:5)/=ctmp(1:5)) THEN
                              !                         another met segment already found for this
                              ! rch
                              Ctxt = "    0"
                           END IF
                        END IF
                        !                     get next record
                        CALL getuci(i0, tkey, ucibf)
                        IF (tkey == terec) EXIT Loop_1_11
                     END DO Loop_1_11
                  END IF
               END IF
               !               get next record
               CALL getuci(i0, key, ucibf)
               IF (key/=erec) GOTO 5
            END IF
         ELSE
            !           look in schematic block
            itmp = 10
            CALL getse(itmp, i1, ssrec, serec)
            IF (ssrec/=0) THEN
               !             this table exists
               key = ssrec
               CALL getuci(i0, key, ucibf)
               IF (key/=serec) THEN
                  !               some records exist
                  !                 look for this rchres id
                  6 READ(ucibf, 99003) idum_local, itmp2
                  IF (ucibf(44:49) == "RCHRES" .AND. itmp2 == Idno) THEN
                     !                   found this reach in network block
                     opname = ucibf(1:6)
                     !                   now look in external sources block for this land segment
                     itmp = 5
                     CALL getse(itmp, i1, tsrec, terec)
                     IF (tsrec/=0) THEN
                        !                     this table exists
                        tkey = tsrec
                        CALL getuci(i0, tkey, ucibf)
                        Loop_1_12: DO
                           !                       look for this land segment id
                           READ(ucibf, 99004) itmp
                           IF (ucibf(1:3) == "WDM" .AND. itmp == idum_local .AND. ucibf(44:49) &
                                 & == opname .AND. ucibf(12:15) == cmet) THEN
                              !                         yes, found this land segment
                              CALL cvarar(i4, ucibf(7:10), i4, cstr1)
                              dsn = chrint(i4, cstr1)
                              !                         convert dsn to id
                              IF (ucibf(4:4) == " ") ucibf(4:4) = "1"
                              CALL wua2id(i, dsn, ucibf(1:4), id)
                              just = 0
                              CALL intchr(id, i5, just, i, cstr1)
                              CALL carvar(i5, cstr1, i5, ctmp)
                              IF (Ctxt(1:5) == "  -99") THEN
                                 !                           only connection so far
                                 Ctxt(1:5) = ctmp(1:5)
                              ELSE IF (Ctxt(1:5)/=" -99" .AND. Ctxt(1:5)/=ctmp(1:5)) THEN
                                 !                           another met segment already found for
                                 ! this
                                 ! rch
                                 Ctxt = "    0"
                              END IF
                           END IF
                           !                       get next record
                           CALL getuci(i0, tkey, ucibf)
                           IF (tkey == terec) EXIT Loop_1_12
                        END DO Loop_1_12
                     END IF
                  END IF
                  !                 get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key/=serec) GOTO 6
               END IF
            END IF
         END IF
         IF (Ctxt(1:4) == " -99" .OR. Ctxt(1:4) == "   0") THEN
            !           still havent associated this reach with a met segment,
            !           check for a direct wdm to reach association
            itmp = 5
            CALL getse(itmp, i1, tsrec, terec)
            IF (tsrec/=0) THEN
               !             this table exists
               tkey = tsrec
               CALL getuci(i0, tkey, ucibf)
               Loop_1_13: DO
                  !               look for this rchres id
                  READ(ucibf, 99004) itmp
                  IF (ucibf(1:3) == "WDM" .AND. itmp == Idno .AND. ucibf(44:49) == "RCHRES" .AND. &
                        & ucibf(12:15) == cmet) THEN
                     !                 yes, found this rchres id
                     CALL cvarar(i4, ucibf(7:10), i4, cstr1)
                     dsn = chrint(i4, cstr1)
                     !                 convert dsn to id
                     IF (ucibf(4:4) == " ") ucibf(4:4) = "1"
                     CALL wua2id(i, dsn, ucibf(1:4), id)
                     just = 0
                     CALL intchr(id, i5, just, i, cstr1)
                     CALL carvar(i5, cstr1, i5, Ctxt)
                  END IF
                  !               get next record
                  CALL getuci(i0, tkey, ucibf)
                  IF (tkey == terec) EXIT Loop_1_13
               END DO Loop_1_13
            END IF
         END IF
      END IF
   ELSE IF (blkid == 8) THEN
      !       external targets block, get wdm data set for analysis
      Ctxt = "    0"
      IF (srec/=0) THEN
         !         this table exists
         key = srec
         CALL getuci(i0, key, ucibf)
         IF (key/=erec) THEN
            !           some records exist
            found = 0
            Loop_1_14: DO
               !             look for this rchres id
               READ(ucibf, 99002) itmp
               99002 FORMAT(6X, i4, 70X)
               IF (ucibf(1:6) == "RCHRES" .AND. itmp == Idno .AND. ucibf(44:46) == "WDM") THEN
                  !               yes, this is the one we want
                  !               read wdm data set number
                  CALL cvarar(i4, ucibf(stpos:stpos + 3), i4, cstr1)
                  dsn = chrint(i4, cstr1)
                  !               convert dsn to id
                  IF (ucibf(47:47) == " ") ucibf(47:47) = "1"
                  CALL wua2id(i, dsn, ucibf(44:47), id)
                  just = 0
                  CALL intchr(id, i5, just, i, cstr1)
                  CALL carvar(i5, cstr1, i5, Ctxt)
                  found = 1
               END IF
               !             get next record
               CALL getuci(i0, key, ucibf)
               IF (key == erec .OR. found/=0) EXIT Loop_1_14
            END DO Loop_1_14
         END IF
      END IF
   ELSE IF (blkid == 10) THEN
      !       schematic block
      IF (stpos == 1) THEN
         !         find input operations to this reach
         Ctxt = "       -99"
         found = 0
         IF (srec/=0) THEN
            !           this table exists
            CALL getuci(i0, idkey, ucibf)
            Loop_1_15: DO
               !             look for this reach
               IF (ucibf(44:49) == "RCHRES") THEN
                  !               store input to this reach
                  READ(ucibf, 99004) itmp
                  IF (itmp == Idno) THEN
                     Ctxt = ucibf(1:10)
                     found = 1
                  END IF
               END IF
               !               get next record
               IF (found == 0) CALL getuci(i0, idkey, ucibf)
               IF (idkey == erec .OR. found/=0) EXIT Loop_1_15
            END DO Loop_1_15
         END IF
      END IF
      !       fill in other types of blocks here
   END IF
   99003 FORMAT(6X, i4, 39X, i4, 27X)
   99004 FORMAT(49X, i4, 27X)

END SUBROUTINE hget


SUBROUTINE rtschk(Key, Ucibf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Key
   CHARACTER(80), INTENT(INOUT) :: Ucibf
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: blnk4, ceno
   INTEGER :: count, eno, i0, operno, opid, sno, tmpkey
   CHARACTER(80) :: tmpbf
   EXTERNAL getnxt, getuci, putuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if this time series record specifies a range of
   !     operations, if so send back one record for each operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     UCIBF  - record read from in-memory uci
   !     KEY    - key corresponding to this record

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   blnk4 = "    "

   !     check to see if ending number has been entered in range
   READ(Ucibf, 99002) ceno
   99002 FORMAT(53X, a4, 23X)
   IF (ceno/=blnk4) THEN
      !       something in end of range field, check it
      READ(Ucibf, 99001) sno, eno

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(49X, 2I4, 23X)
      IF (eno/=sno .AND. (Ucibf(44:49) == "PERLND" .OR. Ucibf(44:49) == "IMPLND" .OR. Ucibf(44:49) &
            &== "RCHRES")) THEN
         !         need to expand out this range
         Ucibf(54:57) = blnk4
         !         look for operation of this type
         IF (Ucibf(44:49) == "PERLND") THEN
            operno = 1
         ELSE IF (Ucibf(44:49) == "IMPLND") THEN
            operno = 2
         ELSE IF (Ucibf(44:49) == "RCHRES") THEN
            operno = 3
         END IF
         tmpbf = Ucibf
         tmpkey = Key
         opid = sno - 1
         count = 0
         Loop_1_1: DO
            CALL getnxt(operno, opid)
            IF (opid > 0 .AND. opid <= eno) THEN
               !             found an operation in the range
               count = count + 1
               WRITE(ceno, 99003) opid

               !     + + + OUTPUT FORMATS + + +
               99003 FORMAT(i4)
               tmpbf(50:53) = ceno
               IF (count == 1) THEN
                  !               first occurance, replace record read
                  CALL repuci(tmpkey, tmpbf)
                  Ucibf = tmpbf
               ELSE
                  !               add this record to in-memory uci
                  CALL putuci(tmpbf, i0, tmpkey)
                  !               get next record number
                  CALL getuci(i0, tmpkey, tmpbf)
               END IF
            END IF
            IF (opid == 0 .OR. opid >= eno) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE rtschk


SUBROUTINE hgetlc(Itmnam, Blkid, Operno, Len, Stpos, Cdef, Itab, Sgrp, Ifield)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Itmnam
   INTEGER, INTENT(OUT) :: Blkid
   INTEGER, INTENT(OUT) :: Operno
   INTEGER, INTENT(OUT) :: Len
   INTEGER, INTENT(OUT) :: Stpos
   CHARACTER(80) :: Cdef
   INTEGER, INTENT(OUT) :: Itab
   INTEGER, INTENT(OUT) :: Sgrp
   INTEGER, INTENT(OUT) :: Ifield
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get location of an item in the hspf card image data structure
   !     and vital details from the data dictionary

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITMNAM - item name to find in data dictionary
   !     BLKID  - block id (global-2,opnseq-3,operation-100)
   !     LEN    - actual length to read
   !     STPOS  - starting position to read
   !     OPERNO - operation number (0 if not an operation)
   !     CDEF   - character string containing default values
   !     ITAB   - table number for this operation
   !     SGRP   - group number for default values, 0 if none available
   !     IFIELD - field number for variable desired

   !     + + + END SPECIFICATIONS + + +

   IF (Itmnam == "REPUNIT ") THEN
      !       getting report file unit numbers
      Blkid = 100
      Operno = 11
      Itab = 1
      Len = 5
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "BMPUNITE") THEN
      !       getting bmp file unit numbers english units
      Blkid = 100
      Operno = 10
      Itab = 2
      Len = 5
      Stpos = 61
      Sgrp = 0
   ELSE IF (Itmnam == "BMPUNITM") THEN
      !       getting bmp file unit numbers metric units
      Blkid = 100
      Operno = 10
      Itab = 2
      Len = 5
      Stpos = 66
      Sgrp = 0
   ELSE IF (Itmnam == "RCHID   ") THEN
      !       getting rchres ids
      Blkid = 3
      Operno = 3
      Len = 5
      Stpos = 16
      Sgrp = 0
   ELSE IF (Itmnam == "PERID   ") THEN
      !       getting perlnd ids
      Blkid = 3
      Operno = 1
      Len = 5
      Stpos = 16
      Sgrp = 0
   ELSE IF (Itmnam == "IMPID   ") THEN
      !       getting implnd ids
      Blkid = 3
      Operno = 2
      Len = 5
      Stpos = 16
      Sgrp = 0
   ELSE IF (Itmnam == "BMPID   ") THEN
      !       getting bmp ids
      Blkid = 3
      Operno = 10
      Len = 5
      Stpos = 16
      Sgrp = 0
   ELSE IF (Itmnam == "RCHNAMES") THEN
      !       getting rchres names
      Blkid = 100
      Operno = 3
      Itab = 3
      Len = 8
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "RCHDESC ") THEN
      !       getting full rchres description
      Blkid = 100
      Operno = 3
      Itab = 3
      Len = 20
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "IMPDESC ") THEN
      !       getting full implnd description
      Blkid = 100
      Operno = 2
      Itab = 3
      Len = 20
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "PERDESC ") THEN
      !       getting full perlnd description
      Blkid = 100
      Operno = 1
      Itab = 3
      Len = 20
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "BMPDESC ") THEN
      !       getting full bmprac description
      Blkid = 100
      Operno = 10
      Itab = 2
      Len = 20
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "RCHLEN  ") THEN
      !       getting rchres lengths
      Blkid = 100
      Operno = 3
      Itab = 5
      Len = 10
      Stpos = 21
      Sgrp = 0
   ELSE IF (Itmnam == "RCHSLO  ") THEN
      !       getting rchres slopes
      Blkid = 100
      Operno = 3
      Itab = 5
      Len = 10
      Stpos = 31
      Sgrp = 0
   ELSE IF (Itmnam == "RCHVOL  ") THEN
      !       getting rchres initial volumes
      Blkid = 100
      Operno = 3
      Itab = 7
      Len = 10
      Stpos = 11
      Sgrp = 107
      Ifield = 2
   ELSE IF (Itmnam == "PERLUTYP") THEN
      !       getting perlnd land use types
      Blkid = 100
      Operno = 1
      Itab = 3
      Len = 20
      Stpos = 11
      Sgrp = 0
   ELSE IF (Itmnam == "UCIDESCR") THEN
      !       getting uci file description from global block
      Blkid = 2
      Len = 80
      Sgrp = 0
   ELSE IF (Itmnam == "SEDATES ") THEN
      !       getting start and end dates from global block
      Blkid = 2
      Len = 30
      Sgrp = 0
   ELSE IF (Itmnam == "ANAWDM  ") THEN
      !       getting output wdm data set numbers from ext-targets block
      Blkid = 8
      Len = 5
      Sgrp = 0
      Stpos = 50
   ELSE IF (Itmnam == "LANDAC  ") THEN
      !       for each perlnd, fill array of land acreage to each reach
      Blkid = 7
      Len = 20
      !       use itab to indicate perlnd or implnd desired
      Itab = -1
      Sgrp = 0
      Stpos = 29
   ELSE IF (Itmnam == "IMPACR  ") THEN
      !       for each implnd, fill array of land acreage to each reach
      Blkid = 7
      Len = 20
      !       use itab to indicate perlnd or implnd desired
      Itab = -2
      Sgrp = 0
      Stpos = 29
   ELSE IF (Itmnam == "NUMR2R  ") THEN
      !       find number of reach to reach connections
      Blkid = 7
      Len = 5
      Sgrp = 0
      Stpos = 0
   ELSE IF (Itmnam == "R2RSRC  ") THEN
      !       find source of reach to reach connections
      Blkid = 7
      Len = 4
      Sgrp = 0
      Stpos = 7
   ELSE IF (Itmnam == "R2RTAR  ") THEN
      !       find target of reach to reach connections
      Blkid = 7
      Len = 4
      Sgrp = 0
      Stpos = 50
   ELSE IF (Itmnam == "INOPERS ") THEN
      !       find operations input to this reach in the schematic block
      Blkid = 10
      Len = 10
      Sgrp = 0
      Stpos = 1
   ELSE IF (Itmnam == "INOPERN ") THEN
      !       find operations input to this reach in the network block
      Blkid = 7
      Len = 10
      Sgrp = 0
      Stpos = 1
   ELSE IF (Itmnam == "PRECEVAP") THEN
      !       find out if prec or evap to be considered
      Blkid = 5
      Len = 4
      Sgrp = 0
      Stpos = 0
   ELSE IF (Itmnam == "PREC4RCH") THEN
      !       find prcp segment associated with a reach inferred
      Blkid = 7
      Len = 5
      Sgrp = 0
      Stpos = -1
   ELSE IF (Itmnam == "EVAP4RCH") THEN
      !       find evap segment associated with a reach inferred
      Blkid = 7
      Len = 5
      Sgrp = 0
      Stpos = -2
   ELSE IF (Itmnam == "WDMPREC ") THEN
      !       find prcp segment associated with a reach direct in ext sources
      Blkid = 5
      Len = 4
      Sgrp = 0
      Stpos = -1
   ELSE IF (Itmnam == "WDMEVAP ") THEN
      !       find evap segment associated with a reach direct in ext sources
      Blkid = 5
      Len = 4
      Sgrp = 0
      Stpos = -2
   END IF

END SUBROUTINE hgetlc


SUBROUTINE hdelop(Operno, Idno)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Operno
   INTEGER :: Idno
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, i, i0, i3, i4, i8, len, srec
   CHARACTER(20) :: cstr
   CHARACTER(1), DIMENSION(20) :: cstr1
   CHARACTER(12) :: cstr12
   EXTERNAL cvarar, delkwd, delkwo, delopn, deluci, getnxt, getse, getseo, hdel, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete an operation id from hspf data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation to which this id belongs (1-per,2-imp,3-rch)
   !     IDNO   - id number to delete

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i3 = 3
   i4 = 4
   i8 = 8

   !     eliminate from operation sequence block
   IF (Operno == 3) THEN
      !       delete a rchres
      cstr = "RCHRES              "
   ELSE IF (Operno == 10) THEN
      !       delete a bmprac
      cstr = "BMPRAC              "
   ELSE IF (Operno == 11) THEN
      !       delete a report
      cstr = "REPORT              "
   END IF
   len = 14
   CALL cvarar(len, cstr, len, cstr1)
   CALL intchr(Idno, i8, i0, i, cstr1(7))
   blkid = 3
   CALL hdel(blkid, len, cstr1)
   CALL delopn(Operno, Idno)

   !     eliminate from each operation table
   cstr = "                    "
   len = 5
   CALL intchr(Idno, len, i0, i, cstr1(1))
   blkid = Operno * 100
   CALL hdel(blkid, len, cstr1)

   !     eliminate from time series records
   IF (Operno == 3) THEN
      !       delete a rchres
      cstr = "RCHRES              "
   ELSE IF (Operno == 10) THEN
      !       delete a bmprac
      cstr = "BMPRAC              "
   ELSE IF (Operno == 11) THEN
      !       delete a report
      cstr = "REPORT              "
   END IF
   len = 10
   CALL cvarar(len, cstr, len, cstr1)
   CALL intchr(Idno, i4, i0, i, cstr1(7))
   blkid = 5
   CALL hdel(blkid, len, cstr1)
   blkid = 7
   CALL hdel(blkid, len, cstr1)
   blkid = 8
   CALL hdel(blkid, len, cstr1)
   blkid = 10
   CALL hdel(blkid, len, cstr1)

   !     eliminate from special actions
   IF (Operno == 3) THEN
      !       delete a rchres
      cstr = "RCHRES              "
   ELSE IF (Operno == 10) THEN
      !       delete a bmprac
      cstr = "BMPRAC              "
   ELSE IF (Operno == 11) THEN
      !       delete a report
      cstr = "REPORT              "
   END IF
   len = 9
   CALL cvarar(len, cstr, len, cstr1)
   CALL intchr(Idno, i3, i0, i, cstr1(7))
   blkid = 9
   CALL hdel(blkid, len, cstr1)

   !     do any more operations of this type exist
   i = 0
   CALL getnxt(Operno, i)
   IF (i == 0) THEN
      !       this was the last one
      CALL getseo(Operno, srec, erec)
      Loop_1_1: DO
         CALL deluci(erec)
         IF (erec == srec) THEN
            CALL deluci(erec)
            !       eliminate information about this keyword
            i = 100
            cstr12 = cstr
            CALL delkwo(i, cstr12)
            CALL delkwd(Operno * 1000)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE hdelop


SUBROUTINE hdel(Blkid, Len, Cstr1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Len
   INTEGER :: Blkid
   CHARACTER(1), DIMENSION(Len) :: Cstr1
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: cstr
   INTEGER :: erec, i, i0, i1, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, deluci, getse, getseo, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete an operation id from one block of the hspf data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BLKID  - block to search
   !     LEN    - length of string
   !     CSTR1  - character string to search for

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   IF (Blkid < 100) THEN
      !       find starting and ending records for this block
      CALL getse(Blkid, i1, srec, erec)
   ELSE IF (Blkid == 300) THEN
      !       find starting and ending records for this operation type block
      i = 3
      CALL getseo(i, srec, erec)
   ELSE IF (Blkid == 1100) THEN
      !       find starting and ending records for this operation type block
      i = 11
      CALL getseo(i, srec, erec)
   ELSE IF (Blkid == 1000) THEN
      !       find starting and ending records for this operation type block
      i = 10
      CALL getseo(i, srec, erec)
   END IF

   IF (srec/=0) THEN
      !       this block exists
      cstr = "                    "
      !       convert to character string for searching
      CALL carvar(Len, Cstr1, Len, cstr)
      key = srec
      CALL getuci(i0, key, ucibf)
      Loop_1_1: DO
         IF (Blkid == 3) THEN
            !           in operation sequence block
            !             delete this record
            IF (ucibf(7:7 + Len - 1) == cstr(1:Len)) CALL deluci(key)
         ELSE IF (Blkid > 99) THEN
            !           in operation type blocks
            !             delete this record
            IF (ucibf(1:Len) == cstr(1:Len) .AND. &
                  & (ucibf(6:6 + Len - 1) == cstr(1:Len) .OR. ucibf(6:6 + Len - 1) == "     ")) THEN
               CALL deluci(key)
            END IF
         ELSE IF (Blkid == 5) THEN
            !           in external sources block
            !             delete this record
            IF (ucibf(44:44 + Len - 1) == cstr(1:Len) .AND. &
                  & (ucibf(54:57) == cstr(7:10) .OR. ucibf(54:57) == "    ")) CALL deluci(key)
         ELSE IF (Blkid == 7 .OR. Blkid == 10) THEN
            !           in network block or schematic block
            !             delete this record
            IF ((ucibf(44:44 + Len - 1) == cstr(1:Len) .AND. &
                  & (ucibf(54:57) == cstr(7:10) .OR. ucibf(54:57) == "    ")) .OR. ucibf(1:Len) &
                  & == cstr(1:Len)) CALL deluci(key)
         ELSE IF (Blkid == 8) THEN
            !           in external targets block
            !             delete this record
            IF (ucibf(1:Len) == cstr(1:Len)) CALL deluci(key)
         ELSE IF (Blkid == 9) THEN
            !           in spec actions block
            !             delete this record
            IF (ucibf(3:3 + Len - 1) == cstr(1:Len) .AND. &
                  &(ucibf(11:13) == cstr(7:9) .OR. ucibf(10:13) == "    ")) CALL deluci(key)
         END IF
         CALL getuci(i0, key, ucibf)
         IF (key == erec) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE hdel


SUBROUTINE hdelft(Idno, Nth)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Nth
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, found, ftabno, i0, i1, i3, i80, icnt, im1, key, morefg, srec, tmpkey
   CHARACTER(1), DIMENSION(3), SAVE :: cend
   INTEGER, EXTERNAL :: chrint, strfnd
   CHARACTER(1), DIMENSION(80) :: ibuf1
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, deluci, getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete an ftable for a reach

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDNO   - id number of operation
   !     NTH    - which occurance of ftable to delete

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i3 = 3
   i80 = 80

   !     find ftables block
   blkid = 4
   !     find starting and ending records for this block
   CALL getse(blkid, i1, srec, erec)

   icnt = 0
   IF (srec/=0) THEN
      !       this block exists
      key = srec
      !         look at records in in-memory uci for start and end of table
      50 CALL getuci(i0, key, ucibf)
      CALL cvarar(i80, ucibf, i80, ibuf1)
      !         look at ftable number
      ftabno = chrint(i3, ibuf1(13))
      found = 0
      IF (ftabno == Idno .AND. ucibf(3:5)/="END") THEN
         !           found the right number
         icnt = icnt + 1
         IF (icnt == Nth) THEN
            !             this is the one we want to delete
            found = 1
            CALL deluci(key)
            Loop_1_1: DO
               CALL getuci(im1, key, ucibf)
               CALL deluci(key)
               CALL cvarar(i80, ucibf, i80, ibuf1)
               IF (strfnd(i3, ibuf1(3), i3, cend) > 0) THEN
                  !                 found end of this ftable
                  morefg = 0
               ELSE
                  morefg = 1
               END IF
               IF (morefg/=1) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      END IF
      !         look ahead one record for end of block
      tmpkey = key
      CALL getuci(i0, tmpkey, ucibf)
      IF (tmpkey/=erec .AND. found == 0) GOTO 50
   END IF

END SUBROUTINE hdelft


SUBROUTINE haddop(Operno, Idno, Downst, Upst, Likeop)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Operno
   INTEGER :: Idno
   INTEGER, DIMENSION(7) :: Downst
   INTEGER, DIMENSION(7) :: Upst
   INTEGER :: Likeop
   EXTERNAL hadd, harops
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an operation to hspf data structure

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation type (3-reach)
   !     IDNO   - id number of new operation
   !     DOWNST - array of downstream reaches
   !     UPST   - array of upstream reaches
   !     LIKEOP - operation from which to take defaults for new operation

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     add this operation to the operation sequence block
   CALL harops(Operno, Idno, Downst, Upst)

   !     add this operation to all operation tables of this type
   CALL hadd(Operno, Idno, Likeop)

END SUBROUTINE haddop


SUBROUTINE harops(Operno, Idno, Downst, Upst)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Operno
   INTEGER :: Idno
   INTEGER, DIMENSION(7) :: Downst
   INTEGER, DIMENSION(7) :: Upst
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, done, dpos, erec, i, i0, i1, i8, k, key, len, srec, upos
   CHARACTER(20) :: cstr
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, cvarar, getse, getuci, intchr, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a reach to hspf operation sequence block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation type (3-reach)
   !     IDNO   - id number of new operation
   !     DOWNST - array of downstream reaches
   !     UPST   - array of upstream reaches

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i8 = 8

   !     add entry in opn seq block
   blkid = 3
   !     find starting and ending records for this block
   CALL getse(blkid, i1, srec, erec)

   IF (srec/=0) THEN
      !       this block exists
      upos = 0
      DO k = 1, 7
         IF (Upst(k) > 0) THEN
            !           look for upstream reaches
            !             delete a rchres
            IF (Operno == 3) cstr = "RCHRES              "
            len = 14
            CALL cvarar(len, cstr, len, cstr1)
            CALL intchr(Upst(k), i8, i0, i, cstr1(7))
            !           convert to character string for searching
            CALL carvar(len, cstr1, len, cstr)
            i = 0
            done = 0
            key = srec
            CALL getuci(i0, key, ucibf)
            Loop_2_1: DO
               i = i + 1
               IF (ucibf(7:7 + len - 1) == cstr(1:len)) THEN
                  !               found this upstream record
                  !               save position
                  IF (i > upos) upos = i
                  done = 1
               END IF
               CALL getuci(i0, key, ucibf)
               IF (key == erec .OR. done/=0) EXIT Loop_2_1
            END DO Loop_2_1
         END IF
      END DO
      dpos = 0
      DO k = 1, 7
         IF (Downst(k) > 0) THEN
            !           look for downstream reaches
            !             delete a rchres
            IF (Operno == 3) cstr = "RCHRES              "
            len = 14
            CALL cvarar(len, cstr, len, cstr1)
            CALL intchr(Downst(k), i8, i0, i, cstr1(7))
            !           convert to character string for searching
            CALL carvar(len, cstr1, len, cstr)
            i = 0
            done = 0
            key = srec
            CALL getuci(i0, key, ucibf)
            Loop_2_2: DO
               i = i + 1
               IF (ucibf(7:7 + len - 1) == cstr(1:len)) THEN
                  !               found this downstream record
                  !               save position
                  IF (i < dpos) dpos = i
                  done = 1
               END IF
               CALL getuci(i0, key, ucibf)
               IF (key == erec .OR. done/=0) EXIT Loop_2_2
            END DO Loop_2_2
         END IF
      END DO
      !       have to put new record in opn seq block between upos and dpos
      !         no upstream records, put in first position
      IF (upos == 0) upos = 1
      IF (upos >= dpos .AND. dpos/=0) THEN
         !         error, cant write out new record
         WRITE(99, *) "CANNOT FIND PLACE TO PUT NEW REACH IN OPN SEQ"
      ELSE
         !         put this opn seq record
         key = srec
         CALL getuci(i0, key, ucibf)
         i = 0
         done = 0
         Loop_1_3: DO
            i = i + 1
            IF (upos == i) THEN
               !             put record after this one
               !               delete a rchres
               IF (Operno == 3) ucibf = "      RCHRES            "
               len = 80
               CALL cvarar(len, ucibf, len, cstr1)
               CALL intchr(Idno, i8, i0, i, cstr1(13))
               !             convert to character string for searching
               CALL carvar(len, cstr1, len, ucibf)
               CALL putuci(ucibf, i1, key)
            END IF
            CALL getuci(i0, key, ucibf)
            IF (key == erec .OR. done/=0) EXIT Loop_1_3
         END DO Loop_1_3
      END IF
   END IF

END SUBROUTINE harops


SUBROUTINE haddft(Idno, Likeop)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Likeop
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, found, ftabno, i0, i1, i3, i80, im1, key, morefg, skey, srec, tkey, &
         & tmpkey
   CHARACTER(1), DIMENSION(3), SAVE :: cend, cmnt
   INTEGER, EXTERNAL :: chrint, strfnd
   INTEGER, DIMENSION(2) :: datkey
   CHARACTER(1), DIMENSION(80) :: ibuf1
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, getse, getuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an ftable for a new reach like an existing reach

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDNO   - id number of new operation
   !     LIKEOP - which ftable to make this new one like

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/
   DATA cmnt/"*", "*", "*"/

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i3 = 3
   i80 = 80

   !     add entry in ftables block
   blkid = 4
   !     find starting and ending records for this block
   CALL getse(blkid, i1, srec, erec)

   IF (srec/=0) THEN
      !       this block exists
      key = srec
      !         look at records in in-memory uci for start and end of table
      50 CALL getuci(i0, key, ucibf)
      CALL cvarar(i80, ucibf, i80, ibuf1)
      !         look at ftable number
      ftabno = chrint(i3, ibuf1(13))
      found = 0
      IF (ftabno == Likeop) THEN
         !           this is the one we want to copy
         found = 1
         datkey(1) = key
         Loop_1_1: DO
            CALL getuci(i0, key, ucibf)
            CALL cvarar(i80, ucibf, i80, ibuf1)
            IF (strfnd(i3, ibuf1(3), i3, cend) > 0) THEN
               !               found end of this ftable
               datkey(2) = key
               morefg = 0
            ELSE
               morefg = 1
            END IF
            IF (morefg/=1) EXIT Loop_1_1
         END DO Loop_1_1
         !           now we know all we need to about this ftable
      END IF
      !         look ahead one record for end of block
      tmpkey = key
      CALL getuci(i0, tmpkey, ucibf)
      IF (tmpkey/=erec .AND. found == 0) GOTO 50

      IF (found == 1) THEN
         !         found ftable to copy, now do it
         !         put first record
         skey = datkey(1)
         tkey = datkey(2)
         WRITE(ucibf, 99001) Idno

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT("  FTABLE     ", i2, 65X)
         CALL putuci(ucibf, i0, tkey)
         CALL getuci(im1, tkey, ucibf)
         CALL getuci(im1, skey, ucibf)
         Loop_1_2: DO
            CALL cvarar(i80, ucibf, i80, ibuf1)
            IF (strfnd(i80, ibuf1, i3, cmnt) > 0) THEN
               !             found a comment
               CALL putuci(ucibf, im1, tkey)
            ELSE
               !             no comment
               CALL putuci(ucibf, i0, tkey)
            END IF
            CALL getuci(im1, tkey, ucibf)
            CALL getuci(im1, skey, ucibf)
            IF (skey == datkey(2)) THEN
               !         now put last record
               WRITE(ucibf, 99002) Idno
               99002 FORMAT("  END FTABLE ", i2, 65X)
               CALL putuci(ucibf, i0, tkey)
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
   END IF

END SUBROUTINE haddft


SUBROUTINE haddff(Idno, Funit, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Funit
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, ekey, erec, i0, i1, i3, i80, ifirst, ilast, im1, key, morefg, srec
   CHARACTER(1), DIMENSION(3), SAVE :: cend, cmnt
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, deluci, getse, getuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an ftable for a reach from a file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDNO   - id number of new operation
   !     FUNIT  - file unit number containing ftable
   !     RETCOD - return code to indicate if read successfully

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/
   DATA cmnt/"*", "*", "*"/

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i3 = 3
   i80 = 80

   !     add entry in ftables block
   blkid = 4
   !     find starting and ending records for this block
   CALL getse(blkid, i1, srec, erec)

   IF (srec/=0) THEN
      !       this block exists
      key = srec
      !       read first record
      READ(Funit, 99001, ERR=100) ucibf
      !       put first record
      WRITE(ucibf, 99002) Idno

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT("  FTABLE     ", i2, 65X)
      CALL putuci(ucibf, i0, key)
      CALL getuci(im1, key, ucibf)
      ifirst = key
      Loop_1_1: DO
         READ(Funit, 99001, ERR=100) ucibf
         CALL cvarar(i80, ucibf, i80, ibuf1)
         IF (strfnd(i80, ibuf1, i3, cmnt) > 0) THEN
            !           found a comment
            CALL putuci(ucibf, im1, key)
            morefg = 1
            !           no comment
         ELSE IF (strfnd(i3, ibuf1(3), i3, cend) > 0) THEN
            !             found end of this ftable
            morefg = 0
            ekey = key
         ELSE
            morefg = 1
            CALL putuci(ucibf, i0, key)
         END IF
         CALL getuci(im1, key, ucibf)
         IF (morefg/=1) THEN
            !       now put last record
            WRITE(ucibf, 99003) Idno
            99003 FORMAT("  END FTABLE ", i2, 65X)
            CALL putuci(ucibf, i0, ekey)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   Retcod = 0
   GOTO 200
   !       error reading ftable
   100 Retcod = 1
   ilast = key
   !       remove any part of an ftable added already
   key = ifirst
   CALL deluci(key)
   IF (ifirst/=ilast) THEN
      Loop_1_2: DO
         !         more records to delete
         CALL getuci(im1, key, ucibf)
         morefg = 0
         IF (key/=ilast) morefg = 1
         CALL deluci(key)
         IF (morefg/=1) EXIT Loop_1_2
      END DO Loop_1_2
   END IF
   200 CLOSE(UNIT = Funit)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a80)

END SUBROUTINE haddff


SUBROUTINE hadd(Operno, Idno, Likeop)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Operno
   INTEGER :: Idno
   INTEGER :: Likeop
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint
   CHARACTER(1), DIMENSION(8) :: cstr1
   INTEGER :: erec, found, i, i0, i1, icnt, key, len, srec
   CHARACTER(8) :: istr, lstr
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, cvarar, getse, getuci, intchr, preuci, putuci, rngchk
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an operation to all tables of an operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation type (3-reach,11-report)
   !     IDNO   - id number of new operation
   !     LIKEOP - operation from which to take defaults

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     set like string to search for
   lstr = " "
   len = 5
   CALL intchr(Likeop, len, i0, i, cstr1(1))
   CALL carvar(len, cstr1, len, lstr)
   !     set new string to replace it with
   istr = " "
   len = 5
   CALL intchr(Idno, len, i0, i, cstr1(1))
   CALL carvar(len, cstr1, len, istr)

   !     find starting and ending records for this operation type block
   i = 100
   icnt = 0
   found = 0
   100 icnt = icnt + 1
   CALL getse(i, icnt, srec, erec)

   IF (srec/=0) THEN
      !         a block exists, check for right type
      key = srec
      !         back up to previous record
      CALL preuci(key)
      CALL getuci(i0, key, ucibf)
      !         see if this record contains the keyword we desire
      IF ((Operno == 3 .AND. ucibf(1:6) == "RCHRES") .OR. (Operno == 10 .AND. ucibf(1:6) == &
            "BMPRAC") &
            & .OR. (Operno == 11 .AND. ucibf(1:6) == "REPORT")) THEN
         !           yes, found keyword we want
         found = 1
         key = srec
         CALL getuci(i0, key, ucibf)
         Loop_1_1: DO
            !             in operation type blocks
            CALL cvarar(len, ucibf, len, cstr1)
            IF (chrint(len, cstr1) > 0) THEN
               !               this looks like an operation line
               CALL rngchk(Operno, key, ucibf)
               IF (ucibf(1:len) == lstr(1:len) .AND. &
                     & (ucibf(6:6 + len - 1) == lstr(1:len) .OR. ucibf(6:6 + len - 1) == &
                     "     ")) THEN
                  !                 found a record to copy for the new operation
                  ucibf(1:len) = istr(1:len)
                  ucibf(6:6 + len - 1) = "     "
                  CALL putuci(ucibf, i1, key)
               END IF
            END IF
            CALL getuci(i0, key, ucibf)
            IF (key == erec) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF
   !       if this block not yet found, return and try next one
   IF (found == 0 .AND. srec/=0) GOTO 100

END SUBROUTINE hadd


SUBROUTINE getseo(Operno, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Operno
   INTEGER, INTENT(INOUT) :: Srec
   INTEGER :: Erec
   !
   ! Local variable declarations
   !
   INTEGER :: i, i1, j, key
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, preuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get the start and end of an operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation type (1-PERLND,3-RCHRES)
   !     SREC   - starting record
   !     EREC   - ending record

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   j = 1
   Loop_1_1: DO
      i = 100
      CALL getse(i, j, Srec, Erec)
      key = Srec
      CALL preuci(key)
      CALL getuci(i1, key, ucibf)
      IF ((Operno == 1 .AND. ucibf(1:6) == "PERLND") .OR. (Operno == 3 .AND. ucibf(1:6) == &
            "RCHRES") .OR. &
            & (Operno == 10 .AND. ucibf(1:6) == "BMPRAC") .OR. (Operno == 11 .AND. ucibf(1:6) == &
            "REPORT")) &
            & THEN
         j = 12
      ELSE
         j = j + 1
         Srec = 0
         Erec = 0
      END IF
      IF (j >= 12) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE getseo


SUBROUTINE haopsq(Copno, Idno, Cb4op, B4id)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(6), INTENT(IN) :: Copno
   INTEGER :: Idno
   CHARACTER(6), INTENT(IN) :: Cb4op
   INTEGER, INTENT(IN) :: B4id
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, i, i0, i1, i8, itmp, key, len, srec
   CHARACTER(1), DIMENSION(80) :: cstr1
   REAL :: found, operno
   CHARACTER(80) :: ucibf
   EXTERNAL addopn, carvar, cvarar, getse, getuci, intchr, preuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an operation to the operation sequence block, before this op

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     COPNO  - operation type
   !     IDNO   - id number of new operation
   !     CB4OP  - operation to put this one before
   !     B4ID   - operation id to put this one before

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i8 = 8

   !     add entry in opn seq block
   blkid = 3
   !     find starting and ending records for this block
   CALL getse(blkid, i1, srec, erec)

   IF (srec/=0) THEN
      !       this block exists
      CALL preuci(erec)
      key = srec
      CALL getuci(i0, key, ucibf)
      CALL getuci(i0, key, ucibf)
      found = 0
      Loop_1_1: DO
         READ(ucibf, 99001) itmp

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(12X, i8, 60X)
         !           this is the record
         IF (itmp == B4id .AND. ucibf(7:12) == Cb4op) found = 1
         !           get next record
         IF (found == 0) CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) THEN

            IF (found > 0) THEN
               ucibf = "      " // Copno // "            "
               len = 80
               CALL cvarar(len, ucibf, len, cstr1)
               CALL intchr(Idno, i8, i0, i, cstr1(13))
               CALL carvar(len, cstr1, len, ucibf)
               CALL preuci(key)
               CALL putuci(ucibf, i1, key)
               IF (Copno == "PERLND") THEN
                  operno = 1
               ELSE IF (Copno == "IMPLND") THEN
                  operno = 2
               ELSE IF (Copno == "RCHRES") THEN
                  operno = 3
               ELSE IF (Copno == "BMPRAC") THEN
                  operno = 10
               ELSE IF (Copno == "REPORT") THEN
                  operno = 11
               END IF
               CALL addopn(operno, Idno)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE haopsq


SUBROUTINE haddts(Operno, Idno, Likeid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Operno
   INTEGER :: Idno
   INTEGER :: Likeid
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, i, i0, i4, len
   CHARACTER(20) :: cstr
   CHARACTER(1), DIMENSION(20) :: lstr1, nstr1
   EXTERNAL cvarar, hcopts, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add time series records for a new operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation to which this id belongs (1-per,2-imp,3-rch)
   !     IDNO   - id number
   !     LIKEID - operation number that this one is like

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i4 = 4

   IF (Operno == 11) THEN
      !       add a report
      cstr = "REPORT              "
   ELSE IF (Operno == 10) THEN
      !       add a bmprac
      cstr = "BMPRAC              "
   END IF
   len = 10
   CALL cvarar(len, cstr, len, lstr1)
   CALL intchr(Likeid, i4, i0, i, lstr1(7))
   CALL cvarar(len, cstr, len, nstr1)
   CALL intchr(Idno, i4, i0, i, nstr1(7))

   blkid = 5
   CALL hcopts(blkid, len, lstr1, nstr1)
   blkid = 7
   CALL hcopts(blkid, len, lstr1, nstr1)
   blkid = 8
   CALL hcopts(blkid, len, lstr1, nstr1)
   blkid = 10
   CALL hcopts(blkid, len, lstr1, nstr1)

END SUBROUTINE haddts


SUBROUTINE hcopts(Blkid, Len, Lstr1, Nstr1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Len
   INTEGER :: Blkid
   CHARACTER(1), DIMENSION(Len) :: Lstr1
   CHARACTER(1), DIMENSION(Len) :: Nstr1
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: cstr, nstr
   INTEGER :: erec, i0, i1, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, getse, getseo, getuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     copy time series records for a new operation like an existing op

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BLKID  - block to search
   !     LEN    - length of string
   !     LSTR1  - character string to search for
   !     NSTR1  - new character string

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     find starting and ending records for this block
   CALL getse(Blkid, i1, srec, erec)
   IF (srec/=0) THEN
      !       this block exists
      cstr = "                    "
      nstr = "                    "
      !       convert to character string for searching
      CALL carvar(Len, Lstr1, Len, cstr)
      CALL carvar(Len, Nstr1, Len, nstr)
      key = srec
      CALL getuci(i0, key, ucibf)
      Loop_1_1: DO
         IF (Blkid == 5) THEN
            !           in external sources block
            IF (ucibf(44:44 + Len - 1) == cstr(1:Len) .AND. &
                  & (ucibf(54:57) == cstr(7:10) .OR. ucibf(54:57) == "    ")) THEN
               !             found one, copy it
               ucibf(44:44 + Len - 1) = nstr(1:Len)
               CALL putuci(ucibf, i1, key)
            END IF
         ELSE IF (Blkid == 7 .OR. Blkid == 10) THEN
            !           in network block or schematic block
            IF (ucibf(44:44 + Len - 1) == cstr(1:Len) .AND. &
                  & (ucibf(54:57) == cstr(7:10) .OR. ucibf(54:57) == "    ")) THEN
               !             found one, copy it
               ucibf(44:44 + Len - 1) = nstr(1:Len)
               CALL putuci(ucibf, i1, key)
            ELSE IF (ucibf(1:Len) == cstr(1:Len)) THEN
               !             found one, copy it
               ucibf(1:Len) = nstr(1:Len)
               CALL putuci(ucibf, i1, key)
            END IF
         ELSE IF (Blkid == 8) THEN
            !           in external targets block
            IF (ucibf(1:Len) == cstr(1:Len)) THEN
               !             found one, copy it
               ucibf(1:Len) = nstr(1:Len)
               CALL putuci(ucibf, i1, key)
            END IF
         END IF
         CALL getuci(i0, key, ucibf)
         IF (key == erec) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE hcopts
