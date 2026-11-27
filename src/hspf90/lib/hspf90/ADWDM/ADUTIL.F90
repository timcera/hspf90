!

SUBROUTINE zstcma(icmd, iav)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set command availability

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: icmd
   INTEGER, INTENT(IN) :: iav

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ICMD   - command id number
   !  IAV    - availability code =0 - NO, 1 - YES

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (icmd >= 1 .AND. icmd <= 26) THEN
      !     valid command
      zcmdav(icmd) = iav
      !     command status has changed
      zcmdst = 1
   END IF

END SUBROUTINE zstcma


SUBROUTINE zscini
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  initialize screen for a new menu

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  no active highlight
   zhllin = 0
   zhllen = 0
   zhlcol = 0

   IF (zmnsav == 0) THEN
      !     dont save any of old text
      IF (zwldfl/=0) THEN
         !        ZMNWLD was called, so file names matching the wildcard entered on
         !        a file menu caused the number of lines actually in ZMNTXT to be
         !        accurately reflected by ZWLDLI, but not ZMNNLI.
         zmnnli = zwldli
         zwldfl = 0
      END IF
      DO i = 1, zmnnli
         zmntxt(i) = " "
         zmnlen(i) = 0
      END DO
      zmnnli = 0
   END IF

   !  remove centering
   zcwid = 0
   zclen = 0

   zmncsl = 1

   !  assume no error
   zerr = 0
   zescst = 0
   zret = 0

   IF (zwn2id == 0) THEN
      !     init lengths of text in middle box
      DO i = 1, zb2n
         zb2len(i) = 0
      END DO
   END IF

   !  init lengths of text in third box
   DO i = 1, zb3n
      zmslen(i) = 0
   END DO

END SUBROUTINE zscini


SUBROUTINE gstglv(gloid, flen, ilen, strin1, icnt, ival)
   USE hspf_global_response_state, ONLY: &
         mxasvl, &
         zglcnt, &
         zglpos, &
         zgllen, &
         zglfln, &
         zglfct, &
         zglavl, &
         zglnam, &
         zglval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set global responses for use in a number of aide screens

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(IN) :: gloid
   INTEGER, INTENT(IN) :: flen
   INTEGER, INTENT(IN) :: ilen
   CHARACTER(1), INTENT(IN), DIMENSION(ilen) :: strin1
   INTEGER, INTENT(IN) :: icnt
   INTEGER, INTENT(IN), DIMENSION(icnt) :: ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GLOID  - global response id
   !  FLEN   - field length of this global response
   !  ILEN   - total length of this global response
   !  STRIN1 - this global response
   !  ICNT   - count of global response values
   !  IVAL   - values associated with global response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: frepos, i, j, len, nxtid, nxtpos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  assume first one
   nxtid = 1
   nxtpos = 1

   IF (zglcnt > 0) THEN
      !     already have some, are we replacing?
      frepos = zglpos(zglcnt) + zgllen(zglcnt)
      loop_1_1: DO
         IF (gloid == zglnam(nxtid)) THEN
            !           replacing this one, clear it out
            len = zgllen(nxtid)
            !           move values over
            DO i = zglpos(nxtid), frepos - len
               zglval(i) = zglval(i + len)
            END DO
            !           update positions
            nxtpos = zglpos(nxtid)
            DO i = nxtid, zglcnt - 1
               zglnam(i) = zglnam(i + 1)
               zglpos(i) = nxtpos
               zgllen(i) = zgllen(i + 1)
               nxtpos = nxtpos + zgllen(i)
               zglfln(i) = zglfln(i + 1)
               zglfct(i) = zglfct(i + 1)
               DO j = 1, mxasvl
                  zglavl(j, i) = zglavl(j, i + 1)
               END DO
            END DO
            nxtid = zglcnt
            zglcnt = zglcnt - 1
            IF (zglcnt > 0) THEN
               !              free at end of existing stuff
               frepos = zglpos(zglcnt) + zgllen(zglcnt)
            ELSE
               !              free at beginning
               frepos = 1
            END IF
         ELSE
            !           try next one
            nxtid = nxtid + 1
         END IF
         !        more to check?
         IF (nxtid > zglcnt) THEN
            !           update position
            nxtpos = frepos
            EXIT loop_1_1
         END IF
      END DO loop_1_1
   END IF

   zglcnt = nxtid
   zglnam(zglcnt) = gloid
   zglpos(zglcnt) = nxtpos
   zgllen(zglcnt) = ilen
   zglfln(zglcnt) = flen
   zglfct(zglcnt) = icnt
   DO i = 1, ilen
      zglval(nxtpos) = strin1(i)
      nxtpos = nxtpos + 1
   END DO
   DO i = 1, icnt
      zglavl(i, zglcnt) = ival(i)
   END DO
   zglavl(icnt + 1, zglcnt) = -999

END SUBROUTINE gstglv


SUBROUTINE ggtglv(flen, isglvl, strin1, ilen)
   USE hspf_global_response_state, ONLY: &
         zglcnt, &
         zglpos, &
         zglfln, &
         zglfct, &
         zglnam, &
         zglval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get global responses for a given id

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: flen
   INTEGER, INTENT(IN) :: isglvl
   CHARACTER(1), INTENT(INOUT), DIMENSION(*) :: strin1
   INTEGER, INTENT(OUT) :: ilen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FLEN   - field length of this global response
   !  ISGLVL - get only the single value specified
   !  ILEN   - total length of this global response
   !  STRIN1 - this global response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: gloid, tmpnam
   INTEGER :: i, ians, id, if, il, ipos, itmp, jpos, len, mlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (flen >= 9) THEN
      mlen = 8
   ELSE
      mlen = flen - 1
   END IF
   WRITE(gloid, 99001)(strin1(i), i = 2, mlen + 1)

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(8A1)

   ilen = 0
   id = 0
   loop_1_1: DO
      id = id + 1
      tmpnam = zglnam(id)
      IF (gloid(1:mlen) == tmpnam(1:mlen)) THEN
         !        this is it
         ipos = 1
         IF (flen <= zglfln(id)) THEN
            !           truncate possible values
            len = flen
         ELSE
            !           pad global values
            len = zglfln(id)
         END IF
         IF (isglvl == 0) THEN
            !           all values being returned
            if = 1
            il = zglfct(id)
         ELSE
            !           just one value being returned
            if = isglvl
            il = isglvl
         END IF

         DO ians = if, il
            jpos = zglpos(id) + (ians - 1) * zglfln(id)
            DO itmp = 1, len
               strin1(ipos) = zglval(jpos)
               ipos = ipos + 1
               jpos = jpos + 1
            END DO
            IF (len < flen) THEN
               !              pad values
               DO itmp = len + 1, flen
                  strin1(ipos) = " "
                  ipos = ipos + 1
               END DO
            END IF
         END DO
         id = zglcnt
         ilen = ipos - 1
      END IF
      IF (id >= zglcnt) THEN

         IF (ilen == 0) WRITE(99, *) "problem in GGTGLV, didnt find", gloid, zglcnt
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END SUBROUTINE ggtglv


SUBROUTINE ggtgla(glnam, glind, glaval)
   USE hspf_global_response_state, ONLY: &
         zglcnt, &
         zglavl, &
         zglnam
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get global response associated value for a given id and index

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(IN) :: glnam
   INTEGER, INTENT(IN) :: glind
   INTEGER, INTENT(OUT) :: glaval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GLNAM  - global value name
   !  GLIND  - global value index number
   !  GLAVAL - global value assoc value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: id

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   id = 0
   glaval = -999
   loop_1_1: DO
      id = id + 1
      IF (glnam == zglnam(id)) THEN
         !        this is it
         glaval = zglavl(glind, id)
         id = zglcnt + 1
      END IF
      IF (id >= zglcnt) THEN

         !       didnt find it
         IF (id == zglcnt) WRITE(99, *) "problem in GGTGLA, didnt find", glnam, zglcnt
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END SUBROUTINE ggtgla


FUNCTION zchkst(ilen, icnt, obuff, lrspst)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  check a string, using a global value if needed

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: ilen
   INTEGER, INTENT(IN) :: icnt
   CHARACTER(1), INTENT(IN), DIMENSION(ilen) :: obuff
   CHARACTER(1), INTENT(IN), DIMENSION(ilen, icnt) :: lrspst

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXRSL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ichk, isgval, lcnt, tlen
   CHARACTER(1), DIMENSION(mxrsln) :: tmpstr

   !  + + + FUNCTIONS + + +
   INTEGER :: zchkst
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, ggtglv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (lrspst(1, 1) == "?") THEN
      !     global value, make temp copy
      CALL chrchr(ilen, lrspst, tmpstr)
      !     get the valid global values
      isgval = 0
      CALL ggtglv(ilen, isgval, tmpstr, tlen)
      lcnt = tlen / ilen
      ichk = chkstr(ilen, lcnt, obuff, tmpstr)
   ELSE
      !     local value, check it
      ichk = chkstr(ilen, icnt, obuff, lrspst)
   END IF

   zchkst = ichk

END FUNCTION zchkst


SUBROUTINE zcnter(zbn, zhllen, zmnnli, zmntxt, zmnlen, zhllin, zhlcol, zclen, zcwid)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  center menu text

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: zbn
   INTEGER, INTENT(IN) :: zhllen
   INTEGER, INTENT(INOUT) :: zmnnli
   CHARACTER(78), INTENT(INOUT), DIMENSION(*) :: zmntxt
   INTEGER, INTENT(INOUT), DIMENSION(*) :: zmnlen
   INTEGER, INTENT(INOUT) :: zhllin
   INTEGER, INTENT(INOUT) :: zhlcol
   INTEGER, INTENT(OUT) :: zclen
   INTEGER, INTENT(OUT) :: zcwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ZBN    - box length
   !  ZHLLEN - highlight length
   !  ZMNNLI - number of lines in menu
   !  ZMNTXT - text of menu
   !  ZMNLEN - length of text lines
   !  ZHLLIN - highlighted line number
   !  ZHLCOL - highlighted column number
   !  ZCLEN  - number of lines moved to center
   !  ZCWID  - number of characters moved to center

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(78) :: blnk, zdmtxt
   INTEGER :: i, ilen, mxlen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "

   mxlen = 0
   DO i = 1, zmnnli
      !     find longest string
      ilen = zlntxt(zmntxt(i))
      IF (ilen > mxlen) mxlen = ilen
   END DO
   !  center horizontally
   zcwid = (78 - mxlen) / 2

   !  center message vertically
   IF (zmnnli < zbn - 1) THEN
      !     if only using part of data screen
      zclen = (zbn - zmnnli) / 2
   ELSE
      !     no vertical centering needed
      zclen = 0
   END IF
   !  adjust text array
   DO i = zmnnli, 1, -1
      IF (zcwid > 0) THEN
         !        center text horizontally
         zdmtxt = blnk(1:zcwid) // zmntxt(i)
      ELSE
         !        no centering required
         zdmtxt = zmntxt(i)
      END IF
      zmntxt(i + zclen) = zdmtxt
      ilen = zlntxt(zmntxt(i + zclen))
      !         write more than currently on screen
      IF (ilen > zmnlen(i + zclen)) zmnlen(i + zclen) = ilen
   END DO
   IF (zclen > 0) THEN
      !     clear first lines
      DO i = 1, zclen
         zmntxt(i) = " "
         zmnlen(i) = 0
      END DO
      !     change the number of text lines
      zmnnli = zmnnli + zclen
   END IF
   IF (zhllen > 0) THEN
      !     move highlight down
      zhllin = zhllin + zclen
      zhlcol = zhlcol + zcwid
   END IF

END SUBROUTINE zcnter
