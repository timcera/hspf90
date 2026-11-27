!     SUBROUTINE ZREAD6 ( IFLTAB, CPATH, NPATH, IHEAD, NHEAD,

!    * IDATA, NDATA, IPLAN, LFOUND)

SUBROUTINE zread(Ifltab, Cpath, Npath, Ihead, Nhead, Idata, Ndata, Iplan, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdsskz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(OUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(OUT) :: Nhead
   INTEGER, INTENT(OUT), DIMENSION(*) :: Idata
   INTEGER, INTENT(OUT) :: Ndata
   INTEGER, INTENT(INOUT) :: Iplan
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   INTEGER :: i, jd, jh, md, mh, nd, nda, nh, nha, nihead, np
   INTEGER, DIMENSION(2) :: iarray
   INTEGER(KIND=INT32), DIMENSION(2) :: iihead
   LOGICAL :: lend
   EXTERNAL chrlnb, zrdbuf, zreadx
   !
   ! End of declarations
   !

   !     Replaced by ZREADX
   !     ZREAD is used where only small integers are stored
   !     (ZREADX and ZWRITX stores large integers)

   !     IPLAN is a code:
   !     IPLAN = 0:  Use limits NHEAD and NDATA, but do not update NHEAD,
   !                 and NDATA
   !     IPLAN = 1:  Use limits, but update NHEAD and NDATA
   !     IPLAN = 2:  Same as 1, but do not write a warning message if data
   !                 is not found

   !     **** NHEAD AND NDATA MUST BE VARIABLES!!! *****

   !     Written by Bill Charley at HEC, 1989.

   !     INTEGER*6 IFLTAB(*), IIHEAD(2)

   !     INTEGER IFLTAB(*), IIHEAD(2)

   !ADD C.ZDSSKZ

   CALL chrlnb(Cpath(1:Npath), np)
   CALL zreadx(Ifltab, Cpath(1:np), iihead, 2, nihead, Ihead, 0, i, Ihead, 0, jh, Idata, 0, jd, 0, &
         & Lfound)

   IF (Lfound) THEN

      !     Was this data stored by the actual ZWRITE?
      IF (nihead == 2) THEN
         nh = iihead(1)
         nd = iihead(2)
         mh = ((nh - 1) / IWord(8)) + 1
         md = ((nd - 1) / IWord(8)) + 1
         IF ((mh/=jh) .OR. (md/=jd)) THEN
            !     No, report number rounded up (if necessary)
            nh = jh * IWord(8)
            nd = jd * IWord(8)
         END IF

      ELSE
         nh = jh * IWord(8)
         nd = jd * IWord(8)
      END IF

      !     Can we do a straight forward retrieve?
      mh = min0(nh, Nhead) / IWord(8)
      md = min0(nd, Ndata) / IWord(8)

      IF ((mh == jh) .AND. (md == jd)) THEN
         CALL zrdbuf(Ifltab, Cpath(1:np), Ihead, jh, mh, Idata, jd, md, lend, Iplan, Lfound)

      ELSE
         !     Need to read data and header as portions.  This will not
         !     be done too often, so we can make a few calls to ZRDBUF.
         nha = min0(nh, Nhead)
         nda = min0(nd, Ndata)
         jh = ((nha - 1) / IWord(8)) + 1
         jd = ((nda - 1) / IWord(8)) + 1

         IF (nha > 0) THEN
            CALL zrdbuf(Ifltab, Cpath(1:np), Ihead, mh, i, Idata, 0, i, lend, Iplan, Lfound)
            IF (mh/=jh) THEN
               !     Retrieve the last small integer word of the header
               CALL zrdbuf(Ifltab, Cpath(1:np), iarray, 1, i, Idata, 0, i, lend, Iplan, Lfound)
               Ihead(nha) = iarray(1)
            END IF
         END IF

         IF (nda > 0) THEN
            CALL zrdbuf(Ifltab, Cpath(1:np), Ihead, 0, i, Idata, md, i, lend, Iplan, Lfound)
            IF (md/=jd) THEN
               !     Retrieve the last small integer word of the data
               CALL zrdbuf(Ifltab, Cpath(1:np), Ihead, 0, i, iarray, 1, i, lend, Iplan, Lfound)
               Idata(nda) = iarray(1)
            END IF
         END IF

      END IF

      Ifltab(KRbnpa) = 0

   ELSE

      nh = 0
      nd = 0

   END IF

   IF (Iplan/=0) THEN
      Nhead = min0(nh, Nhead)
      Ndata = min0(nd, Ndata)
   END IF

   Ifltab(KRbnpa) = -1

END SUBROUTINE zread
