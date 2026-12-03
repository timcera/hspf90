SUBROUTINE zfsize(Ifltab)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: khsize, &
         khash, &
         ktable, &
         kbnblk, &
         kbnsiz
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdsslz_state, ONLY: lszset, &
         lstabl
   USE hec_zdssnz_state, ONLY: nsize
   USE hec_zdssiz_state, ONLY: ihsize
   USE hec_zdsscz_state, ONLY: csize
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   INTEGER, DIMENSION(8), SAVE :: ibsize, irange, jhashs, nbinbk
   EXTERNAL upcase
   !
   ! End of declarations
   !

   !     This subroutine sets the file size parameters based
   !     on a ZSET call with the parameter 'SIZE', or uses
   !     a default file size.

   !     The parameters set include:
   !        The Hash size (number of hashes possible)
   !        The Bin size (how large a pathname bin is)
   !        The number of bins per block (how many pathname
   !        bins are grouped together)
   !        The structure type:
   !              Type 1:  With hash table for dynamic data bases
   !              Type 2:  No hash table (hash directly to bins) for
   !                       somewhat stable data bases

   !   Size        Hash   Bin  N Bins  Target    Target         Default
   !   Name        Size  Size  Block   Number    Range           Range
   !   ----        ----  ----  -----   ------    -----           -----
   !   Tiny           8    56    4       20       1-50            1-20
   !   Extra Small   32    56    4       50       1-200          21-99
   !   Small        128   112    8      200     100-1,000       100-499
   !   Medimum      512   112   16    1,000     200-5,000       500-1,999
   !   Large       1024   112   32    4,000   1,000-10,000    2,000-7,999
   !   Extra Large 2048   112   32   10,000   2,000-20,000    8,000-14,999
   !   Huge        4096   112   32   20,000   5,000-50,000   15,000-29,999
   !   Extra Huge  8192   112   32   50,000     >20,000         >30,000

   !     In the preceding table, the target number and target range are
   !     the optimal number of records in the file, while the default
   !     range is the size selected when a number of pathnames is
   !     passed in a ZSET 'SIZE' call.

   !     Written by Bill Charley at HEC, 1988.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSMZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSCZ

   !     Set file size parameters

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !     Note:  If IBSIZE is increased, change the dimension of IPNBIN
   !     in the common ZDSSIZ also.
   !     DATA JHASHS(1), IBSIZE(1), NBINBK(1), IRANGE(1)
   !    * /           8,        56,         4,        1/
   !     DATA JHASHS(2), IBSIZE(2), NBINBK(2), IRANGE(2)
   !    * /          32,        56,         4,       21/
   !     DATA JHASHS(3), IBSIZE(3), NBINBK(3), IRANGE(3)
   !    * /         128,       112,         8,      100/
   !     DATA JHASHS(4), IBSIZE(4), NBINBK(4), IRANGE(4)
   !    * /         512,       112,        16,      500/
   !     DATA JHASHS(5), IBSIZE(5), NBINBK(5), IRANGE(5)
   !    * /        1024,       112,        32,     2000/
   !     DATA JHASHS(6), IBSIZE(6), NBINBK(6), IRANGE(6)
   !    * /        2048,       112,        32,     8000/
   !     DATA JHASHS(7), IBSIZE(7), NBINBK(7), IRANGE(7)
   !    * /        4096,       112,        32,    15000/
   !     DATA JHASHS(8), IBSIZE(8), NBINBK(8), IRANGE(8)
   !    * /        8192,       112,        32,    30000/

   DATA jhashs(1), ibsize(1), nbinbk(1), irange(1)/8, 63, 4, 1/
   DATA jhashs(2), ibsize(2), nbinbk(2), irange(2)/32, 63, 4, 21/
   DATA jhashs(3), ibsize(3), nbinbk(3), irange(3)/128, 127, 8, 100/
   DATA jhashs(4), ibsize(4), nbinbk(4), irange(4)/512, 127, 16, 500/
   DATA jhashs(5), ibsize(5), nbinbk(5), irange(5)/1024, 127, 32, 2000/
   DATA jhashs(6), ibsize(6), nbinbk(6), irange(6)/2048, 127, 32, 8000/
   DATA jhashs(7), ibsize(7), nbinbk(7), irange(7)/4096, 127, 32, 15000/
   DATA jhashs(8), ibsize(8), nbinbk(8), irange(8)/8192, 127, 32, 30000/

   !     DATA JHASHS(1), IBSIZE(1), NBINBK(1), IRANGE(1)
   !    * /           8,        64,         4,        1/
   !     DATA JHASHS(2), IBSIZE(2), NBINBK(2), IRANGE(2)
   !    * /          32,        64,         4,       21/
   !     DATA JHASHS(3), IBSIZE(3), NBINBK(3), IRANGE(3)
   !    * /         128,       128,         8,      100/
   !     DATA JHASHS(4), IBSIZE(4), NBINBK(4), IRANGE(4)
   !    * /         512,       128,        16,      500/
   !     DATA JHASHS(5), IBSIZE(5), NBINBK(5), IRANGE(5)
   !    * /        1024,       128,        32,     2000/
   !     DATA JHASHS(6), IBSIZE(6), NBINBK(6), IRANGE(6)
   !    * /        2048,       256,        32,     8000/
   !     DATA JHASHS(7), IBSIZE(7), NBINBK(7), IRANGE(7)
   !    * /        4096,       256,        32,    15000/
   !     DATA JHASHS(8), IBSIZE(8), NBINBK(8), IRANGE(8)
   !    * /        8192,       256,        32,    30000/

   IF (MLevel >= 12) WRITE(MUnit, 99001) LSzset, NSize, IHsize, CSize
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZFSIZE", /, t12, "LSZSET, NSIZE, IHSIZE, CSIZE: ", l2&
         , &
         2I5, 2X, a)

   !     If a ZSET 'SIZE' call has been made, determine proper parameter
   IF ((IHsize <= 0) .OR. (IHsize >= 9)) THEN

      IF (LSzset) THEN
         IHsize = 0

         IF (CSize(1:2)/="  ") THEN
            CALL upcase(CSize)

            i = index(CSize, "TINY")
            IF (i > 0) THEN
               IHsize = 1
               GOTO 20
            END IF

            i = index(CSize, "SMAL")
            IF (i > 0) THEN
               j = index(CSize, "EX")
               IF (j > 0) THEN
                  IHsize = 2
               ELSE
                  IHsize = 3
               END IF
               GOTO 20
            END IF

            i = index(CSize, "MED")
            IF (i > 0) THEN
               IHsize = 4
               GOTO 20
            END IF

            i = index(CSize, "LARG")
            IF (i > 0) THEN
               j = index(CSize, "EX")
               IF (j == 0) THEN
                  IHsize = 5
               ELSE
                  IHsize = 6
               END IF
               GOTO 20
            END IF

            i = index(CSize, "HUGE")
            IF (i > 0) THEN
               j = index(CSize, "EX")
               IF (j == 0) THEN
                  IHsize = 7
               ELSE
                  IHsize = 8
               END IF
            END IF

         ELSE
            DO i = 1, 8
               IF (NSize >= irange(i)) IHsize = i
            END DO
         END IF

         20 IF (IHsize == 0) THEN
            IF (MLevel >= 1) WRITE(MUnit, 99002) NSize, CSize
            99002 FORMAT(/, " -----DSS***  ZOPEN - Error:  Illegal File Size Set", &
                  /" Number of Records Set:", i7, "  Size Name Set: ", a, /, &
                  " --- The Default File Size Will Be Used ---", /)
            IHsize = 4
         END IF

      ELSE
         IHsize = 4
      END IF
   END IF

   Ifltab(KHsize) = IHsize
   Ifltab(KHash) = int(jhashs(IHsize))
   Ifltab(KBnblk) = int(nbinbk(IHsize))
   Ifltab(KBnsiz) = int(ibsize(IHsize))

   IF (LStabl) THEN
      Ifltab(KTable) = 2
   ELSE
      Ifltab(KTable) = 1
   END IF

   IF (MLevel >= 12) WRITE(MUnit, 99003) IHsize, Ifltab(KTable)
   99003 FORMAT(t8, "-----DSS---Debug:  Exit  ZFSIZE;  Size:", i3, ",  Ktable:", i3)

END SUBROUTINE zfsize
