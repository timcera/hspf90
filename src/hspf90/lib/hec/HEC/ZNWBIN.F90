SUBROUTINE znwbin(Ifltab)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kfsize, &
         kbnblk, &
         kbnrem, &
         kbnsiz, &
         kanbin, &
         kbsadd, &
         kbins, &
         kbover
   USE hec_zdssiz_state, ONLY: ipbadd, &
         ipnbin, &
         izero, &
         jpnbin
   USE hec_zdsslz_state, ONLY: lintab
   USE hec_zdssbz_state, ONLY: jbuff, &
         lsbuff
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   !
   ! Local variable declarations
   !
   INTEGER :: i, isize, iwrd, n
   INTEGER(KIND=INT32) :: irec, nrec
   EXTERNAL zgetad, zgetrw, zgtrec, zptrec
   !
   ! End of declarations
   !

   !     Set up a new pathname Bin.  If a new Bin Block is needed,
   !     add it to the end of the file

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 14) WRITE(MUnit, 99001) Ifltab(KBnrem)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZNWBIN", /, t12, "Bins Remaining:", i4)

   !     Record that we are using a new bin
   Ifltab(KBins) = Ifltab(KBins) + 1

   !     If we will be adding a new pathname block area, then
   !     keep the path bins on record boundaries
   !     This will waste a little space, but improve speed significantly
   !     E.g., starting at words 1 or 225 or 449 or 673 on the Harris,
   !     1 on the PC or other computer where the bin size is the same as
   !     the record length.
   IF (Ifltab(KBnrem) <= 0) THEN
      CALL zptrec(Ifltab, IZero, 1, Ifltab(KFsize), .FALSE.)
      CALL zgetrw(Ifltab(KFsize), irec, iwrd)
      !     I = (IWRD-2) / INT(IFLTAB(KBNSIZ))
      !     JWRD = ((I + 1) * INT(IFLTAB(KBNSIZ))) + 1
      !     ISIZE = JWRD - IWRD
      !     IFLTAB(KFSIZE) = IFLTAB(KFSIZE) + ISIZE
      IF (iwrd/=1) THEN
         nrec = irec + 1
         CALL zgetad(Ifltab(KFsize), nrec, 1)
      END IF
   END IF

   IF (LIntab) THEN
      !     Are there any more pathname bins in this block?
      n = Ifltab(KBnsiz) - 1
      IF (Ifltab(KBnrem) <= 0) THEN
         !     Write a new pathname block area at the end of the file
         !     First, update pointer to next path block
         IPnbin(n) = Ifltab(KFsize)
      ELSE
         IPnbin(n) = Ifltab(KAnbin)
      END IF

      i = Ifltab(KBnsiz)
      CALL zptrec(Ifltab, IPnbin(1), i, IPbadd, .TRUE.)
      Ifltab(KBover) = Ifltab(KBover) + 1
   END IF

   IF (Ifltab(KBnrem) <= 0) THEN
      !     Second, update last bin to point to new block for catalog
      n = Ifltab(KBnsiz)
      !     N = INT(IFLTAB(KBNSIZ))
      CALL zgtrec(Ifltab, IPnbin, n, Ifltab(KAnbin), .TRUE.)
      IPnbin(n) = Ifltab(KFsize)
      CALL zptrec(Ifltab, IPnbin(1), n, Ifltab(KAnbin), .TRUE.)

      !     Set location of pathname block at end of file
      Ifltab(KBnrem) = Ifltab(KBnblk) - 1
      Ifltab(KAnbin) = Ifltab(KFsize)
      !     Store a new pathname block area (zero filled)
      isize = -(Ifltab(KBnblk) * Ifltab(KBnsiz))
      !     (This call keeps this block in memory - for speed only)
      CALL zptrec(Ifltab, IZero, 1, Ifltab(KAnbin), .TRUE.)
      CALL zptrec(Ifltab, IZero, isize, Ifltab(KAnbin), .FALSE.)
      LSbuff(JBuff) = .TRUE.
      !     Now update the file size
      Ifltab(KFsize) = Ifltab(KFsize) + abs(isize)
      Ifltab(KBsadd) = Ifltab(KFsize)

   ELSE
      Ifltab(KBnrem) = Ifltab(KBnrem) - 1
   END IF
   JPnbin = 1
   DO i = 1, Ifltab(KBnsiz)
      IPnbin(i) = 0
   END DO
   IPbadd = Ifltab(KAnbin)
   !     UPDATE THE LOCATION OF THE NEXT PATHNAME BIN
   IF (Ifltab(KBnrem) > 0) Ifltab(KAnbin) = Ifltab(KAnbin) + Ifltab(KBnsiz)

   IF (MLevel >= 14) WRITE(MUnit, 99002)
   99002 FORMAT(t6, "-----DSS---Debug:  Exit  ZNWBIN")

END SUBROUTINE znwbin
