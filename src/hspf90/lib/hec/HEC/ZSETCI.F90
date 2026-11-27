SUBROUTINE zsetci(Ifltab, Cpart, Lpart, Jcomp, Dbase, Ldbase, Ldhigh, Npre, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssts_state
   USE hec_zdssnz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(INOUT), DIMENSION(6) :: Cpart
   LOGICAL, INTENT(INOUT), DIMENSION(6) :: Lpart
   INTEGER, INTENT(INOUT) :: Jcomp
   REAL, INTENT(INOUT) :: Dbase
   LOGICAL, INTENT(INOUT) :: Ldbase
   LOGICAL, INTENT(INOUT) :: Ldhigh
   INTEGER, INTENT(INOUT) :: Npre
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   REAL :: b
   INTEGER :: i, ibase, ibpos, idiff, il, iosize, ipos, j, jlen, jnext, jpos, jsize, n, nbytes, &
         & next, nlen, nparts
   LOGICAL :: l
   INTEGER(KIND=INT32) :: nadd
   INTEGER, DIMENSION(6) :: npart
   EXTERNAL chgtyp, chrhol, chrlnb, puthol, zgetci, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Set default compression information in a DSS file.
   !     This will cause data, based on their pathname parts,
   !     to be compressed according to this info, if ICOMP
   !     in ZSRTSX is zero, or ZSRTS is called.  (If it is greater
   !     than zero, that scheme is used, less than zero, no
   !     compression will take place.
   !     To remove a set of compression info, set JCOMP to zero.

   !     Definition of settings
   !        JCOMP:  Compression scheme:
   !                   0:  Clear (remove) scheme now set
   !                   1:  Repeat scheme
   !                   2:  Delta (Difference)
   !                   3:  Repeat combined with Delta
   !                   4:  Significant Digits
   !                   5:  Repeat combined with Sig. Digits

   !        DBASE, LDBASE, LDHIGH, and NPRE are used only with
   !        the Delta shceme (2 or 3).
   !        The number of significant digits is hardwired to 3.

   !        Repeat:  Optimum for storing data that is often the
   !                 same value (e.g., precip; not flows)
   !        Delta:   Optimum for storing data that has a small
   !                 range (e.g., precip or reservoir elevations -
   !                 834.000 to 867.000)
   !        Significant Digits:  For data like flow values.

   !        Delta Variables:
   !         DBASE, LDBASE:  Allows a minimum base value to be set,
   !           for example, if real-time reservoir information is being
   !           entered where the absolute minimum is 834.000, set
   !         DBASE = 834.000, and LDBASE = .TRUE., otherwise the
   !           software would select a base which would be the minimum
   !           in the data set.  Additional data may be less than this
   !           minimum, and the entire data set would need to be
   !           recompressed.  For precip-inc, set DBASE = 0.0.
   !         LDHIGH:  If true, forces 2 bytes to be used, otherwise
   !           the software would select the lowest (may be 1 byte) of
   !           space needed.  If low precip values were being entered,
   !           (1 byte) then some high values came in (requiring 2 bytes)
   !           the set would need to be recompressed.
   !         NPRE:  The exponent of the precision.  Range 6 to -5.
   !           For precip to the hundredth, this would be -2.
   !           For reservoir elevations to the nearest .001, it is -3.

   !     Written by Bill Charley, HEC, August, 1989.

   !     INTEGER*6 IFLTAB(*), NADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 10) WRITE(MUnit, 99001) Jcomp, Ifltab(KCompn)
   99001 FORMAT(t5, "----DSS--- Entering ZSETCI;  JCOMP:", i4, ",   Block Length:", i4)
   iosize = Ifltab(KCompn)
   Istat = 0

   !     Lock the file
   CALL zmultu(Ifltab, .TRUE.)

   IF (Jcomp > 5) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99002) Jcomp
      99002 FORMAT(/, " *** ERROR:  ZSETCI;  Illegal compression scheme ***", /, " Setting:", i6, &
            &";  Min Allowed: 0,  Max: 5")
      Istat = 1
   ELSE
      IF ((Jcomp == 2) .OR. (Jcomp == 3)) THEN
         IF ((Npre < -6) .OR. (Npre > 6)) THEN

            IF (MLevel >= 1) WRITE(MUnit, 99003) Npre
            99003 FORMAT(/, " *** ERROR:  ZSETCI;  Illegal Precision Value ***", /, " Value:", i6, &
                  &";  Min Allowed: -6,  Max: 6")
            Istat = 2
            GOTO 100
         END IF
      END IF

      !     Has the compression information been read yet?
      IF (Ifltab(KCompn) > 0) THEN
         jsize = Ifltab(KCompn)
         CALL zgtrec(Ifltab, ilbuff(1), jsize, Ifltab(KCompi), .FALSE.)
         !     Compute the actual length of the compression information
         jnext = 1
         Loop_1_1: DO
            next = jnext
            jnext = ilbuff(jnext)
            IF ((jnext <= 0) .OR. (jnext > Ifltab(KCompn))) THEN
               IF (next < 1000) Ifltab(KCompn) = next - 1
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      ELSE
         DO i = 1, NComp
            ilbuff(i) = 0
         END DO
      END IF

      !     Count the length of the info to store, and that at least one
      !     part is set
      jlen = 0
      nparts = 0

      DO i = 1, 6
         IF (Lpart(i)) THEN
            CALL chrlnb(Cpart(i), npart(i))
            jlen = jlen + npart(i) + 2
            nparts = nparts + 1
         END IF
      END DO

      !     Is at least one part set?
      IF (nparts <= 0) THEN
         Istat = -1
         GOTO 100
      END IF

      !     See if this call is to remove or modify one that
      !     has already been set
      n = -99
      CALL zgetci(Ifltab, Cpart, j, b, l, l, n)

      IF ((Jcomp <= 0) .AND. (j == 0)) THEN

         IF (MLevel >= 4) WRITE(MUnit, 99004)
         99004 FORMAT(/, " *** WARNING:  ZSETCI;  Pathname part secifiers", " not found ***")
         Istat = -1
      ELSE

         !     If a compression value is postivie, then this set was found
         !     Delete this set, then if ICOMP is GT 0, added it to the end
         IF (j > 0) THEN
            !     IBPOS is the location of the start of this set
            ibpos = n
            !     JNEXT is the position of the next set of info
            jnext = ilbuff(ibpos)
            idiff = jnext - ibpos

            !     Loop through the rest of the information, copying it over
            !     the old info.
            !     LOOP
            !     EXIT LOOP IF (JNEXT.GT.IFLTAB(KCOMPN))
            !     Are we at the end of the compression info?
            Loop_1_2: DO WHILE (jnext <= Ifltab(KCompn))
               jpos = ilbuff(jnext)
               !     EXIT LOOP IF (ILBUFF(JNEXT).EQ.0)
               IF (ilbuff(jnext) == 0) EXIT Loop_1_2
               !     IL is the length of this block (to copy)
               il = jpos - jnext - 1
               !     Copy the block
               DO i = 1, il
                  ilbuff(ibpos + i) = ilbuff(jnext + i)
               END DO
               !     Compute pointers for next block
               ilbuff(ibpos) = ibpos + il + 1
               ibpos = ibpos + il + 1
               !     ENDLOOP
               jnext = jpos
            END DO Loop_1_2

            !     Compute new length for compression info
            DO i = ibpos, Ifltab(KCompn)
               ilbuff(i) = 0
            END DO
            Ifltab(KCompn) = Ifltab(KCompn) - idiff
         END IF

         !     Was this a call just to remove the compression information?
         IF (Jcomp > 0) THEN

            !     Compute the length of this set
            jlen = jlen + 5
            jlen = ((jlen - 1) / NCpw) + 1
            nlen = Ifltab(KCompn) + 2 + jlen

            !     Find new starting position in IFLTAB
            jnext = ilbuff(1)
            IF (jnext == 0) jnext = 1
            Loop_1_3: DO
               !     LOOP
               next = jnext
               IF (jnext > Ifltab(KCompn)) EXIT Loop_1_3
               IF (ilbuff(next) == 0) EXIT Loop_1_3
               !     ENDLOOP
               jnext = ilbuff(next)
            END DO Loop_1_3

            !     Now store related information
            ilbuff(next) = nlen + 1
            ilbuff(nlen + 1) = 0
            Ifltab(KCompn) = ilbuff(next) - 1
            CALL chgtyp(Dbase, ilbuff(next + 1))
            CALL puthol(ilbuff(next + 2), 1, Jcomp)
            ibase = 0
            IF (Ldbase) ibase = 1
            CALL puthol(ilbuff(next + 2), 2, ibase)
            IF (Ldhigh) THEN
               nbytes = 2
            ELSE
               nbytes = 0
            END IF
            CALL puthol(ilbuff(next + 2), 3, nbytes)
            !     (NPRE is offset by 50 so that negative
            !     numbers can be stored in one byte)
            CALL puthol(ilbuff(next + 2), 4, Npre + 50)
            CALL puthol(ilbuff(next + 2), 5, nparts)

            ipos = 6

            !     Store the pathname parts
            DO i = 1, 6
               IF (Lpart(i)) THEN
                  CALL puthol(ilbuff(next + 2), ipos, i)
                  ipos = ipos + 1
                  CALL puthol(ilbuff(next + 2), ipos, npart(i))
                  ipos = ipos + 1
                  IF (npart(i) > 0) CALL chrhol(Cpart(i), 1, npart(i), ilbuff(next + 2), ipos)
                  ipos = ipos + npart(i)
               END IF
            END DO
         END IF

         !     Now store this information in the file
         IF (Ifltab(KCompn) > 0) THEN
            i = ((Ifltab(KCompn) - 1) / NComp) + 1
            jsize = i * NComp
            IF (jsize == Ifltab(KCompn)) jsize = (i + 1) * NComp
            Ifltab(KCompn) = jsize
            IF (jsize > iosize) THEN
               Ifltab(KCompi) = Ifltab(KFsize)
               Ifltab(KBsadd) = Ifltab(KFsize)
               CALL zptrec(Ifltab, ilbuff(1), jsize, Ifltab(KCompi), .FALSE.)
               Ifltab(KFsize) = Ifltab(KFsize) + Ifltab(KCompn)
               Ifltab(KDead) = Ifltab(KDead) + iosize
            ELSE
               CALL zptrec(Ifltab, ilbuff(1), jsize, Ifltab(KCompi), .FALSE.)
            END IF
         ELSE
            Ifltab(KCompi) = 0
            Ifltab(KCompn) = 0
         END IF

         nadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)
      END IF
   END IF

   !     Dump the buffers to disk, and unlock the file
   100 CALL zmultu(Ifltab, .FALSE.)
   !     Force the compression info to be re-read
   Ifltab(KComp) = 0

   IF (MLevel >= 10) WRITE(MUnit, 99005) Istat, Ifltab(KCompn)
   99005 FORMAT(t5, "----DSS--- Exiting ZSETCI;  Status:", i4, ",   New length:", i4)

   RETURN

END SUBROUTINE zsetci
