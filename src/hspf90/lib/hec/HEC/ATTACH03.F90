SUBROUTINE attach(Iunit, Ckywrd, Cdfalt, Contrl, Cname, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         ISTDIN => INPUT_UNIT, &
         ISTDOT => OUTPUT_UNIT
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   INTEGER :: i, ien, itype, jks, jln, jstat, jsub, k, ks, kstat, ksv, nbit, ncntrl, &
         & ndfalt, nkywrd, nlen, nline, nname

   EXTERNAL attcrk, attdcd, attmat, attopn, attsub, chrlnb
   !*** End of declarations
   !-----------------------------------------------------------------------

   !     GETS EXECUTION LINE PARAMETERS
   !     WHERE EXECUTION LINE IS LIKE:
   !     MYPROG INPUT=MYIN,OUTPUT=MYOUT

   !     CKYWRD IS THE 'KEY WORD' CHARACTER STRING
   !     CDFALT IS THE DEFAULT FILE (OR PARAMETER) NAME, CHARACTER
   !     CONTRL IS USED TO DEFINE FILE ATTRIBUTES.
   !     CNAME IS A VARIABLE CHARACTER STRING, RETURNED WITH
   !     THE PARAMETER ENTERED ON THE EXECUTION LINE, OR THE
   !     STRING CDFALT IF NO EXECUTION PARAMETER WITH KEY.

   !     ATTACH SHOULD BE CALLED AT THE BEGINNING OF YOUR PROGRAM
   !     END THE CALLS TO ATTACH WITH A CALL TO ATTEND.

   !     DEFAULT PARAMETERS ARE DISPLAYED BY USING A '?' AS THE
   !     EXECUTION PARAMETER, I.E.:
   !     MYPROG,?

   !-----------------------------------------------------------------------

   !-----------------------------------------------------------------------
   !  DEFINE MACHINE DEPENDENT STANDARD INPUT/OUTPUT UNIT

   !-----------------------------------------------------------------------

   INTEGER, INTENT(IN) :: Iunit
   INTEGER, INTENT(OUT) :: Istat
   CHARACTER(LEN=1) :: Ckywrd*(*), Cdfalt*(*), Contrl*(*), Cname*(*), Clin*(*)
   CHARACTER(LEN=30) :: ckyary, ckysub, cdfsub, csvwrd(100)*15
   DIMENSION ckyary(15), ckysub(15)
   CHARACTER(LEN=1) :: cstat
   CHARACTER(LEN=1) :: caccs
   CHARACTER(LEN=1) :: ctype
   CHARACTER(LEN=1) :: cform
   CHARACTER(LEN=1) :: cmode
   CHARACTER(LEN=1) :: cprmp
   CHARACTER(LEN=3) :: cnop
   CHARACTER(LEN=30) :: catver
   CHARACTER(LEN=132) :: cline

   LOGICAL :: lfirst, linac, ldfalt, lques

   SAVE lfirst, linac, lques, ckyary, ckysub, csvwrd, jks, ks, ksv

   DATA lfirst/.TRUE./, linac/.TRUE./, lques/.FALSE./
   DATA ckyary/15*"  "/
   DATA nline/0/, jstat/0/
   !-----------------------------------------------------------------------

   DATA catver/" ATTACH  VER 2.5 (20 DEC 1989)"/

   jks = 15
   nkywrd = len(Ckywrd)
   ndfalt = len(Cdfalt)
   ncntrl = len(Contrl)
   nname = len(Cname)
   ldfalt = .TRUE.

   CALL attsub(Cdfalt, cdfsub, ndfalt)

   Cname(1:nname) = " "

   IF (jstat == -3) Istat = -3
   ien = 1

   IF (lfirst) THEN
      lfirst = .FALSE.
      ksv = 0
      itype = 0

      !-----------------------------------------------------------------------
      !  HARRIS ROUTINE TO DETERMINE IF JOB IS INTERACTIVE OR BATCH

      !       CALL PTYPE (ITYPE)

      !  WHEN ITYPE = 0 THEN THE JOB IS INTERACTIVE, OTHERWISE IT'S
      !                       A BATCH JOB.
      IF (itype/=0) linac = .FALSE.
      !-----------------------------------------------------------------------

      Istat = -3

      !-----------------------------------------------------------------------
      !  ATTCRK GETS THE EXECUTE LINE AND CRACKS IT FOR FILE
      !  SUBSTITUTION.  COMMENT OUT THE CALL FOR A GENERIC VERSION
      !  OF ATTACH. (ALL FILES WILL BE PROMPTED).
      !-----------------------------------------------------------------------

      CALL attcrk(ckyary, ckysub, jks, ks, Istat)

      jstat = Istat

      !  WRITE OUT TITLE TO TERMINAL

      IF (Istat <= -10) THEN
         !-----------------------------------------------------------------------
         !  HARRIS ROUTINE TO TURNOFF TRACKING
         !         CALL TRKOFF
         !-----------------------------------------------------------------------
         lques = .TRUE.
         IF (nline > 0) WRITE(istdot, 99001) cline(1:nline)
         IF (Istat == -11) WRITE(istdot, 99001) catver
         WRITE(istdot, 99002)
         99002 FORMAT(t5, "UNIT", t15, "KEYWORD", t32, "*ABREV", t42, "**MAX", t50, "DEFAULT")
         !-----------------------------------------------------------------------
         !  HARRIS ROUTINE TO INITIATE TRACKING
         !       CALL TRKINT
         !-----------------------------------------------------------------------
      END IF

   ELSE
      loop107: DO i = 1, nkywrd
         DO k = 1, ksv
            jln = index(csvwrd(k), " ") - 1
            IF (index(csvwrd(k)(1:jln), Ckywrd(1:i)) == 1) CYCLE loop107
         END DO
         ien = i
         GOTO 100
      END DO loop107
      WRITE(istdot, 99003)
      99003 FORMAT(" ** WARNING TO PROGRAMMER **"/ &
            &" THIS VERSION OF ATTACH ALLOWS ABBREVIATION OF KEYWORDS. THERE"/ &
            &" COULD BE A COLLISION OF KEYWORDS AND ABBREVIATION OF KEYWORDS"/ &
            &" IN YOUR CALLS TO ATTACH.  EITHER CHANGE THE KEYWORD OR"/ &
            &" REARRANGE THE CALLS SO THAT THE SHORTER OF THE CONFLICTING"/ &
            &" KEYWORDS APPEAR EARLIER.")
   END IF

   100 ksv = ksv + 1
   csvwrd(ksv) = Ckywrd

   CALL attdcd(Contrl, cstat, nbit, caccs, nlen, ctype, cform, cmode, cprmp, cnop, istdot)

   IF (lques) THEN
      IF (cnop/="NOP") WRITE(cnop, "(I3)") Iunit
      WRITE(istdot, 99004) cnop, Ckywrd, Ckywrd(1:ien), nname, cdfsub
      99004 FORMAT(t6, a, t15, a, t32, a, t42, i3, t50, a)
      GOTO 400
   END IF

   IF (Istat > -2) THEN

      !-----------------------------------------------------------------------
      !  LOOK FOR MATCHING KEYWORDS
      !-----------------------------------------------------------------------

      CALL attmat(ckyary, Ckywrd, ien, jks, ks, jsub)
      IF (jsub/=0) GOTO 200

      !-----------------------------------------------------------------------
      !  NO MATCH - MOVE DEFAULT INTO CNAME
      !-----------------------------------------------------------------------

      Istat = 0
   END IF

   IF (linac) THEN

      IF (cprmp == "Y" .OR. Istat == -3) THEN
         IF (cnop == "NOP") THEN
            WRITE(istdot, 99005) Ckywrd(1:nkywrd), cdfsub(1:ndfalt)
            99005 FORMAT(" ENTER THE CHARACTER STRING FOR ", a, " [", a, "] ")
         ELSE
            WRITE(istdot, 99006) Ckywrd(1:nkywrd), cdfsub(1:ndfalt)
            99006 FORMAT(" ENTER THE FILENAME FOR ", a, " [", a, "] ")
         END IF
         ks = ks + 1
         READ(istdin, "(A)") catver
         IF (catver/=" ") THEN
            jln = index(catver, " ") - 1
            IF (catver(1:jln)/=cdfsub(1:ndfalt)) THEN
               ckysub(ks) = catver
               jsub = ks
               GOTO 200
            END IF
         END IF
      END IF
   END IF

   Cname = cdfsub
   GOTO 300

   !-----------------------------------------------------------------------
   !  MOVE SUBSTITUTE INTO CNAME
   !-----------------------------------------------------------------------

   200 Cname = ckysub(jsub)
   ckyary(jsub) = " "
   Istat = -1
   ldfalt = .FALSE.

   300 IF (cnop/="NOP") CALL attopn(Iunit, Ckywrd, Cname, istdin, istdot, cstat, nbit, caccs, &
         & nlen, ctype, cform, cmode, linac, ldfalt, Istat)
   GOTO 400

   !-----------------------------------------------------------------------
   !-- ENTRY POINT ATTEND -------------------------------------------------
   !-----------------------------------------------------------------------

   ENTRY attend
   ksv = 0

   IF (lques) THEN
      WRITE(istdot, 99007)
      99007 FORMAT(/t5, "* ABREV - SHORTEST ABBREVIATION ALLOWED FOR KEYWORD"/t5, &
            &"** MAX - MAXIMUM # OF CHARACTERS FOR FILENAME (OR STRING)")
      STOP
   END IF

   DO k = 1, ks
      IF (ckyary(k) == " ") CYCLE
      lques = .TRUE.
      WRITE(istdot, 99008) ckyary(k)
      99008 FORMAT(" UNRECOGNIZED KEYWORD - ", a)
   END DO

   IF (lques) STOP

   RETURN

   !-----------------------------------------------------------------------
   !-- ENTRY POINT ATTSET -------------------------------------------------
   !-----------------------------------------------------------------------

   ENTRY attset(Clin)

   cline = Clin
   CALL chrlnb(cline, nline)
   RETURN

   400 kstat = 0
   IF (lfirst) kstat = Istat
   lfirst = .FALSE.
   IF ((kstat <= -2) .AND. (Istat == 0)) Istat = kstat
   99001 FORMAT(1X, a)
END SUBROUTINE attach
