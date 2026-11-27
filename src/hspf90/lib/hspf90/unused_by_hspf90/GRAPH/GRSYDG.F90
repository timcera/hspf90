!

SUBROUTINE angtxa(Xpos, Ypos, Len, Str, Hv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Xpos
   REAL, INTENT(IN) :: Ypos
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   INTEGER, INTENT(IN) :: Hv
   !
   ! Local variable declarations
   !
   INTEGER :: errind, llen, n, ol, wsid
   INTEGER, EXTERNAL :: lenstr
   REAL :: lxpos, lypos
   CHARACTER(120) :: onestr
   EXTERNAL carvar, gqacwk, gqtxx, gtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Routine to write out text strings for graphics
   !     for DG AVIION systems USING PRIOR GKS.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPOS   - x-coordinate of position to start writing string
   !     YPOS   - y-coordinate of position to start writing string
   !     LEN    - length of character*1 array
   !     STR    - character*1 array for graphics output
   !     HV     - 1-horizontal lettering,   2- vertical lettering

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +
   !     (none)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     For DG AVIION systems USING PRIOR GKS

   !     get workstation id
   n = 1
   CALL gqacwk(n, errind, ol, wsid)

   !     initialize local positions
   lxpos = Xpos
   lypos = Ypos
   !     get length of character string
   llen = lenstr(Len, Str)
   !     write out entire string at one time for easier editing in a
   !     word processor
   onestr = " "
   CALL carvar(Len, Str, Len, onestr)
   CALL gtx(Xpos, Ypos, onestr)
   !     write out text one character at a time
   !     DO 8 I= 1,LLEN
   !       CALL GTX (LXPOS,LYPOS,STR(I))
   !       get next characters coordinates
   !       CALL GQTXX (WSID,LXPOS,LYPOS,STR(I),
   !    O              ERRIND,NXPOS,NYPOS,TXEXPX,TXEXPY)
   !       LXPOS = NXPOS
   !       LYPOS = NYPOS
   !8    CONTINUE

END SUBROUTINE angtxa


FUNCTION anglen(Len, Cbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: Len
   REAL :: anglen
   CHARACTER(1), DIMENSION(Len) :: Cbuf
   !
   ! Local variable declarations
   !
   INTEGER :: devcod, errind, i, n, ol, wsid
   REAL :: lxp, lyp, nxpos, nypos, sizel
   REAL, DIMENSION(4) :: txexpx, txexpy
   EXTERNAL ggdvcd, gglsiz, gqacwk, gqtxx, psftsz
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine computes the length of a character string in world
   !     corrdinates using GKS routines. For CGM as a device special C
   !     routines developed by Fulton are used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of character string
   !     CBUF   - character string to be plotted

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get workstation id
   n = 1
   CALL gqacwk(n, errind, ol, wsid)

   lyp = 0.0
   lxp = 0.0
   anglen = 0.0
   !     WRITE(FE,*) ' Before and after concatenation points, x then y.'

   CALL ggdvcd(devcod)
   IF (devcod >= 24 .AND. devcod <= 26) THEN
      !       CGM meta file so use spacing from Fultons routine
      !       for Helvetica
      CALL gglsiz(sizel)
      CALL psftsz(sizel, Len, Cbuf, anglen)
   ELSE
      !       for all other devices when GKS knows the spacing
      DO i = 1, Len
         CALL gqtxx(wsid, lxp, lyp, Cbuf(i), errind, nxpos, nypos, txexpx, txexpy)
         !         WRITE(FE,*) LXP,NXPOS,LYP,NYPOS

         IF (nxpos - lxp > nypos - lyp) THEN
            !           horizontal text
            anglen = nxpos - lxp + anglen
            lxp = nxpos
         ELSE
            !           vertical text
            anglen = nypos - lyp + anglen
            lyp = nypos
         END IF
      END DO
   END IF

END FUNCTION anglen


SUBROUTINE prmeta(Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine does special processing when a DISSPLA meta file
   !     is to be the graphics output on the PRIME computer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - error code from opening workstation (0-all ok)

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE prmeta


SUBROUTINE pcgrgt(Gpage, Gmode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Gpage
   INTEGER, INTENT(OUT) :: Gmode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     dummy routine to emulate getting
   !     the graphics mode on the PC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GPAGE - graphics page
   !     GMODE - graphics mode

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE pcgrgt


SUBROUTINE pcgrst(Gpage, Gmode)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gpage
   INTEGER, INTENT(IN) :: Gmode
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     dummy routine to emulate setting
   !     the graphics mode on the PC

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GPAGE - graphics page
   !     GMODE - graphics mode

   !     + + + END SPECIFICATIONS + + +

END SUBROUTINE pcgrst


SUBROUTINE gsfasx(Pattrn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Pattrn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set pattern after checking for conversion in value assoc with name

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PATTRN - pattern id number

   !     + + + END SPECIFICATIONS + + +

   !     to be replaced summer '94,
   !     temp hard code conversions of fill patterns
   IF (Pattrn == 3) THEN
      Pattrn = -1
   ELSE IF (Pattrn == 4) THEN
      Pattrn = -2
   ELSE IF (Pattrn == 5) THEN
      Pattrn = -3
   ELSE IF (Pattrn == 6) THEN
      Pattrn = -4
   ELSE IF (Pattrn == 7) THEN
      Pattrn = -5
   ELSE IF (Pattrn == 8) THEN
      Pattrn = -6
   END IF

END SUBROUTINE gsfasx


SUBROUTINE psftsz(Height, Nchar, Str, Length)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nchar
   REAL, INTENT(IN) :: Height
   CHARACTER(1), INTENT(IN), DIMENSION(Nchar) :: Str
   REAL, INTENT(OUT) :: Length
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   REAL, DIMENSION(95), SAVE :: ratio
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +

   !     Postscript font size tables.  Obtained by querying string
   !     sizes in Gostscript.  These tables give approximate widths
   !     of postscript characters, as percentage of character height.
   !     Routine computes total length for character string based on
   !     number and type of characters, and character height.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     HEIGHT - character height
   !     NCHAR  - number of characters in the string
   !     STR    - character string to be placed in graphic output
   !     LENGTH - length of character string in same units as height

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !     static unsigned char Courier[] = {
   !      62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62};
   !     static unsigned char CourierBold[] = {
   !      60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60};
   !     static unsigned char CourierOblique[] = {
   !      62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62
   !     ,62,62,62,62,62,62,62,62,62,62,62,62,62,62,62};
   !     static unsigned char CourierBoldOblique[] = {
   !      60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60
   !     ,60,60,60,60,60,60,60,60,60,60,60,60,60,60,60};
   !     static unsigned char TimesRoman[] = {
   !      27,16,0,54,39,67,71,19,30,30,35,49,19,29,19,39,48,41,46,46
   !     ,48,48,46,46,45,46,19,19,0,49,0,38,52,71,54,60,65,54,52,62
   !     ,67,28,38,67,57,76,60,62,49,62,59,46,59,67,71,92,65,65,57,22
   !     ,41,22,0,0,19,41,46,38,48,38,39,43,52,27,27,54,30,78,52,41
   !     ,48,48,38,33,33,52,54,82,48,54,39,30,0,30,0};
   !     static unsigned char TimesBold[] = {
   !      30,20,0,59,43,71,76,22,30,30,39,48,22,33,22,43,51,43,51,48
   !     ,49,49,48,48,46,48,22,22,0,52,0,41,57,71,57,62,70,59,57,67
   !     ,71,33,43,70,60,91,73,67,57,70,62,52,65,72,73,97,73,72,62,30
   !     ,43,30,0,0,24,51,52,43,54,43,46,48,59,33,30,59,33,84,59,48
   !     ,52,54,46,38,40,54,59,83,54,61,43,38,0,38,0};
   !     static unsigned char TimesItalic[] = {
   !      24,27,0,54,43,71,65,16,27,27,35,49,16,24,16,39,48,43,48,46
   !     ,48,48,48,48,48,48,22,22,0,49,0,33,52,72,63,60,71,67,70,65
   !     ,86,49,54,80,63,95,82,63,63,60,63,52,60,70,70,91,76,65,60,38
   !     ,40,39,0,0,16,46,43,41,52,39,60,49,52,24,39,49,27,71,52,41
   !     ,54,43,41,39,30,46,46,65,49,48,43,41,0,39,0};
   !     static unsigned char TimesBoldItalic[] = {
   !      22,34,49,44,44,75,70,29,29,29,44,51,22,29,22,24,44,44,44,44
   !     ,44,44,44,44,44,44,29,29,51,51,51,44,75,60,60,60,65,60,60,65
   !     ,70,34,44,60,54,80,65,65,54,65,60,50,54,65,60,80,60,54,54,29
   !     ,24,29,51,44,29,44,44,39,44,39,29,44,50,24,24,44,24,70,50,44
   !     ,44,44,34,34,24,50,39,60,44,39,34,31,19,31,51};
   !     static unsigned char Helvetica[] = {
   DATA ratio/24, 24, 31, 48, 48, 77, 58, 19, 29, 29, 34, 51, 24, 29, 24, 24, 48, 48, 48, 48, 48, &
         & 48, 48, 48, 48, 48, 24, 24, 51, 51, 51, 48, 88, 58, 58, 63, 63, 58, 53, 68, 63, 24, 43, &
         & 58, 48, 73, 63, 68, 58, 68, 63, 58, 53, 63, 58, 82, 58, 58, 53, 24, 24, 24, 41, 48, 19, &
         & 48, 48, 43, 48, 48, 24, 48, 48, 19, 19, 43, 19, 73, 48, 48, 48, 48, 29, 43, 24, 48, 43, &
         & 63, 43, 43, 43, 29, 22, 29, 51/
   !     static unsigned char HelveticaBold[] = {
   !      24,29,41,48,48,77,63,24,29,29,34,51,24,29,24,24,48,48,48,48
   !     ,48,48,48,48,48,48,29,29,51,51,51,53,85,63,63,63,63,58,53,68
   !     ,63,24,48,63,53,73,63,68,58,68,63,58,53,63,58,82,58,58,53,29
   !     ,24,29,51,48,24,48,53,48,53,48,29,53,53,24,24,48,24,77,53,53
   !     ,53,53,34,48,29,53,48,68,48,48,43,34,24,34,51};
   !     static unsigned char HelveticaOblique[] = {
   !      24,24,31,48,48,77,58,19,29,29,34,51,24,29,24,24,48,48,48,48
   !     ,48,48,48,48,48,48,24,24,51,51,51,48,88,58,58,63,63,58,53,68
   !     ,63,24,43,58,48,73,63,68,58,68,63,58,53,63,58,82,58,58,53,24
   !     ,24,24,41,48,19,48,48,43,48,48,24,48,48,19,19,43,19,73,48,48
   !     ,48,48,29,43,24,48,43,63,43,43,43,29,22,29,51};
   !     static unsigned char HelveticaBoldOblique[] = {
   !      24,29,41,48,48,77,63,24,29,29,34,51,24,29,24,24,48,48,48,48
   !     ,48,48,48,48,48,48,29,29,51,51,51,53,85,63,63,63,63,58,53,68
   !     ,63,24,48,63,53,73,63,68,58,68,63,58,53,63,58,82,58,58,53,29
   !     ,24,29,51,48,24,48,53,48,53,48,29,53,53,24,24,48,24,77,53,53
   !     ,53,53,34,48,29,53,48,68,48,48,43,34,24,34,51};
   !     static unsigned char Symbol[] = {
   !      24,32,69,48,53,81,76,42,32,32,48,53,24,53,24,27,48,48,48,48
   !     ,48,48,48,48,48,48,27,27,53,53,53,43,53,70,65,70,59,59,74,59
   !     ,70,32,61,70,67,87,70,70,75,72,54,57,59,67,42,75,63,77,59,32
   !     ,84,32,64,48,48,61,53,53,48,42,51,40,59,32,59,53,53,56,51,53
   !     ,53,51,53,59,42,56,69,67,48,67,48,47,19,47,53};

   !     static unsigned char *FontTables[] =
   !     Courier, CourierBold, CourierOblique, CourierBoldOblique,
   !     TimesRoman, TimesBold, TimesItalic, TimesBoldItalic, Helvetica,
   !     HelveticaBold, HelveticaOblique, HelveticaBoldOblique, Symbol

   !     static double
   !     postscriptStringLengthHack(char *s)
   !     {
   !     unsigned char *fontTable;
   !     Gchrht l = 0, h;
   !     fontTable = FontTables[-2800 - current_font];
   !     h = current_character_height * 1.5 / 100.0;
   !     while(*s)
   !     {
   !         if(*s >= ' ' && *s < 127)
   !    l += h * (fontTable[*s - ' '] + 2);
   !         else
   !    l += current_character_height;
   !         s++;
   !       }
   !     return l;
   !      }

   !     + + + END SPECIFICATIONS + + +

   Length = 0.0

   DO i = 1, Nchar
      j = ichar(Str(i)) - 32 + 1
      !         one of the standard characters
      !         not a standard character so add no length
      IF (j >= 1 .AND. j <= 95) Length = Length + Height * ratio(j) / 100.0
   END DO

END SUBROUTINE psftsz
