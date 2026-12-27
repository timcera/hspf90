SUBROUTINE pldmac(Cname, Istat)
   USE hec_pnums_state, ONLY: idsp
   USE hec_pfiles_state, ONLY: imac
   USE hec_plflag_state, ONLY: lmacro
   USE hec_pint_state, ONLY: nf, &
         ibf, &
         ilf, &
         idt, &
         ipt, &
         imacp, &
         itbl, &
         imxmcp
   USE hec_pchar_state, ONLY: imxmcp, &
         clbufm, &
         cline
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MACLMT = 1, SUBLMT = 20
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(INOUT) :: Cname
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, i_len, j, macend, macstr, sublen, subpar
   LOGICAL :: lopen, macnot
   LOGICAL, SAVE :: macfir
   INTEGER, EXTERNAL :: nindx
   CHARACTER(132) :: runtxt, subtxt
   INTEGER, DIMENSION(SUBLMT) :: sub_bf, sub_lf
   EXTERNAL chrlnb, findlm, pmcsub, waits
   !
   ! End of declarations
   !

   !        SUBROUTINE PLDMAC LOADS A SPECIFIED MACRO INTO THE
   !        BUFFER.  IF THE MACRO IS NOT FOUND, OR IF THE BUFFER
   !        IS OVER-FILLED, THE SUBROUTINE WILL NOTIFY THE USER
   !        AND SIMPLY 'RETURN'.

   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PINT
   !ADD C.PCHAR

   !     basic concept
   !       rather than sequentially search the macro file every time a
   !       macro is used, an index is created instead containing the macro
   !       name and file address.  If the macro isn't found in the index
   !       either the macro was misspelt or if the index was full in the
   !       remaining portion of the macro file.  If a macro invocation has
   !       more than 2 fields (ie) !R PLOTIT 1, then parameter substitution
   !       is carried out.

   !     variable table - Macro Indexing
   !       MACADD - macro starting byte or line address
   !       MACCNT - number of macros found placed in the index
   !       MACEND - end of the macro name
   !       MACFIR - <f> index already has been constructed
   !       MACLIN - HARRIS line counter
   !       MACLMT - macro index size
   !       MACNOT - macro search flag <t> not yet found <f> found
   !       MACPTR - macro index pointer
   !       MACSTR - start of the macro name
   !       MACTBL - macro name table

   !     variable table - Macro Substitution
   !       RUNTXT - macro execution line (ie) !R MACRO1 ABC 1 5
   !       SUB_BF - FINDLM pointer
   !       SUB_LF -        length pointer
   !       SUBLEN - length of macro definition string
   !       SUBLMT - maximum number of parameters allowed for a macro
   !       SUBPAR - number of macro parameters
   !       SUBTXT - string containing the macro parameter list

   !     common block - macro index doesn't include learned macros
   !       NEWIND - <t> rebuild the index

   !     PARAMETER (MACLMT = 1000, SUBLMT = 20)

   DATA macfir/.TRUE./

   !     * save the contents of CLINE
   runtxt = CLine

   !     * create the macro index
   !     IF (MACFIR) THEN

   !     Check that the macro file has been connected
   INQUIRE(UNIT = IMac, OPENED=lopen)
   IF (.NOT.lopen) THEN
      WRITE(IDsp, 99001)
      99001 FORMAT(/, " *** Error:  PREAD Macro File Not Connected ***", /)
      LMacro = .FALSE.
      RETURN
   END IF

   !       MACFIR = .FALSE.

   !       * done to avoid initailizing a common variable with DATA
   !       NEWIND = .TRUE.
   !     ENDIF

   !     * build a new index when initially called and after learning
   !     IF (NEWIND) THEN
   !       NEWIND = .FALSE.

   !       REWIND (IMAC)
   !       MACCNT = 0
   !       MACLIN = 0

   !2000   READ (IMAC,'(A)',END=2100) CLINE
   !       MACLIN = MACLIN + 1

   !       * if line is a macro definition, then add to index
   !       IF (CLINE(1:5) .EQ. 'MACRO') THEN
   !         MACSTR = NINDX(CLINE(6:),' ') + 5
   !         MACEND = INDEX(CLINE(MACSTR:),' ') + MACSTR - 2
   !         MACCNT = MACCNT + 1

   !         MACTBL(MACCNT) = CLINE(MACSTR:MACEND)
   !         MACADD(MACCNT) = MACLIN

   !AC       WRITE (23,'(1X,I5,A,A,A)') MACADD(MACCNT),'  <',
   !AC  +      CLINE(MACSTR:MACEND),'>'
   !       ENDIF

   !       IF (MACCNT .LT. MACLMT) GOTO 2000

   !2100   CONTINUE
   !     ENDIF

   !     * check the macro index for the macro
   macnot = .TRUE.
   !     MACPTR = 0

   !2200 MACPTR = MACPTR + 1
   !     IF (MACTBL(MACPTR) .EQ. CNAME) MACNOT = .FALSE.
   !     IF ((MACPTR .LT. MACCNT) .AND. MACNOT) GOTO 2200

   !     IF (.NOT. MACNOT) THEN
   !       * macro found in the index
   !AC     WRITE (6,*) 'macro found in the index'
   !       MACLIN = MACADD(MACPTR)
   !     ELSE
   !       * macro not found, if the index isn't full
   !       IF (MACCNT .LT. MACLMT) GOTO 900

   !       * search the remaining portion of the file
   !       MACLIN = MACADD(MACCNT) - 1
   !       CALL GIOPLW (IMAC, '23, DUMMY, MACLIN, STATUS)
   REWIND(IMac)
   Loop_1_1: DO

      READ(IMac, "(A)", END=200) CLine
      !       MACLIN = MACLIN + 1

      !       * if line is a macro definition, then compare with CNAME
      IF (CLine(1:5) == "MACRO") THEN
         macstr = nindx(CLine(6:), " ") + 5
         macend = index(CLine(macstr:), " ") + macstr - 2

         IF (CLine(macstr:macend) == Cname) macnot = .FALSE.
      END IF
      IF (.NOT.(macnot)) THEN

         !       * position to the macro definition
         !AC     WRITE (6,*) 'macro found in the file'
         !     ENDIF

         !     * file positioned to the start of the macro
         !     MACLIN = MACLIN - 1
         !     CALL GIOPLW (IMAC, '23, DUMMY, MACLIN, STATUS)

         !     * determine if the macro has parameters
         !     READ (IMAC,'(A)') SUBTXT
         subtxt = CLine

         !AC   WRITE (23,*) SUBTXT(1:20)
         CALL chrlnb(subtxt, sublen)
         CALL findlm(subtxt, 1, sublen, subpar, sub_bf, sub_lf, IDt, IPt, ITbl)

         Loop_2_2: DO j = 1, IMacp + 1
            READ(IMac, "(A)", END=100) CLine
            !AC     WRITE (23,*) CLINE(1:10),J
            IF (CLine(1:8) == "ENDMACRO") EXIT Loop_1_1
            IF (j == IMacp + 1) EXIT Loop_2_2

            !       * substitute any macro parameters
            !AC       WRITE (23,*) CLINE
            IF (subpar > 2) CALL pmcsub(CLine, subtxt, subpar, sub_bf, sub_lf, runtxt, NF, IBf, &
                  ILf)

            CLbufm(j) = CLine
         END DO Loop_2_2

         WRITE(IDsp, "(1X,A,I5)") "Macro buffer overflow - max lines ", IMXMCP
         IMacp = IMXMCP
         LMacro = .FALSE.
         RETURN
      END IF
   END DO Loop_1_1

   !     * hit the end of the macro, move it down
   100 IF (j == (IMacp + 1)) THEN
      IMacp = 0
   ELSE
      DO i = (j - 1), 1, -1
         CLbufm(IMacp) = CLbufm(i)
         IMacp = IMacp - 1
      END DO
   END IF

   RETURN

   !     * failed to find the macro

   200 CALL chrlnb(Cname, i_len)
   WRITE(IDsp, "(1X,A,A,A)") " Macro <", Cname(1:i_len), "> does not exist"

   CALL waits(2.0)

END SUBROUTINE pldmac
