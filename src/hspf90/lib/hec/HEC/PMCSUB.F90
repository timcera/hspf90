SUBROUTINE pmcsub(Mastxt, Partxt, Parcnt, Parstr, Parlen, Subtxt, Subcnt, Substr, Sublen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Mastxt
   CHARACTER(*), INTENT(IN) :: Partxt
   INTEGER, INTENT(IN) :: Parcnt
   INTEGER, INTENT(IN), DIMENSION(*) :: Parstr
   INTEGER, INTENT(IN), DIMENSION(*) :: Parlen
   CHARACTER(*), INTENT(IN) :: Subtxt
   INTEGER, INTENT(IN) :: Subcnt
   INTEGER, INTENT(IN), DIMENSION(*) :: Substr
   INTEGER, INTENT(OUT), DIMENSION(*) :: Sublen
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: c_esc
   CHARACTER(132) :: dumtxt, newtxt
   INTEGER :: found, loop, pl, subptr
   CHARACTER(80) :: tmppar, tmpsub
   !
   ! End of declarations
   !

   !       variable table
   !          C_ESC - <ESC> used to mark parameters
   !         DUMTXT - dummy string, needed for concattination
   !          FOUND - position that the paramter was found in
   !         MASTXT - line from the macro, substitute parameters (ie)
   !                  PL P1 P2 ---> PL 1 2
   !         NEWTXT - copy of MASTXT, passed back
   !         PARCNT - PARTXT FINDLM number of fields
   !         PARLEN -               field length
   !         PARSTR -               start pointers
   !         PARTXT - the macro definition line (ie) MACRO PLOTIT P1 P2
   !             PL - parameter loop
   !         SUBCNT - number of fields in SUBTXT
   !         SUBLEN - SUBTXT FINDLM field length
   !         SUBNUL - substitution parameter is empty
   !         SUBSTR - SUBTXT FINDLM start pointers
   !         SUBTXT - the string calling the macro (ie) !R PLOTIT 1 2
   !         TMPPAR - the parameter to locate
   !         TMPSUB - what to exchange the parameter for

   !       * copy the original text string
   newtxt = Mastxt
   c_esc = char(27)

   !       * add any null fields to the substitution pointers
   DO loop = Subcnt + 1, Parcnt
      Sublen(loop) = 0
   END DO

   !       * identify all parameters, replace with a unique token
   DO pl = 3, Parcnt
      tmppar = Partxt(Parstr(pl):Parstr(pl) + Parlen(pl) - 1)
      Loop_2_1: DO

         !         * search for parameters
         found = index(Mastxt, tmppar(1:Parlen(pl)))

         !         * replace the parameter with a token
         IF (found > 0) THEN
            dumtxt = Mastxt(found:) // " "
            Mastxt(found:) = c_esc // char(pl + 94) // dumtxt(Parlen(pl) + 1:)
         END IF

         IF (found <= 0) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

   !       * search for the tokens, and substitute from command line
   DO pl = 3, Parcnt
      IF (Sublen(pl) > 0) tmpsub = Subtxt(Substr(pl):Substr(pl) + Sublen(pl) - 1)
      Loop_2_2: DO

         !         * search for the parameter token
         found = index(Mastxt, c_esc // char(pl + 94))
         dumtxt = Mastxt // " "

         !         * replace the token
         IF (found > 0) THEN
            IF (Sublen(pl) > 0) THEN
               subptr = found + Sublen(pl) - 1
               Mastxt(found:subptr) = tmpsub
               Mastxt(subptr + 1:) = dumtxt(found + 2:)
            ELSE
               !             * handle null parameters - remove token
               Mastxt(found:) = dumtxt(found + 2:)
            END IF
         END IF

         IF (found <= 0) EXIT Loop_2_2
      END DO Loop_2_2
   END DO

END SUBROUTINE pmcsub
