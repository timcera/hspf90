MODULE hec_pline_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   INTEGER, PARAMETER :: ncmd = 36

   CHARACTER(8) :: clist(ncmd)
   CHARACTER(4) :: carrow

   INTEGER :: ilncm(ncmd), nlist, ileng, kkey

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA CList/"RUN", "LEARN", "ECHO", "menu", "KEYBOARD", "hardcopy", "FUNCTION", "JCL", "COED", &
         "LOG", "TEACH", "?", "CHAIN", "STATUS", "PAGE", "WAIT", "PAUSE", "/", "*", "MACRO", &
         "EDIT", "SCREEN", "KBLINE", "PRINT", "DISPLAY", "LIST", "FIND", "IJOB", "INPUT", "XX", &
         "SET", "GET", "IF", "ELSEIF", "ELSEDO", "ENDIF"/

   DATA ILncm/3, 5, 4, 4, 8, 8, 8, 3, 4, 3, 5, 1, 5, 6, 4, 4, 5, 1, 1, 5, 4, 6, 6, 5, 7, 4, 4, 4, &
         5, 2, 3, 3, 2, 6, 6, 5/

   DATA NList/NCMD/

   DATA ILeng/8/

   DATA CArrow/"<==="/

   DATA KKey/50/

   PUBLIC :: &
         clist, carrow, nlist, kkey
END MODULE hec_pline_state
