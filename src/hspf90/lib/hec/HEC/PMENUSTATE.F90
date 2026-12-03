MODULE hec_pmenu_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   !     PARAMETER (KMENU=300)

   !     COMMON/PMENU/XMIN,XMAX,YMIN,YMAX,ICOLOR,NMENU,
   !    & XMENU(6,KMENU),X1,Y1,XSF,YSF,THETA
   !      REAL XMENU
   LOGICAL :: ldpmen, lrgmen

   !     COMMON/PCMENU/CMENU,CLNAME
   !     CHARACTER*30 CMENU(KMENU)
   !     CHARACTER*8 CLNAME

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   PUBLIC :: &
         ldpmen, lrgmen
END MODULE hec_pmenu_state
