MODULE hspf_screen_color_state
   IMPLICIT NONE
   PRIVATE
   INTEGER :: frm, frt, frl, fre, frc, frp, frd, frn, frs, bko, bke, bkd, bks, fore, back
   INTEGER :: colarr(15)
   EQUIVALENCE(colarr, frm)
   PUBLIC :: &
         fre, frd, frs, bke, bks, fore, back, colarr
END MODULE hspf_screen_color_state
