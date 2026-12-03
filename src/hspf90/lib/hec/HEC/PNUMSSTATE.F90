MODULE hec_pnums_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-

   INTEGER :: ikb, ikba, iin, idsp, idspa, ipu, ilp, idig, iplot

   ! -=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
   DATA IKb, IKba/5, 5/

   DATA IIn, IDsp, IDspa/5, 6, 6/

   DATA IPu/7/

   DATA ILp/6/

   DATA IDig/3/

   DATA IPlot/22/

   PUBLIC :: &
         ikb, iin, idsp, idig
END MODULE hec_pnums_state
