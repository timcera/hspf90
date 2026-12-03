MODULE hec_word_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER :: IWord(10), NCmw, NCpw, IWds(8)
   EQUIVALENCE(IWord(1), NCmw), (IWord(2), NCpw), (IWord(3), IWds(1))
   DATA IWord /4, 4, 8, 0, 0, 32, 4, 1, 1, 2/
   PUBLIC :: &
         iword, ncmw, ncpw
END MODULE hec_word_state
