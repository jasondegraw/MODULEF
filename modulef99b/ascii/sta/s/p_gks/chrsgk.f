      SUBROUTINE CHRSGK(ICHAR)
C++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C DEFINITION DES CARACTERES HARD POUR GKS-SORTIE 4014
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    G. LE MEUR  , LAL 1987
C******************************************************************
        IFONT=-100-ICHAR
        CALL GSTXFP(IFONT,0)
        CALL GSCHSP(0.)
      END
