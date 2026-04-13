      SUBROUTINE ERRORE(U,G,W,NP,ERR)
C  **************************************************************
C              SUBROUTINE ERRORE
C
C  BUT: CALCUL DE L ERREUR DANS LA NORME DU MAXIMUM
C  ---  (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DIMENSION U(*),G(*),W(*)
      ERR=0.
      DO 1 I=1,NP
      AA=ABS(U(I)+G(I)-W(I))
      IF(ERR.LE.AA) ERR=AA
    1 CONTINUE
      END
