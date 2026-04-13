      SUBROUTINE FSAP1C (BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      FSAP1C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FSAP1C CALCULE LES SECONDS MEMBRES ELEMENTAIRES DU PROBLEME
C     II EN C.
C     PARAMETRES
C     -----------
C        BE: TABLEAU BIDIMENSIONNEL DE 1 LIGNE ET 3 COLONNES CONTENANT
C            A LA SORTIE LE SECOND MEMBRE ELEMENTAIRE CALCULE.
C
C **********************************************************************
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION BE(1,*)
C     LE SECOND MEMBRE EST NUL:
      DO 1 I=1,3
    1 BE(1,I)=0.0
C     FIN DE FSAP1C
      END
