      SUBROUTINE ORDRED(TABL,MUTA,NC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. ORDRED
C                       ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ORDONNER LES NC VALEURS DU TABLEAU TABL SUIVANT LES MODULES
C ----- CROISSANTS . LE TABLEAU MUTA CONTIENT LA PERMUTATION EFFECTUEE
C       VERSION DOUBLE PRECISION
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : BENAZETH.GOURDIN-SERVENIERE LAN189 PARIS DECEMBRE 1976
C               A.PERRONNET                 LAN189 PARIS JANVIER  1979
C ......................................................................
      DOUBLE PRECISION TABL,S,T,DABS
      DIMENSION TABL(NC),MUTA(NC)
C
C     INITIALISATION DE LA PERMUTATION
C
          DO  4  I=1,NC
          MUTA(I)=I
    4     CONTINUE
      NCC=NC-1
          DO 1 I=1,NCC
C
C         RECHERCHE DU PLUS PETIT MODULE
C
          S=DABS(TABL(I))
          IJ=I
          II=I+1
                  DO 2 J=II,NC
                  T=DABS(TABL(J))
                  IF(T.GE.S)GOTO2
                  S=T
                  IJ=J
    2             CONTINUE
C
C         PERMUTATION DES VALEURS I ET IJ . MISE A JOUR DE LA PERMUTATIO
C
          IF(IJ.EQ.I) GOTO 1
          S=TABL(IJ)
          TABL(IJ)=TABL(I)
          TABL(I)=S
          J=MUTA(IJ)
          MUTA(IJ)=MUTA(I)
          MUTA(I)=J
    1     CONTINUE
      END
