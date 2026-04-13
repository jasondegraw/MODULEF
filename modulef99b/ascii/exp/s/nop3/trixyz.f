      SUBROUTINE TRIXYZ(XYZE,XYZS,IND,NJC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. TRIXYZ
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRI DU TABLEAU XYZ PAR BLOCS D'APRES LE TABLEAU D'INDICATEURS
C ----- IND
C
C PARAMETRES D'ENTREE :
C ---------------------
C XYZE   : TABLEAU A TRIER
C IND    : TABLEAU DES INDICATEURS
C NJC    : LONGUEUR DU TABLEAU IND
C
C PARAMETRES DE SORTIE :
C ----------------------
C XYZS   : TABLEAU TRIE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  F.PISTRE  INRIA  MARS 82
C ....................................................................
      DIMENSION XYZE(*),XYZS(*),IND(3,*),INT(3)
C
C    TRI DU TABLEAU IND
C    ------------------
      DO 7 I=2,NJC
      IM1 = I - 1
      JJ  = I
      DO 2 J=1,IM1
C      IMJ = I - J
      IF (IND(1,I) .LT. IND(1,J)) GO TO 1
      GO TO 3
    1 CONTINUE
      JJ = JJ - 1
    2 CONTINUE
    3 CONTINUE
      IF (JJ .EQ. I) GO TO 7
      DO 4 K=1,3
      INT(K) = IND(K,I)
    4 CONTINUE
      IMJJ = I - JJ
      DO 5 K=1,IMJJ
      DO 5 KK=1,3
      IND(KK,I-K+1) = IND(KK,I-K)
    5 CONTINUE
      DO 6 KK=1,3
      IND(KK,JJ) = INT(KK)
    6 CONTINUE
    7 CONTINUE
C
C    TRI DU TABLEAU XYZ
C    ------------------
      II = 0
      DO 9 K=1,NJC
      I1 = IND(2,K)
      I2 = IND(2,K) + IND(3,K) - 1
      DO 8 I=I1,I2
      II = II + 1
      XYZS(II) = XYZE(I)
    8 CONTINUE
    9 CONTINUE
      END
