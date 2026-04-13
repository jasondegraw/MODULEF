      SUBROUTINE AKHH62(N,AKHH64,MAT1,MAT2,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :                 AKHH63(I,J)  (PERMUTATION DE DUEX ELEMENTS) ,
C  ---                  ET AKHH64(I,J)  (COMPARAISON DE  DEUX CLES ) .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER N,K,L,AKHH64,MAT1(*),MAT2(*)
      EXTERNAL AKHH64
      DIMENSION A(*)
      K=2
  100 IF(K.GT.N) GO TO 1000
      L=K-1
  150 IF(L.LT.1) GO TO 170
      IF(AKHH64(A(L),A(L+1)).LE.0) GO TO 170
      CALL AKHH63(L,L+1,N,MAT1,MAT2,A)
      L=L-1
      GO TO 150
  170 K=K+1
      GO TO 100
 1000 RETURN
      END
