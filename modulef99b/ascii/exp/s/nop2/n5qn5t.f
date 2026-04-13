      SUBROUTINE N5QN5T(NO5E,NO5S,ICOUP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : COUPER SELON ICOUP UN QUADRANGLE EN DEUX TRIANGLES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NO5E  : TABLEAU NOP5 DU QUADRANGLE
C  ICOUP : OPTION DE COUPE
C  OUT :
C  ---
C  NO5S  : TABLEAUX NOP5 DES 2 TRIANGLES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  . INRIA  . 1983
C  ...................................................................
      DIMENSION ITRANS(10,2,2),NO5E(*),NO5S(14,*)
      DATA ITRANS/  5,  6,  8,  9, 10,  1, 13, 14, 15, 17,
     +              6,  7,  8,  9, 11, 12,  1, 15, 16, 17,
     +              5,  6,  7,  9, 10, 11,  1, 14, 15, 16,
     +              5,  7,  8,  9,  1, 12, 13, 14, 16, 17/
C   NO5E ET NO5S SONT REMPLI COMPLETEMENT
      NCGE = NO5E(1)
      NO5E(1) = 0.
      DO 2 J=1,2
         NO5S(1,J) = 3
         NO5S(2,J) = 7
         NO5S(3,J) = NO5E(3)
         NO5S(4,J) = 3
         DO 1 K=5,14
            K4 = K - 4
            NO5S(K,J) = NO5E( ITRANS( K4 , J , ICOUP ) )
    1    CONTINUE
    2 CONTINUE
      NO5E(1) = NCGE
      END
