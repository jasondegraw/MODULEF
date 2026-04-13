      SUBROUTINE CDIACD(NTDL,MAT4,MAT5,A,DIAG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. CDIACD
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP CALCULE LA DIAGONALE DE LA MATRICE DE
C ----- CONDITIONNEMENT  (C) = ( E + DIAG ) (DIAG)(-1) ( F + DIAG )
C       POUR LA DECOMPOSITION ( A ) = ( E + D + F )
C       POUR OBTENIR L'IDENTITE  DIAG(C) = DIAG(A) = (D)
C       VERSION REELLE DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   NTDL    : ORDRE DU SYSTEME
C   MAT4    : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C   MAT5    : POINTEUR AMAT5 SUR LES COLONNES
C   A       : MATRICE STOCKEE SUIVANT LA SD AMAT
C
C    PARAMETRE DE SORTIE:
C    -------------------
C   DIAG    : DIAGONALE DE CONDITIONNEMENT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY       LABO ANALYSE NUMERIQUE PARIS MARS 1982
C ......................................................................
      DOUBLE PRECISION A(*),DIAG(*),S,DIA
      DIMENSION MAT4(*),MAT5(*)
C
      DIA = 1.D0
      DO 1 I=1,NTDL
      K1=MAT4(I)+1
      K2=MAT4(I+1)
      K2M1=K2-1
      S = 0.D0
      IF(K1.GT.K2M1) GO TO 4
      DO 2 K=K1,K2M1
      J=MAT5(K)
      IF(I-J) 4,4,3
    3 L1=MAT4(J)+1
      L2M1=MAT4(J+1)-1
      IF(L1.GT.L2M1) GO TO 2
      DO 5 L=L1,L2M1
      IF(I-MAT5(L)) 2,6,5
    5 CONTINUE
      GO TO 2
    6 S = S +A(K)*A(L)/DIAG(J)
    2 CONTINUE
C
C
C     DIAG(I) = A(I,I) - SIGMA  ( A(I,K) * A(K,I) / DIAG(K) )
C                        K < I
C
    4 DIAG(I) = A(K2) - S
C     TEST SUR DIA
      IF(DABS(DIAG(I)).LT.1.D-08) DIAG(I)=DIA
    1 DIA =DIAG(I)
      END
