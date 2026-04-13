      SUBROUTINE BASYMD(I,J,K,B,A,C)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :    CALCUL DU PRODUIT MATRICIEL C=B*A
C     -----    OU A EST UNE MATRICE CARREE SYMETRIQUE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRES D'ENTREE :
C     --------------------
C     I  : NBRE DE LIGNES DE B
C     J  : NBRE DE COLONNES DE B (ET RANG DE A)
C     K  : NBRE DE COEFFICIENTS STOCKES DANS A
C     B  : MATRICE B
C     A  : MATRICE A
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRE DE SORTIE :
C     --------------------
C     C  : MATRICE PRODUIT B*A
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR :X.DESROCHES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,B,C,S
      DIMENSION B(I,J),A(K),C(I,J)
      DO 1 L=1,I
      DO 2 M=1,J
      S=0.D0
      DO 3 N=1,J
      IF(N.LE.M) GOTO5
      KK=N*(N-1)/2+M
      GOTO6
    5 KK=M*(M-1)/2+N
    6 S=S+B(L,N)*A(KK)
    3 CONTINUE
      C(L,M)=S
    2 CONTINUE
    1 CONTINUE
      END
