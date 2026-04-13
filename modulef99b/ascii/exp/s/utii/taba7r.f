      SUBROUTINE TABA7R(I1,I2,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TABA7R
C                  ----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL TRANSPOSEE(A)*B*A
C ----  C = TA * B * A
C       C(I1,I1) B(I2,I2) A(I2,I1)
C
C PARAMETRES D ENTREE :
C -----------------------
C I1  : NBRE DE COLONNES DE A
C I2  : NBRE DE LIGNES DE A
C A   : MATRICE I2,I1
C B   : MATRICE I2,I2
C
C PARAMETRE RESULTAT :
C -----------------------
C C   : C=TRANSPOSEE(A)*B*A
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR T. CAMPOS LAN 189 PARIS SEPTEMBRE 1979
C ......................................................................
      DOUBLE PRECISION S
      DIMENSION A(I2,I1),B(I2,I2),C(I1,I1)
C
            DO 1 I=1,I1
                 DO 2 J=1,I1
                 S=C(I,J)
                      DO 3 L=1,I2
                           DO 4 K=1,I2
                           S=S+A(K,I)*DBLE(B(K,L))*A(L,J)
    4                      CONTINUE
    3                 CONTINUE
                 C(I,J)=S
    2       CONTINUE
    1       CONTINUE
      END
