      SUBROUTINE AB1D(I,K,J,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. AB1D
C                  ----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL C = C + A * B
C -----
C PARAMETRES D ENTREE :
C ----------------------
C I   : NBRE DE LIGNES DE A
C J   : NBRE DE COLONNES DE B
C K   : NBRE DE COLONNES DE A,ET DE LIGNES DE B
C A   : MATRICE I,K
C B   : MATRICE K,J
C
C PARAMETRE RESULTAT :
C ----------------------
C C   : C = C + A * B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR T. CAMPOS LAN 189 PARIS SEPTEMBRE 1979
C ......................................................................
      DOUBLE PRECISION A,B,C,S
      DIMENSION A(I,K),B(K,J),C(I,J)
C
            DO 1 L=1,I
                 DO 2 M=1,J
                 S = C(L,M)
                      DO 3 N=1,K
                      S=S+A(L,N)*B(N,M)
    3                 CONTINUE
                 C(L,M)=S
    2            CONTINUE
    1       CONTINUE
      END
