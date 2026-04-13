      SUBROUTINE ATMPBD(A,B,C,I1,J1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP:ATMPBD
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C -----
C CALCUL DU PRODUIT A*B AVEC A MATRICE TRIANGULAIRE INFERIEURE
C STOCKEE DE HAUT EN BAS,DE GAUCHE A DROITE,B MATRICE QUELCONQUE
C RECTANGULAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C ---------------------
C A: LA MATRICE A
C B: LA MATRICE B
C I1: LE NOMBRE DE LIGNES DE LA MATRICE A
C J1: LE NOMBRE DE COLONNES DE LA MATRICE B
C
C PARAMETRE DE SORTIE:
C ---------------------
C C: MATRICE PRODUIT:A*B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,MARS 1980
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,B,C
      DIMENSION A(*),B(I1,J1),C(I1,J1)
      DO1 K=1,J1
              DO2 I=1,I1
              C(I,K)=0.D0
                        DO3 J=1,I
                        II=(I-1)*I/2+J
                        C(I,K)=C(I,K)+A(II)*B(J,K)
    3                   CONTINUE
    2         CONTINUE
    1 CONTINUE
      END
