      SUBROUTINE ATB3D(I1,I2,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. ATB3D
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : [ C ] = [ C ] + [ A ] * TRANSPOSEE [ B ]
C ----      S       S     I1*I2              I2*I1
C PARAMETRES D ENTREE :
C ---------------------
C I1    : NOMBRE DE LIGNES DE A ET DE B
C I2    : NOMBRE DE COLONNES DE A ET DE B
C A , B : MATRICES  [ A ]   ,  [ B ]
C                     I1*I2      I1*I2
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE A * TB , C SYMETRIQUE STOCKEE DE HAUT EN BAS ET DE LA
C       GAUCHE VERS LA DROITE. SEULE LA PARTIE TRIANGULAIRE SUPERIEURE
C       EST STOCKEE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA
C ....................................................................
      DOUBLE PRECISION A,B,C,S
      DIMENSION A(I1,I2),B(I1,I2),C(*)
C
            L = 0
            DO 1 J = 1,I1
                 DO 2 I = 1 , J
                 L = L + 1
                 S = C(L)
                      DO 3 K = 1 , I2
                      S = S + A(I,K) * B(J,K)
    3                 CONTINUE
                 C(L) = S
    2            CONTINUE
    1       CONTINUE
      END
