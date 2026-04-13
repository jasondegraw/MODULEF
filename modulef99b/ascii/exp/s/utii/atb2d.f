      SUBROUTINE ATB2D(I1,I2,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. ATB2D
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : [ C ] = [ A ] * TRANSPOSEE [ B ]
C ----      S     I1*I2              I2*I1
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
                 S = 0.D0
                      DO 3 K = 1 , I2
                      S = S + A(I,K) * B(J,K)
    3                 CONTINUE
                 L    = L + 1
                 C(L) = S
    2            CONTINUE
    1       CONTINUE
      END
