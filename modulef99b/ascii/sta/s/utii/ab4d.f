      SUBROUTINE AB4D(I1,I2,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. AB4D
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL [ C ] = [ A ] * [ B ]
C -----                                 S     I1*I2   I2*I1
C PARAMETRES D ENTREE :
C ----------------------
C I1     : NBRE DE LIGNES DE A, ET DE COLONNES DE B
C I2     : NBRE DE COLONNES DE A,ET DE LIGNES DE B
C A , B  : MATRICES [ A ] , [ B ]
C                     I1*I2   I2*I1
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE [ C ] = [ A ] * [ B ] . [ C ] EST SYMETRIQUE STOCKEE
C       DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE. SEULE LA PARTIE
C       TRIANGULAIRE SUPERIEURE EST STOCKEE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA
C ....................................................................
      DOUBLE PRECISION A,B,C,S
      DIMENSION A(I1,I2),B(I2,I1),C(*)
C
            L = 0
            DO 1 J = 1,I1
                 DO 1 M = 1,J
                 S = 0.D0
                      DO 2 N = 1,I2
                      S = S + A(M,N) * B(N,J)
    2                 CONTINUE
                 L    = L + 1
                 C(L) = S
    1       CONTINUE
      END
