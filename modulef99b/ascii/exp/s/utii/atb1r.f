      SUBROUTINE ATB1R(I1,I2,I3,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. ATB1R
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : C = C + A * TB OU  C(I1,I3),A(I1,I2),B(I3,I2)
C ----
C PARAMETRES D ENTREE :
C ---------------------
C I1  : NOMBRE DE LIGNES DE C ET DE A
C I2  : NOMBRE DE COLONNES DE A ET DE B
C I3  : NOMBRE DE COLONNES DE C ET DE LIGNES DE B
C A   : MATRICE A
C B   : MATRICE B
C
C PARAMETRE RESULTAT :
C --------------------
C C   : MATRICE C + A * TB
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET INRIA PARIS  FEVRIER 1980
C ......................................................................
      DOUBLE PRECISION S
      DIMENSION A(I1,I2),B(I3,I2),C(I1,I3)
C
            DO 1 J = 1,I3
                 DO 2 I = 1 , I1
                 S = C(I,J)
                      DO 3 K = 1 , I2
                      S = S + DBLE(A(I,K)) * B(J,K)
    3                 CONTINUE
                 C(I,J) = S
    2            CONTINUE
    1       CONTINUE
      END
