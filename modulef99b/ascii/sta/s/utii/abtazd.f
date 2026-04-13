      SUBROUTINE ABTAZD(I1,I2,A,B,C,AUX,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ABTAZD
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL [ A ] * [ B ] * TRANSPOSEE [ A ]
C ----  SI IOPT = 1 : [ C ]  =   0   + [ A ] * [ B ] * [ TA ]
C                       I1*I1            I1*I2     S      I2*I1
C       SI IOPT > 1 : [ C ]  = [ C ] + [ TA ] * [ B ] * [ A ]
C                       I1*I1    I1*I1    I1*I2     S     I2*I1
C       AVEC B SYMETRIQUE, STOCKEE DE HAUT EN BAS ET DE LA GAUCHE VERS
C       LA DROITE. SEULE LA PARTIE TRIANGULAIRE SUPERIEURE EST STOCKEE
C PARAMETRES D ENTREE :
C -----------------------
C I1    : NBRE DE LIGNES DE A
C I2    : NBRE DE COLONNES DE A
C A , B : MATRICES [ A ]  ET [ B ]
C                    I1*I2       S
C IOPT  : OPTION DE CALCUL
C PARAMETRE RESULTAT :
C ------------------
C AUX : MATRICE AUXILLAIRE [ AUX ]
C C   : MATRICE [ C ]          I1*I2
C                 I1*I1
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA
C ....................................................................
      DOUBLE PRECISION A,B,C,AUX
      DIMENSION A(I1,I2),B(*),C(I1,I1),AUX(I1,I2)
C
C  CALCUL DE [ AUX ] = [ A ] * [ B ]
C                I1*I2   I1*I2     S
      CALL AB2D(I1,I2,A,B,AUX)
C
      IF (IOPT .EQ. 1) THEN
C
C            CALCUL DE [ C ] = [ AUX ] * TRANSPOSEE [ A ]
C                        I1*I1     I1*I2              I2*I1
             CALL ATB0D(I1,I2,I1,AUX,A,C)
C
      ELSE
C
C            CALCUL DE [ C ] = [ C ] + [ AUX ] * TRANSPOSEE [ A ]
C                        I1*I1   I1*I1     I1*I2              I2*I1
             CALL ATB1D(I1,I2,I1,AUX,A,C)
C
      END IF
      END
