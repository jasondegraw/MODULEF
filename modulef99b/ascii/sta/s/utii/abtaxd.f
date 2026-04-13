      SUBROUTINE ABTAXD(I1,I2,A,B,C,AUX,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ABTAXD
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL [ A ] * [ B ] * TRANSPOSEE [ A ]
C ----  SI IOPT = 1 : [ C ]  =   0   + [ A ] * [ B ] * [ TA ]
C                         S              I1*I2     S      I2*I1
C       SI IOPT > 1 : [ C ]  = [ C ] + [ TA ] * [ B ] * [ A ]
C                         S        S      I1*I2     S     I2*I1
C       AVEC B ET C SYMETRIQUES , STOCKEES DE HAUT EN BAS ET DE LA
C       GAUCHE VERS LA DROITE. SEULES LES PARTIES TRIANGULAIRES
C       SUPERIEURES SONT STOCKEES.
C PARAMETRES D ENTREE :
C -----------------------
C I1    : NBRE DE LIGNES DE A
C I2    : NBRE DE COLONNES DE A
C A , B : MATRICES [ A ]  ET [ B ]
C                    I1*I2       S
C IOPT  : OPTION DE CALCUL
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE [ C ] SYMETRIQUE
C AUX : MATRICE AUXILLAIRE [ AUX ]
C                               I1*I2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA
C ....................................................................
      DOUBLE PRECISION A,B,C,AUX
      DIMENSION A(I1,I2),B(*),C(*),AUX(I1,I2)
C
C  CALCUL DE [ AUX ] = [ A ] * [ B ]
C                I1*I2   I1*I2     S
      CALL AB2D(I1,I2,A,B,AUX)
C
      IF (IOPT .EQ. 1) THEN
C
C           CALCUL DE [ C ] = [ AUX ] * TRANSPOSEE [ A ]
C                         S       I1*I2              I2*I1
            CALL ATB2D(I1,I2,AUX,A,C)
C
      ELSE
C
C           CALCUL DE [ C ] = [ C ] + [ AUX ] * TRANSPOSEE [ A ]
C                         S       S       I1*I2              I2*I1
            CALL ATB3D(I1,I2,AUX,A,C)
C
      END IF
      END
