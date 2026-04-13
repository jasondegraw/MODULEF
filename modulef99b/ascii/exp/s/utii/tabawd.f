      SUBROUTINE TABAWD(I1,I2,A,B,C,AUX,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TABAWD
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL TRANSPOSEE [ A ] * [ B ] * [ A ]
C ----  SI IOPT = 1 : [ C ]  =   0   + [ TA ] * [ B ] * [ A ]
C                       I1*I1             I1*I2   I2*I2   I2*I1
C       SI IOPT > 1 : [ C ]  = [ C ] + [ TA ] * [ B ] * [ A ]
C                       I1*I1    I1*I1    I1*I2   I2*I2   I2*I1
C
C PARAMETRES D ENTREE :
C -------------------
C I1    : NBRE DE COLONNES DE A
C I2    : NBRE DE LIGNES DE A ; DE LIGNES ET COLONNES DE B
C A , B : MATRICES [ A ]  ET [ B ]
C                    I2*I1     I2*I2
C IOPT  : OPTION DE CALCUL
C
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE [ C ]
C                 I1*I1
C AUX : MATRICE AUXILLAIRE [ AUX ]
C                               I1*I2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA
C ....................................................................
      DOUBLE PRECISION A,B,C,AUX
      DIMENSION A(I2,I1),B(I2,I2),C(I1,I1),AUX(I1,I2)
C
C  CALCUL DE [ AUX ] = TRANSP[ A ] * [ B ]
C                I1*I2         I1*I2   I2*I2
      CALL TAB0D(I1,I2,I2,A,B,AUX)
C
      IF (IOPT .EQ. 1) THEN
C
C            CALCUL DE [ C ] = [ AUX ] * [ A ]
C                        I1*I1     I1*I2   I2*I1
             CALL AB0D(I1,I2,I1,AUX,A,C)
C
      ELSE
C
C            CALCUL DE [ C ] = [ C ] + [ AUX ] * [ A ]
C                        I1*I1   I1*I1     I1*I2   I2*I1
             CALL AB1D(I1,I2,I1,AUX,A,C)
C
      END IF
      END
