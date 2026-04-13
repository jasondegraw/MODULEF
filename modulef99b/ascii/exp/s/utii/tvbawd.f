      SUBROUTINE TVBAWD(I1,I2,A,B,C,AUX,IOPT,LVECT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TVBAWD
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
C LVECT : LONG DES VECTEURS
C
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE [ C ]
C                 I1*I1
C AUX : MATRICE AUXILLAIRE [ AUX ]
C                               I1*I2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU 1989
C ....................................................................
      DOUBLE PRECISION A,B,C,AUX
      DIMENSION A(LVECT,I2,I1),B(LVECT,I2,I2),C(LVECT,I1,I1),
     1 AUX(LVECT,I1,I2)
C
C     CALCUL DE [ AUX ] = TRANSP[ A ] * [ B ]
C                I1*I2          I1*I2   I2*I2
C
      DO 1 I = 1,I1
      DO 1 J = 1,I2
      DO 1 L = 1,LVECT
         AUX(L,I,J) = 0.
         DO 2 K = 1 , I2
            AUX(L,I,J) = AUX(L,I,J) + A(L,K,I) * B(L,K,J)
    2    CONTINUE
    1 CONTINUE
C
      IF (IOPT .EQ. 1) THEN
C
C        INITIALISER A ZERO
C
         DO 3 I=1,I1
         DO 3 J=1,I1
         DO 3 L=1,LVECT
                 C(L,I,J) = 0.
    3    CONTINUE
      END IF
C
C     CALCUL DE [ C ] = [ C ] + [ AUX ] * [ A ]
C               I1*I1   I1*I1     I1*I2   I2*I1
C
      DO 4 I=1,I1
      DO 4 J=1,I1
         DO 4 K=1,I2
         DO 4 L=1,LVECT
            C(L,I,J) = C(L,I,J) + AUX(L,I,K) * A(L,K,J)
    4 CONTINUE
      END
