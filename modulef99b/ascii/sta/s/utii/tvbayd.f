      SUBROUTINE TVBAYD(I1,I2,A,B,C,AUX,IOPT,LVECT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TVBAYD
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU PRODUIT MATRICIEL TRANSPOSEE [ A ] * [ B ] * [ A ]
C ----  SI IOPT = 1 : [ C ]  =   0   + [ TA ] * [ B ] * [ A ]
C                         S               I1*I2   I2*I2   I2*I1
C       SI IOPT > 1 : [ C ]  = [ C ] + [ TA ] * [ B ] * [ A ]
C                         S        S      I1*I2   I2*I2   I2*I1
C       AVEC  C SYMETRIQUE , STOCKEE DE HAUT EN BAS ET DE LA
C       GAUCHE VERS LA DROITE. SEULE LA PARTIE TRIANGULAIRE
C       SUPERIEURE EST STOCKEE.
C PARAMETRES D ENTREE :
C -------------------
C I1    : NBRE DE COLONNES DE A
C I2    : NBRE DE LIGNES DE A ; DE LIGNES ET COLONNES DE B
C A , B : MATRICES [ A ]  ET [ B ]
C                  I2*I1     I2*I2
C IOPT  : OPTION DE CALCUL
C LVECT : LONG DES VECTEURS
C
C PARAMETRE RESULTAT :
C ------------------
C C   : MATRICE [ C ] SYMETRIQUE
C AUX : MATRICE AUXILLAIRE [ AUX ]
C                               I1*I2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU
C ....................................................................
      DOUBLE PRECISION A,B,C,AUX
      DIMENSION A(LVECT,I2,I1),B(LVECT,I2,I2),C(LVECT,*),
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
         L = 1
         DO 13 J=1,I1
         DO 13 I=1,J
         DO 3 LV =1,LVECT
            C(LV,L) = 0.
    3    CONTINUE
             L    = L+1
   13    CONTINUE
           END IF
C
C     CALCUL DE [ C ] = [ C ] + [ AUX ] * [ A ]
C                  S       S     I1*I2   I2*I1
C
      L = 1
      DO 4 J=1,I1
      DO 4 I=1,J
         DO 5 K=1,I2
         DO 5 LV=1,LVECT
            C(LV,L) = C(LV,L) + AUX(LV,I,K) * A(LV,K,J)
    5    CONTINUE
         L = L+1
    4 CONTINUE
      END
