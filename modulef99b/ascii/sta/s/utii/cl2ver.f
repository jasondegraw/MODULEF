      SUBROUTINE CL2VER(LOM,ALPHA1,B01,ALPHA2,B02,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : B <= ALPHA1 * B01 + ALPHA2 * B02
C  ----- B , B01 , B02 VECTEURS DE LOM VARIABLES
C
C   PARAMATRES D ENTREE:
C   --------------------
C   LOM NBRE DE VARIABLES DES TABLEAUX B,B01,B02
C   ALPHA1,ALPHA2,B01,B02 COMME INDIQUE CI-DESSUS
C
C   PARAMETRE DE SORTIE:
C   --------------------
C   B  TABLEAU DU RESULTAT DE LA COMBINAISON LINEAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA  NOVEMBRE 1979
C ......................................................................
      DIMENSION B01(LOM),B02(LOM),B(LOM)
C
C     TEST SUIVANT LES VALEURS DE ALPHA1 , ALPHA2
C
      IF(ALPHA1.EQ.1.D0) GOTO 1
      IF(ALPHA2.EQ.1.D0) GOTO 2
         DO 3 I=1,LOM
         B(I)=ALPHA1*B01(I)+ALPHA2*B02(I)
    3    CONTINUE
      GOTO 100
C
C     ALPHA1=1.D0
C
    1  IF(ALPHA2.EQ.1.D0) GOTO 4
         DO 5 I=1,LOM
         B(I)=B01(I)+ALPHA2*B02(I)
    5    CONTINUE
      GOTO 100
C
C     ALPHA1=1.D0,ALPHA2=1.D0
C
    4    DO 6 I=1,LOM
         B(I)=B01(I)+B02(I)
    6    CONTINUE
      GOTO 100
C
C     ALPHA1 NON NUL , ALPHA2=1.D0
C
    2    DO 7 I=1,LOM
         B(I)=ALPHA1*B01(I)+B02(I)
    7    CONTINUE
C
  100 RETURN
      END
