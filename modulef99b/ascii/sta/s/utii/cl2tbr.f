      SUBROUTINE CL2TBR(LOM,ALPHA1,B01,ALPHA2,B02,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       UTILITAIRE CL2TBR
C                       ----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT:
C   ----
C        B<=ALPHA1 * B01 + ALPHA2 * B02
C        B , B01 , B02 VECTEURS DE LOM VARIABLES
C        ALPHA1 , ALPHA2 REELS SIMPLE PRECISION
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
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS JANVIER 1978
C ......................................................................
      DIMENSION B01(LOM),B02(LOM),B(LOM)
C
C  TEST SUIVANT LES VALEURS DE ALPHA1 , ALPHA2
       IF(ALPHA1.EQ.1.) GOTO 1
       IF(ALPHA2.EQ.1.) GOTO 2
         DO 3 I=1,LOM
         B(I)=ALPHA1*B01(I)+ALPHA2*B02(I)
    3    CONTINUE
      RETURN
C ALPHA1=1.
    1  IF(ALPHA2.EQ.1.) GOTO 4
         DO 5 I=1,LOM
         B(I)=B01(I)+ALPHA2*B02(I)
    5    CONTINUE
      RETURN
C     ALPHA1=1.,ALPHA2=1.
    4    DO 6 I=1,LOM
         B(I)=B01(I)+B02(I)
    6    CONTINUE
      RETURN
C  ALPHA1 NON NUL , ALPHA2=1.
    2    DO 7 I=1,LOM
         B(I)=ALPHA1*B01(I)+B02(I)
    7    CONTINUE
      END
