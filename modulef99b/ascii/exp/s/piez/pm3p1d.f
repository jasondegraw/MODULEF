      SUBROUTINE PM3P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. PM3P1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C  ---      TETRAEDRE P1 DROIT PIEZOELECTRIQUE
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   :  ( SANS EFFET ICI)
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE ( 0 DIAGONALE , 1 SYMETRIQUE)
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES
C   LVOL    : LONGUEUR DE CE TABLEAU
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE      : MATRICE ELEMENTAIRE DE MASSE ( DIAGONALE )
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ...................................................................
      DOUBLE PRECISION AE,VOL,V,DELTA
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA,NZX(1018)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST  = 16*NBREMO
      NSTOC   = 0
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      LVOL    = NBREMO
      RETURN
    2 CONTINUE
C
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICV =1
    4 CONTINUE
C
C  MATRICE DE MASSE ELEMENTAIRE
C
      CALL AZEROD(1,1,16,AE)
C
      V  = VOL(1) * DELTA / .24D+02
      DO 6 I=1,4
         DO 7 J=1,3
            AE((I-1)*4+J) = V
    7    CONTINUE
         AE(I*4) = 0.D0
    6 CONTINUE
      RETURN
      END
