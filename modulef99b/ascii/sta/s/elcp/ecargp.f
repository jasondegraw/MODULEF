      SUBROUTINE ECARGP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES
C  ---     AUX 3 SOMMETS ET AU BARYCENTRE DE L ELEMENT
C          PLAQUE TRIA_ARGP ( ELEMENT D ARGYRIS ).
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( -1 NON SYMETRIQUE   )
C   X,Y     : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   SURFAC  : TABLEAU DES DONNEES PHYSIQUES SURFACIQUES
C   LSURFA  : SA LONGUEUR
C  PARAMETRE DE SORTIE  :
C  --------------------
C  NSIGMA  : TABLEAU DESCRIPTIF DES TABLEAUX SIGMAE ET DSIGMA
C  SIGMAE  : LES COORDONNEES DES 3 SOMMETS ET DU BARYCENTRE
C  DSIGMA  : MATRICE ELEMENTAIRE DES CONTRAINTES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : A.HASSIM INRIA MARS 1982
C ...................................................................
      DOUBLE PRECISION SURFAC,DSIGMA(252),X21,X31,Y21,Y31,DELTA,BG,
     +   CB(3),TDA,DL(21,3),COEFF,YOUNG,POISON,EPAISS,CONTR(12,21),
     +   S10,S11,S12,DRETOU(15,15)
      DIMENSION X(3),Y(3),NSIGMA(10),SIGMAE(8),SURFAC(3)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 18 +252*NBREMO
      NSTOC  = -1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 1
      LSURFA = 3*NBREMO
      RETURN
    2 IF(INDS)3,3,4
    3 X21    = X(2) - X(1)
      X31    = X(3) - X(1)
      Y21    = Y(2) - Y(1)
      Y31    = Y(3) - Y(1)
      DELTA  = X21*Y31-X31*Y21
C  CALCUL DE TRANSPOSEE [D]*[A] , [BG] .
      CALL CADAGA(X,Y,1,DRETOU)
      INDS   = 2
    4 YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      EPAISS = SURFAC(3)
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
C
      NSIGMA( 1) = 1
      NSIGMA( 2) = 10
      NSIGMA( 3) = 18
      NSIGMA( 4) = 2
      NSIGMA( 5) = 2
      NSIGMA( 6) = 4
      NSIGMA( 7) = NTYTA
      NSIGMA( 8) = 3
      NSIGMA( 9) = 21
      NSIGMA(10) = 0
C  COORDONNEES DES 3 SOMMETS ET DU BARYCENTRE
      SIGMAE(1) = X(1)
      SIGMAE(2) = Y(1)
      SIGMAE(3) = X(2)
      SIGMAE(4) = Y(2)
      SIGMAE(5) = X(3)
      SIGMAE(6) = Y(3)
      SIGMAE(7) = ( X(1) + X(2) + X(3) ) / 3.
      SIGMAE(8) = ( Y(1) + Y(2) + Y(3) ) / 3.
C
C  CALCUL DE DSIGMA ( PASSAGE AU RANGEMENT PAR D.L. )
C
C  INITIALISATIONS
      CALL AZEROD(12,21,1,CONTR)
C     LES 3 SOMMETS
      DO 6 J = 1,3
      JM1    = J-1
      CONTR(1+3*JM1,4+6*JM1) = -1.D0
      CONTR(1+3*JM1,5+6*JM1) = -POISON
      CONTR(2+3*JM1,4+6*JM1) = -POISON
      CONTR(2+3*JM1,5+6*JM1) = -1.D0
      CONTR(3+3*JM1,6+6*JM1) = 1.D0 - POISON
    6 CONTINUE
C
C  CALCUL DES DERIVEES  DXX , DXY , DYY DE LAMBDA AU BARYCENTRE.
C
            CB(1)  = 1.D0/3.D0
            CB(2)  = 1.D0/3.D0
            CB(3)  = 1.D0/3.D0
            CALL CADLAM(CB,DL,DRETOU,3)
C  CONTRAINTES AU BARYCENTRE
      DO 9     K  = 1,21
        S10       = 0.D0
        S11       = 0.D0
        S12       = 0.D0
        DO 10  L  = 1,21
              S10 = S10 - ( POISON * DL(L,3) + DL(L,1) ) * TDA(L,K)
              S11 = S11 - ( POISON * DL(L,1) + DL(L,3) ) * TDA(L,K)
              S12 = S12 + ( 1.D0-POISON ) * DL(L,2) * TDA(L,K)
   10   CONTINUE
      CONTR(10,K) = S10
      CONTR(11,K) = S11
      CONTR(12,K) = S12
    9 CONTINUE
C  RANGEMENT USIGMA(NC1,NC2,NPS) AVEC (NC1=3;NC2=21;NPS=4)
        K      = 0
        DO 13 J = 1,10,3
        DO 11 L = 1,21
          I2 = J + 2
          DO 12 I = J,I2
          K      = K + 1
          DSIGMA(K) = COEFF * CONTR(I,L)
   12     CONTINUE
   11   CONTINUE
   13   CONTINUE
      END
