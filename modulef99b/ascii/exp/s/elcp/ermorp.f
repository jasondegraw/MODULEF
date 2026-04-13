      SUBROUTINE ERMORP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURFAC,LSURFA,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT DE PLAQUE
C  ---   TRIA-MORP  (MORLEY).
C PARAMETRES D'ENTREE  :
C -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE RIGIDITE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5 : REEL DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAC  : SURFAC(1) = MODULE DE YOUNG
C            SURFAC(2) = COEFFICIENT DE POISSON
C            SURFAC(3) = EPAISSEUR
C  LSURFA  : NBRE DE MOTS DU TABLEAU SURFAC
C  X , Y   : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C PARAMETRE DE SORTIE   :
C -------------------
C  AE    : MATRICE DE RIGIDITE DE L'ELEMENT. SEULE LA PARTIE SUPERIEURE
C          DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR   :  S.  FAYOLLE  INRIA  1986
C .....................................................................
      DOUBLE PRECISION SURFAC,AE(21),X12,X23,X31,Y12,Y23,Y31,DELTA,
     +                 COEFF,POISON,EPAISS,DABS,DSQRT,XCAI,YCAI,CIAI,
     +                 SUR(6),BG,ALONG(3),ETA(3),ETAM(3),SIGN(3),YOUNG,
     +                 ETAP(3),AN(3),AUX(6,6),TDA,P(6,3),ANOY(21),
     +                 DELTA3
      DIMENSION X(3),Y(3),SURFAC(3),IA(3),IC(3)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X12,X23,X31,Y12,Y23,Y31,DELTA,
     +              BG(2,3),TDA(6,6),NWW(922)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
      NSTOC = 1
      IF (NOCAL - 1) 1,1,2
    1 NINDI = 1
      LSURFA = 3*NBREMO
      RETURN
    2 IF (INDS) 3,3,4
    3 X12 = X(1)-X(2)
      Y12 = Y(1)-Y(2)
      X23 = X(2)-X(3)
      Y23 = Y(2)-Y(3)
      X31 = X(3)-X(1)
      Y31 = Y(3)-Y(1)
      DELTA = X23*Y31-X31*Y23
C
C  CALCUL DE TRANSPOSEE [ DA ] = [ D ] * [ A ] , [ BG ]
C
      DO 7 I = 1,3
        I1 = IA(I)
        I3 = IC(I)
        BG(1,I) = X(I3) - X(I1)
        BG(2,I) = Y(I3) - Y(I1)
        ALONG(I) = BG(1,I)**2 + BG(2,I)**2
    7 CONTINUE
C
      DO 8 I = 1,3
      I1 = IA(I)
      I3 = IC(I)
      ETA(I) = ( ALONG(I3) - ALONG(I1) ) / ALONG(I)
      ETAM(I) = 0.5D0 * ( 1.D0 - ETA(I) )
      ETAP(I) = 0.5D0 * ( 1.D0 + ETA(I) )
      XCAI = DBLE(X(I)) - ETAM(I) * DBLE(X(I1)) - ETAP(I) * DBLE(X(I3))
      YCAI = DBLE(Y(I)) - ETAM(I) * DBLE(Y(I1)) - ETAP(I) * DBLE(Y(I3))
      CIAI = DSQRT(XCAI**2 + YCAI**2)
      XAIC = -XCAI
      IF(ABS(XAIC) .LT. 1.E-05) XAIC = 0.
      YAIC = -YCAI
      AN(I) = ISIGNO(XAIC,YAIC,O)*CIAI
    8 CONTINUE
C
      CALL AZEROD(6,6,1,TDA)
      TDA(1,1) = 1.D0
      TDA(4,1) = 0.5D0*(1.D0 + ETA(2))
      TDA(5,1) = 0.5D0*(2.D0 + ETA(2) - ETA(3))
      TDA(6,1) = 0.5D0*(1.D0 - ETA(3))
      TDA(2,2) = 1.D0
      TDA(4,2) = 0.5D0*(1.D0 - ETA(1))
      TDA(5,2) = 0.5D0*(1.D0 + ETA(3))
      TDA(6,2) = 0.5D0*(2.D0 - ETA(1) + ETA(3))
      TDA(3,3) = 1.D0
      TDA(4,3) = 0.5D0*(2.D0 + ETA(1) - ETA(2))
      TDA(5,3) = 0.5D0*(1.D0 - ETA(2))
      TDA(6,3) = 0.5D0*(1.D0 + ETA(1))
      TDA(5,4) = AN(3)
      TDA(6,4) = AN(3)
      TDA(4,5) = AN(1)
      TDA(6,5) = AN(1)
      TDA(4,6) = AN(2)
      TDA(5,6) = AN(2)
      INDS = 2
    4 DELTA3 = DELTA * DELTA * DELTA
      YOUNG = SURFAC(1)
      POISON = SURFAC(2)
      EPAISS = SURFAC(3)
      COEFF = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
C
      A = COEFF/(2.D0*DABS(DELTA3))
      SUR(1) = A
      SUR(2) = 0.D0
      SUR(3) = A*2.D0*(1.D0-POISON)
      SUR(4) = A*POISON
      SUR(5) = 0.D0
      SUR(6) = A
C
C  CALCUL DU NOYAU [ ANOY(K,L) ] DE LA MATRICE DE RIGIDITE ELEMENTAIRE
C                            6*6
      P(1,1)=2*Y23*Y23
      P(2,1)=2*Y31*Y31
      P(3,1)=2*Y12*Y12
      P(4,1)=2*Y23*Y31
      P(5,1)=2*Y31*Y12
      P(6,1)=2*Y12*Y23
      P(1,2)=-2*Y23*X23
      P(2,2)=-2*Y31*X31
      P(3,2)=-2*Y12*X12
      P(4,2)=-(Y23*X31 + Y31*X23)
      P(5,2)=-(Y31*X12 + Y12*X31)
      P(6,2)=-(Y12*X23 + Y23*X12)
      P(1,3)=2*X23*X23
      P(2,3)=2*X31*X31
      P(3,3)=2*X12*X12
      P(4,3)=2*X23*X31
      P(5,3)=2*X31*X12
      P(6,3)=2*X12*X23
C
      CALL ABTAXD(6,3,P,SUR,ANOY,AUX,1)
C  CALCUL DE LA MATRICE DE RIGIDITE ELEMENTAIRE
      CALL TABAXD(6,6,TDA,ANOY,AE,AUX,1)
C
      END
