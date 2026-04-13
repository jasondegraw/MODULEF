      SUBROUTINE EMMORP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE DE L ELEMENT
C  ---      DE PLAQUE TRIA_MORP (MORLEY).
C PARAMETRES D'ENTREE  :
C -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE MASSE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5  :REELLE DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAC  : SURFAC(1) = DENSITE VOLUMIQUE
C            SURFAC(2) = EPAISSEUR
C  LSURFA  : NBRE DE MOTS DU TABLEAU SURFAC
C  X , Y   : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C  PARAMETRE DE SORTIE  :
C  --------------------
C  AE     : MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN BAS
C           ET DE LA GAUCHE VERS LA DROITE.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : S. FAYOLLE  INRIA   1985.
C ...................................................................
      DOUBLE PRECISION SURFAC(2),X12,X23,X31,Y12,Y23,Y31,DELTA,POIDS,
     +                 AE(21),AMASS(6,6),CB(3),BG,P(6),TDA,AUX(6,6),
     +                 DABS,DSQRT,XCAI,YCAI,CIAI,ALONG(3),AN(3),ETA(3),
     +                 ETAM(3),ETAP(3),GLA(3,3)
      DIMENSION X(3),Y(3),IA(3),IC(3),IAMO(6)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X12,X23,X31,Y12,Y23,Y31,DELTA,
     +              BG(2,3),TDA(6,6),NWW(922)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
      DATA IAMO/20,02,00,11,01,10/
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 1
      LSURFA = 2*NBREMO
      RETURN
    2 IF(INDS)3,3,4
    3 X12 = X(1) - X(2)
      Y12 = Y(1) - Y(2)
      X23 = X(2) - X(3)
      Y23 = Y(2) - Y(3)
      X31 = X(3) - X(1)
      Y31 = Y(3) - Y(1)
      DELTA = X23*Y31-X31*Y23
C
      DO 5 I = 1,3
        I1 = IA(I)
        I3 = IC(I)
        BG(1,I) = X(I3) - X(I1)
        BG(2,I) = Y(I3) - Y(I1)
        ALONG(I) = BG(1,I)**2 + BG(2,I)**2
    5 CONTINUE
C
      DO 6 I = 1,3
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
    6 CONTINUE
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
      INDS   = 2
    4 CONTINUE
C
C  BOUCLE SUR LES POINTS D INTEGRATION NUMERIQUES
C
      CALL AZEROD(6,6,1,AMASS)
      DO 7 I = 1,6
C  ON RECUPERE LES 3 COOR. BARYC. CB(3) ET LE POIDS DU NOEUD I
          CALL INTE6(CB,POIDS,I)
          POIDS = .5D0*POIDS*DABS(DELTA)*SURFAC(1)*SURFAC(2)
C
           DO 8 L =1,3
          GLA(L,1) = 1.D0
            DO 9 J =2,3
              JM1 = J - 1
              GLA(L,J) = GLA(L,JM1) * CB(L)
    9       CONTINUE
    8     CONTINUE
          DO 10 L = 1,6
            I0 = IAMO(L)
            I1 = (I0/10) +1
            I2 = MOD(I0,10) +1
            I3 = 5 - (I1+I2)
            P(L) = GLA(1,I1) * GLA(2,I2) * GLA(3,I3)
   10     CONTINUE
C
       DO 11 K = 1,6
         DO 12 L    = 1,6
         AMASS(K,L) = AMASS(K,L) + POIDS * P(K) * P(L)
   12    CONTINUE
   11   CONTINUE
    7 CONTINUE
C
      CALL TABAYD(6,6,TDA,AMASS,AE,AUX,1)
C
      END
