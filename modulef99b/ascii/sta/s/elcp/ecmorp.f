      SUBROUTINE ECMORP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES
C  ---     AU BARYCENTRE DE L ELEMENT DE PLAQUE TRIA_MORP ( MORLEY )
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE )
C   X , Y   : TABLEAU DES COORDONNEES DES POINTS DE L ELEMENT
C   SURFAC  : TABLEAU DES DONNEES PHYSIQUES SURFACIQUES
C   LSURFA  : SA LONGUEUR
C  PARAMETRE DE SORTIE  :
C  -------------------
C   NSIGMA  : TABLEAU DESCRIPTIF DES TABLEAUX SIGMAE ET DSIGMA
C   SIGMAE  : LES COORDONNEES DU BARYCENTRE
C   DSIGMA  : MATRICE ELEMENTAIRE DES CONTRAINTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : S.FAYOLLE    INRIA  1986
C ....................................................................
      DOUBLE PRECISION SURFAC,DSIGMA(18),X12,X23,X31,Y12,Y23,Y31,TDA,
     +                 DELTA,BG,CB(3),P(6,3),COEFF,YOUNG,POISON,EPAISS,
     +                 S1,S2,S3,CONTR(3,6),DABS,DSQRT,XCAI,YCAI,CIAI,
     +                 AN(3),ALONG(3),ETA(3),ETAM(3),SIGN(3),ETAP(3),
     +                 DELTA2,D11,D22,D33,D12,D23,D13,GLA(3,3)
      DIMENSION X(3),Y(3),NSIGMA(10),SIGMAE(2),SURFAC(3),IA(3),
     +          IC(3),IAMO(6)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X12,X23,X31,Y12,Y23,Y31,DELTA,
     +              BG(2,3),TDA(6,6),NWW(922)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
      DATA IAMO/20,02,00,11,01,10/
      DATA SIGN/ 1.D0 , -1.D0 , 1.D0 /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 + 18*NBREMO
      NSTOC  = -1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 1
      LSURFA = 3*NBREMO
      RETURN
    2 IF(INDS)3,3,4
    3 X12    = X(1) - X(2)
      Y12    = Y(1) - Y(2)
      X23    = X(2) - X(3)
      Y23    = Y(2) - Y(3)
      X31    = X(3) - X(1)
      Y31    = Y(3) - Y(1)
      DELTA  = X23*Y31-X31*Y23
C
C  CALCUL DE TRANSPOSEE [ DA ] = [ D ] * [ A ] , [ BG ]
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
C
      INDS   = 2
    4 DELTA2 = 1.D0 / (DELTA*DELTA)
      YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      EPAISS = SURFAC(3)
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
C
      NSIGMA( 1) = 1
      NSIGMA( 2) = 10
      NSIGMA( 3) = 12
      NSIGMA( 4) = 2
      NSIGMA( 5) = 2
      NSIGMA( 6) = 1
      NSIGMA( 7) = NTYTA
      NSIGMA( 8) = 3
      NSIGMA( 9) = 6
      NSIGMA(10) = 0
C  COORDONNEES DU BARYCENTRE
      SIGMAE(1) = ( X(1) + X(2) + X(3) ) / 3.
      SIGMAE(2) = ( Y(1) + Y(2) + Y(3) ) / 3.
C
C  INITIALISATIONS
      CALL AZEROD(3,6,1,CONTR)
C
C  CALCUL DE [ DXX-LAMBDA , DXY-LAMBDA , DYY-LAMBDA ] AU BARYCENTRE
C
            CB(1)  = 1.D0/3.D0
            CB(2)  = 1.D0/3.D0
            CB(3)  = 1.D0/3.D0
          DO 12 L =1,3
          GLA(L,1) = 1.D0
            DO 13 J =2,3
              JM1 = J - 1
              GLA(L,J) = GLA(L,JM1) * CB(L)
   13       CONTINUE
   12     CONTINUE
          DO 14 L = 1,6
            IND = 0
            I0 = IAMO(L)
            I1 = (I0/10) +1
            I2 = MOD(I0,10) +1
            I3 = 5 - (I1+I2)
            I1M1 = MAX0(1,I1-2)
            I2M1 = MAX0(1,I2-2)
            I3M1 = MAX0(1,I3-2)
        D11 = (I1-1) * (I1-2) * GLA(1,I1M1) * GLA(2,I2)   * GLA(3,I3)
        D22 = (I2-1) * (I2-2) * GLA(1,I1)   * GLA(2,I2M1) * GLA(3,I3)
        D33 = (I3-1) * (I3-2) * GLA(1,I1)   * GLA(2,I2)   * GLA(3,I3M1)
        D12 = (I1-1) * (I2-1) * GLA(1,I1M1) * GLA(2,I2M1) * GLA(3,I3)
        D13 = (I1-1) * (I3-1) * GLA(1,I1M1) * GLA(2,I2)   * GLA(3,I3M1)
        D23 = (I2-1) * (I3-1) * GLA(1,I1)   * GLA(2,I2M1) * GLA(3,I3M1)
          DO 15 J = 4,6
          IND = IND + 1
          M = 2-(J/6)
          N = 2-(J/5)
          P(L,IND) = SIGN(J-3) * DELTA2 * (  BG(M,1)*BG(N,1) * D11
     +              +                        BG(M,2)*BG(N,2) * D22
     +              +                        BG(M,3)*BG(N,3) * D33
     +              +     (BG(M,1)*BG(N,2)+BG(M,2)*BG(N,1))  * D12
     +              +     (BG(M,2)*BG(N,3)+BG(M,3)*BG(N,2))  * D23
     +              +     (BG(M,3)*BG(N,1)+BG(M,1)*BG(N,3))  * D13 )
   15  CONTINUE
   14  CONTINUE
C  CONTRAINTES AU BARYCENTRE
      DO 9     K  = 1,6
        S1       = 0.D0
        S2       = 0.D0
        S3       = 0.D0
        DO 10  L  = 1,6
              S1 = S1 - ( POISON * P(L,3) + P(L,1) ) * TDA(L,K)
              S2 = S2 - ( POISON * P(L,1) + P(L,3) ) * TDA(L,K)
              S3 = S3 + ( 1.D0-POISON ) * P(L,2) * TDA(L,K)
   10   CONTINUE
      CONTR(1,K) = S1
      CONTR(2,K) = S2
      CONTR(3,K) = S3
    9 CONTINUE
C  RANGEMENT USIGMA(NC1,NC2,NPS) AVEC (NC1=3;NC2=6;NPS=1)
        K      = 0
        DO 17 L = 1,6
          DO 18 I = 1,3
          K      = K + 1
          DSIGMA(K) = COEFF * CONTR(I,L)
   18     CONTINUE
   17   CONTINUE
C
      END
