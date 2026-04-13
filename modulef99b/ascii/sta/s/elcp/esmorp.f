       SUBROUTINE ESMORP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE DE L ELEMENT DE PLAQUE
C  ---     TRIA_MORP  ( MORLEY )
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI )
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE )
C   X , Y   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   SUR     : TABLEAU DONNEES PHYSIQUES SURFACIQUES ( VALEURS
C             DES CHARGES AUX 6 POINTS D INTEGRATION NUMERIQUE )
C   LSUR    : NOMBRE DE MOTS DU TABLEAU SUR
C   ARET    : TABLEAU DES VALEURS DES CHARGES (FORCE NORMALE AU PLAN
C             ET MOMENT AUTOUR DE LA TANGENTE) AUX POINTS D INTEGRATION
C             NUMERIQUES DE CHAQUE ARETE
C   LARET   : NOMBRE DE MOTS DU TABLEAU ARET PAR ARETE TRAITEE
C   NOREF   : NUMEROS DE REFERENCE DES ARETES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C  PARAMETRE DE SORTIE  :
C  --------------------
C   BE      : TABLEAU DES SECONDS MEMBRES ( BE(NDSM,6) )
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : S. FAYOLLE    INRIA  1986
C ...................................................................
      DOUBLE PRECISION BE(NDSM,6),SUR(NDSM,6),X12,X23,X31,Y12,Y23,Y31,
     +                 DELTA,P(6,3),DABS,DSQRT,XCAI,YCAI,AN(3),CB(3),
     +                 GAUSS(2),POIDS,TDA,BG,YJI,XJI,PDM,D1,D2,D3,
     +                 ARET(NDSM,12),XL,YL,PDF,ARELON,XNU,YNU,ALONG(3),
     +                 CIAI,ETA(3),ETAM(3),ETAP(3),GLA(3,3)
      DIMENSION X(3),Y(3),NOREF(3),IA(3),IC(3),IAMO(6)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X12,X23,X31,Y12,Y23,Y31,DELTA,
     +              BG(2,3),TDA(6,6),NWW(922)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
      DATA IAMO/20,02,00,11,01,10/
      DATA GAUSS/ -.577350269189626D0 , .577350269189626D0 /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 6*NBREMO*NDSM
      NSTOC = -1
      IF (NOCAL - 1) 1,1,2
    1 NINDI = 2
      LSUR = 6*NBREMO*NDSM
      LARET = 4*NBREMO*NDSM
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
C  CALCUL DE TANSPOSEE [ DA ] = [ D ] * [ A ] , [ BG ]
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
        XCAI = DBLE(X(I)) - ETAM(I)*DBLE(X(I1)) - ETAP(I)*DBLE(X(I3))
        YCAI = DBLE(Y(I)) - ETAM(I)*DBLE(Y(I1)) - ETAP(I)*DBLE(Y(I3))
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
      INDS = 1
    4 CONTINUE
C
C  CONTRIBUTIONS SURFACIQUES AUX 6 POINTS D INTEGRATION NUMERIQUE
C  -------------------------
      CALL AZEROD(NDSM,6,1,BE)
      DO 7 I = 1,6
C
C  ON RECUPERE LES 3 COOR. BARYC. CB(3) ET LE POIDS DU NOEUD I
        CALL INTE6(CB,POIDS,I)
        POIDS = .5D0 * POIDS * DABS(DELTA)
C
C  CALCUL DE [ LAMBDA ]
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
            P(L,1) = GLA(1,I1) * GLA(2,I2) * GLA(3,I3)
   10     CONTINUE
        DO 11 K =1,NDSM
          DO 12 L = 1,6
   12      BE(K,L) = BE(K,L)+POIDS*P(L,1)*SUR(K,I)
   11    CONTINUE
    7 CONTINUE
C
C  CONTRIBUTIONS DES ARETES AUX 2 POINTS D INTEGRATION NUMERIQUE
C  ------------------------
C
      DO 20 I = 1,3
        IF (NOREF(I)) 21,20,21
C
C  LONGUEUR DE L ARETE. COSINUS DIRECTEURS DE LA NORMALE.
C
   21   J = MOD(I,3) + 1
        XJI = X(J) - X(I)
        YJI = Y(J) - Y(I)
        ARELON = DSQRT(XJI**2 + YJI**2)
        XNU = YJI/ARELON
        YNU = -XJI/ARELON
          DO 22 L =1,2
C
C  COORDONNEES CARTESIENNES DU L-EME NOEUD D INTEGRATION NUMERIQUE.
          XL = .5D0*XJI*GAUSS(L) + .5D0*(DBLE(X(I)) +DBLE(X(J)))
          YL = .5D0*YJI*GAUSS(L) + .5D0*(DBLE(Y(I)) +DBLE(Y(J)))
C
C  COORDONNEES BARYCENTRIQUES DU L-EME NOEUD D INTEGRATION NUMERIQUE
          CB(1) = 1.D0/DELTA * ( (XL-DBLE(X(2)))*Y23
     +                         - (YL-DBLE(Y(2)))*X23 )
          CB(2) = 1.D0/DELTA * ( (XL-DBLE(X(3)))*Y31
     +                         - (YL-DBLE(Y(3)))*X31 )
          CB(3) = 1.D0/DELTA * ( (XL-DBLE(X(1)))*Y12
     +                         - (YL-DBLE(Y(1)))*X12 )
C
          DO 23 K=1,NDSM
            PDF = .5D0 * ARELON * ARET( K , 2*L-1 + 4*(I-1) )
            PDM = .5D0 * ARELON * ARET( K , 2*L + 4*(I-1) )
            IF(PDF .EQ. 0.D0 .AND. PDM .EQ. 0.D0 ) GOTO 23
C
C  CALCUL DE [ LAMBDA , DX-LAMBDA , DY-LAMBDA ]
C
          DO 25 IJ = 1,6
            I0 = IAMO(IJ)
            I1 = (I0/10) + 1
            I2 = MOD(I0,10) + 1
            I3 = 5 - (I1+I2)
            I1M1 = MAX0(1,I1-1)
            I2M1 = MAX0(1,I2-1)
            I3M1 = MAX0(1,I3-1)
            D1 = DBLE( (I1-1) ) * GLA(1,I1M1) * GLA(2,I2) * GLA(3,I3)
            D2 = DBLE( (I2-1) ) * GLA(1,I1) * GLA(2,I2M1) * GLA(3,I3)
            D3 = DBLE( (I3-1) ) * GLA(1,I1) * GLA(2,I2) * GLA(3,I3M1)
            P(IJ,2) = (-BG(2,1)*D1 - BG(2,2)*D2 - BG(2,3)*D3) / DELTA
            P(IJ,3) = ( BG(1,1)*D1 + BG(1,2)*D2 + BG(1,3)*D3) / DELTA
   25    CONTINUE
C
C              FORCE --> PDF * [LAMBDA]
C  CALCUL DE :                       6*1
C              MOMENT--> PDM * [DX-LAMBDA ; DY-LAMBDA] * [XNU ; YNU]
C                                                   6*2           2*1
              DO 24 JJ =1,6
            BE(K,JJ) = BE(K,JJ) +  PDF * P(JJ,1)
     +                + PDM * (P(JJ,2)*XNU + P(JJ,3)*YNU)
   24         CONTINUE
   23     CONTINUE
   22   CONTINUE
   20 CONTINUE
C
C  PRODUIT [ BE(NDSM,6) ] = [ BE(NDSM,6) ] * [ TDA(6,6) ]
C  ------------------------------------------------------
C
      DO 13 K = 1,NDSM
        DO 14 L = 1,6
        P(L,1) = BE(K,L)
        BE(K,L) = 0.D0
   14   CONTINUE
      DO 15 L =1,6
        DO 16 N =1,6
        BE(K,L) = BE(K,L) + TDA(N,L) * P(N,1)
   16   CONTINUE
   15 CONTINUE
   13 CONTINUE
C
      END
