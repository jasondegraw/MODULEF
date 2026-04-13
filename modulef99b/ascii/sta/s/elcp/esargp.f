      SUBROUTINE ESARGP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE DE L ELEMENT DE PLAQUE TRIAARGP
C  ---     ( ARGYRIS )
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   X , Y   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   SUR     : TABLEAU DONNEES PHYSIQUES SURFACIQUES ( VALEURS
C             DES CHARGES AUX 12 POINTS D INTEGRATION NUMERIQUE )
C   LSUR    : NOMBRE DE MOTS DU TABLEAU SUR
C   ARET    : TABLEAU DES VALEURS DES CHARGES (FORCE NORMALE AU PLAN
C             ET MOMENT AUTOUR DE LA TANGENTE) AUX POINTS D INTEGRATION
C             NUMERIQUES DE CHAQUE ARETE.( GAUSS LEGENDRE POUR N = 3 )
C   LARET   : NOMBRE DE MOTS DU TABLEAU ARET PAR ARETE TRAITEE.
C   NOREF   : NUMEROS DE REFERENCE DES ARETES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C  PARAMETRE DE SORTIE  :
C  --------------------
C   BE      : TABLEAU DES SECONDS MEMBRES ( BE(NDSM,21) )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : A. HASSIM INRIA MARS 1981
C ...................................................................
      DOUBLE PRECISION BE(NDSM,21),SUR(NDSM,12),X21,X31,Y21,Y31,DELTA,
     +       DL(21,3),CB(3),POIDS,TDA,BG,DABS,ARET(NDSM,18),X23,Y23,
     + XL,YL,PDF,PDM,DSQRT,ARELON,XNU,YNU,XJI,YJI,GAUSS(6),DRET(15,15)
      DIMENSION X(3),Y(3),NOREF(3)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
C 3 POINTS D INTEGRATION NUMERIQUES SUR [-1,1] ET POIDS RESPECTIFS.
      DATA GAUSS/ -.774596669241483 D0 , 0.D0 , .774596669241483 D0 ,
     + .555555555555556 D0 , .888888888888889 D0 , .555555555555556 D0 /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NDSM*NBREMO
      NSTOC  = -1
      IF(NOCAL - 1) 1 , 1 , 2
    1 NINDI  = 2
      LSUR   = 12*NBREMO*NDSM
      LARET  = 6*NBREMO*NDSM
      RETURN
    2 IF(INDS) 3 , 3 , 4
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21*Y31-X31*Y21
C
C  CALCUL DE TRANSPOSEE [DA]=[D]*[A] , [BG] .
      CALL CADAGA(X,Y,1,DRET)
      INDS = 1
    4 CONTINUE
C
C  CONTRIBUTIONS SURFACIQUES AUX 12 POINTS D INTEGRATION NUMERIQUE
C  -------------------------
      CALL AZEROD(NDSM,21,1,BE)
      DO 7 I = 1,12
C
C  ON RECUPERE LES 3 COOR. BARYC. CB(3) ET LE POIDS DU NOEUD I
        CALL INTE12(CB,POIDS,I)
        POIDS = .5D0 * POIDS * DABS(DELTA)
C
C  CALCUL DU VECTEUR LAMBDA : [ DL ] (CF. FG.1.5.2 BERNADOU)
        CALL CADLAM(CB,DL,DRET,1)
C
C  CONTRIBUTION DU I-EME NOEUD POUR LE K-IEM CAS DE CHARGE
        DO 6 K = 1,NDSM
          DO 5 L = 1,21
          BE(K,L) = BE(K,L) + POIDS * DL(L,1) * SUR(K,I)
    5     CONTINUE
    6   CONTINUE
    7 CONTINUE
C
C  CONTIBUTIONS DES ARETES AUX 3 POINTS D INTEGRATION NUMERIQUE
C  -----------------------
C  ( GAUSS LEGENDRE POUR N = 3 ),POUR LES NDSM CAS DE CHARGE.
C
      DO 12 I = 1,3
      IF(NOREF(I)) 8 , 12 , 8
    8 X23    = X(2) - X(3)
      Y23    = Y(2) - Y(3)
C
C  LONGEUR DE L ARETE. COSINUS DIRECTEURS DE LA NORMALE.
C
      J      = MOD(I,3) + 1
      XJI    = X(J) - X(I)
      YJI    = Y(J) - Y(I)
      ARELON = DSQRT(XJI**2 + YJI**2)
      XNU    =  YJI/ARELON
      YNU    = -XJI/ARELON
C
C  CONTRIBUTION DU L-EM NOEUD D INTEG. AU K-EM CAS DE CHARGE.
      DO 11 L = 1,3
C
C  COORDONNEES CARTESIENNES DU L-EM NOEUD D INTEGRATION NUMERIQUE.
      XL      = .5D0*XJI*GAUSS(L) + .5D0*( DBLE(X(I)) + DBLE(X(J)) )
      YL      = .5D0*YJI*GAUSS(L) + .5D0*( DBLE(Y(I)) + DBLE(Y(J)) )
C
C  COORDONNEES BARYCENTRIQUES DU L-EM NOEUD D'INTEGRATION NUMERIQUE
      CB(1)   = 1.D0/DELTA * ( (XL-DBLE(X(2)))*Y23
     +                       - (YL-DBLE(Y(2)))*X23 )
      CB(2)   = 1.D0/DELTA * ( (XL-DBLE(X(3)))*Y31
     +                       - (YL-DBLE(Y(3)))*X31 )
      CB(3)   = 1.D0/DELTA * (-(XL-DBLE(X(1)))*Y21
     +                       + (YL-DBLE(Y(1)))*X21 )
C
      IND     = 0
      DO 10 K = 1,NDSM
      PDF     = (ARELON * GAUSS(L+3))/2. * ARET( K , 2*L-1 + 6*(I-1) )
      PDM     = (ARELON * GAUSS(L+3))/2. * ARET( K , 2*L + 6*(I-1) )
      IF(PDF .EQ. 0.D0 .AND. PDM .EQ. 0.D0) GO TO 10
      IND = IND + 1
C
C  CALCUL DE [ LAMBDA, DX-LAMBDA, DY-LAMBDA ]
      IF(IND .EQ. 1) CALL CADLAM(CB,DL,DRET,2)
C
C              FORCE -->  PDF * [LAMBDA]
C  CALCUL DE :                       21*1
C              MOMENT-->  PDM * [DX-LAMBDA ; DY-LAMBDA] * [XNU ; YNU]
C                                                    21*2          2*1
      DO 9 JJ = 1,21
        BE(K,JJ) = BE(K,JJ) + PDF * DL(JJ,1)
     +          + PDM * ( DL(JJ,2) * XNU + DL(JJ,3) * YNU )
    9 CONTINUE
   10 CONTINUE
   11 CONTINUE
   12 CONTINUE
C
C  PRODUIT [ BE(NDSM,21) ] = [ BE(NDSM,21) ] * [ TDA(21,21) ]
C  ----------------------------------------------------------
C
          DO 16 K     = 1,NDSM
                   DO 13 L = 1,21
                   DL(L,1) = BE(K,L)
                   BE(K,L) = 0.D0
   13              CONTINUE
            DO 15 L   = 1,21
              DO 14 N = 1,21
              BE(K,L) = BE(K,L) + TDA(N,L) * DL(N,1)
   14         CONTINUE
   15       CONTINUE
   16     CONTINUE
C
      END
