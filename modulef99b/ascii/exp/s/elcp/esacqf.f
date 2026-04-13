      SUBROUTINE ESACQF(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     *                    X,Y,SURF,LSURF,POINT,LPOINT,NOREF,NDSM,BE)
C ******************************************************************
C BUT: CALCUL DES SECONDS MEMBRES POUR L'ELEMENT DE COQUE
C ---                     SEGM_ACQF
C PARAMETRES D'ENTREE:
C -------------------
C  NOCAL  : NO D'APPEL DU SP 1:INITIALISATION DES CARACTERISTIQUES
C                              DU TABLEAU DES SECONDS MEMBRES
C                            2:CALCUL DE CE TABLEAU
C  NOTEL  : NOTEL(1)      >0 CAS ISOTROPE (SEUL CE CAS EST TRAITE)
C                         <0 CAS ANISOTROPE
C  NMMAST : NBRE DE MOTS DU TABLEAU RESULTAT
C  NTYTA  : TYPE DU TABLEAU (5:REELLE DOUBLE PRECISION)
C  NINDI  : NBRE D'INDICES (2)
C  NSTOC  : CODE DE STOCKAGE (ICI=-1:NON SYMETRIQUE)
C  X,Y    : COORDONNEES DES SOMMETS DE L'ELEMENT (GLOBALES)
C
C  SURF   : TABLEAU DE LA CONTRIBUTION DES DIFFERENTS CHARGEMENTS
C           POUR UN MODE FIXE (VALEURS AUX 3 POINTS DE GAUSS):
C
C         SURF(I,1,K) = COEFFICIENT DE FOURIER DE LA IEME CHARGE
C                       AXIALE AU KIEME POINT DE GAUSS
C         SURF(I,2,K) = COEFFICIENT DE FOURIER DE LA IEME CHARGE
C                       TANGENTIELLE AU KIEME POINT DE GAUSS
C         SURF(I,3,K) = COEFFICIENT DE FOURIER DE LA IEME CHARGE
C                       RADIALE AU KIEME POINT DE GAUSS
C         SURF(I,4,K) = COEFFICIENT DE FOURIER DU IEME MOMENT
C                       AU KIEME POINT DE  GAUSS
C         SURF(I,1,4) = 1 EFFORTS LOCAUX
C                       0 EFFORTS GLOBAUX
C
C  LSURF  : NBRE DE MOTS DU TABLEAU SURF
C  POINT  : TABLEAU DES FORCES PONCTUELLES (DIRAC)
C           IL CONDUIT A UN TABLEAU ASSOCIE A LA S.D.TAE
C  LPOINT : NBRE DE MOTS DU TABLEAU POINT
C  NDSM   : NBRE DE SECONDS MEMBRES.
C
C PARAMETRES RESULTAT:
C -------------------
C  BE  :TABLEAU DES SECONDS MEMBRES CONTENANT LA CONTRIBUTION
C       D'UN MODE DONNE DU VECTEUR FORCE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C ******************************************************************
      INTEGER M(*),NOTEL(*),NOREF(*)
      INTEGER NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LSURF,LPOINT,NBREMO,
     *          IMPRIM,IINFO,INDICV,INDICS,INDICA,INDICP,ICAL,
     *          LOPT,NDSM,I,J,K,NWW
      REAL    X(*),Y(*)
      DOUBLE PRECISION BE(NDSM,*),POINT(NDSM,*)
      DOUBLE PRECISION P,SURF(NDSM,4,4),GAUSS(3),POIDS(3),F(8),
     *          XX,YY,AL,CS,SN,EPS,C2,S2,CSN,USAL,XSI,R,AUX
C
  100 FORMAT(1X,'%%ERREUR:LE CAS ANISOTROPE N"EST PAS PROGRAMME')
C
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,ICAL,NW1,XX,YY,AL,CS,
     *                SN,C2,S2,CSN,USAL,P(12,3),NWW(928)
      DATA GAUSS/ 0.112701654434204,
     *              0.5,
     *              0.887298345565796/
      POIDS(1) = 5.D0/18.D0
      POIDS(2) = 8.D0/18.D0
      POIDS(3) = POIDS(1)
C
      IMPRIM = IINFO('I')
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      LOPT   = NOTEL(1)
      IF (LOPT.LT.0) THEN
        WRITE(IMPRIM,100)
        STOP
      ENDIF
      NMMAST = 8*NDSM*NBREMO
      NSTOC  = -1
      IF (NOCAL-1) 1,1,2
    1 NINDI = 2
      LSURF = NDSM*NBREMO*16
C           LPOINT= NDSM*NBREMO*4
      RETURN
    2 IF(INDICS.EQ.0) THEN
        XX  = DBLE(X(2))-DBLE(X(1))
        YY  = DBLE(Y(2))-DBLE(Y(1))
        AL  = DSQRT(XX*XX + YY*YY)
        CS  = -YY/AL
        SN  =  XX/AL
        EPS = 1.D-05
        IF(DABS(CS).LT.EPS) CS = 0.D0
        IF(DABS(SN).LT.EPS) SN = 0.D0
        C2  = CS*CS
        S2  = SN*SN
        CSN = CS*SN
C
        INDICS = 1
      ENDIF
C
C POLYNOMES D'INTERPOLATION
C -------------------------
      IF(ICAL.EQ.0) THEN
        USAL = 1.D0/AL
        DO 3 K = 1,3
          XSI     = GAUSS(K)
          P(1,K)  = XSI
          P(2,K)  = 1.D0-XSI
          P(3,K)  = (1.D0+2.D0*XSI)*P(2,K)*P(2,K)
          P(4,K)  = AL*XSI*P(2,K)*P(2,K)
          P(5,K)  = (3.D0-2.D0*XSI)*XSI*XSI
          P(6,K)  = AL*XSI*XSI*P(2,K)
          P(7,K)  = 6.D0*XSI*P(2,K)/AL
          P(8,K)  = (1.D0-3.D0*XSI)*P(2,K)
          P(9,K)  = (2.D0-3.D0*XSI)*XSI
          P(10,K) = 6.D0*(1.D0-2.D0*XSI)/(AL*AL)
          P(11,K) = 2.D0*(2.D0-3.D0*XSI)/AL
          P(12,K) = 2.D0*(1.D0-3.D0*XSI)/AL
    3   CONTINUE
        ICAL = 1
      ENDIF
C
C POUR UN MODE DONNE,CALCUL DES DIFFERENTS CHARGEMEMTS.
C ----------------------------------------------------
C LE VECTEUR BE (8 COMPOSANTES),EST STOCKE SOUS LA FORME STANDARD:
C                      NOEUD 1           /        NOEUD 2
C CHARGEMENTS : AXIAL,TANG,RADIAL,MOMENT   AXIAL,TANG,RADIAL,MOMENT
C
      CALL AZEROD(NDSM,8,1,BE)
C
C CONTRIBUTION SURFACIQUE
C -----------------------
      DO 4 I = 1,NDSM
        DO 5 K = 1,3
          XSI = GAUSS(K)
          R   = DBLE(X(1))+XSI*AL*SN
          R   = DABS(R)
          IF (SURF(I,1,4).GT.0) THEN
C
C             PASSAGE EN COORDONNEES GLOBALES
C             -------------------------------
            AUX         = SURF(I,1,K)
            SURF(I,1,K) = SN*SURF(I,1,K)+CS*SURF(I,3,K)
            SURF(I,3,K) = -CS*AUX+SN*SURF(I,3,K)
          ENDIF
C
          F(1) = SURF(I,1,K)*P(2,K)
          F(2) = SURF(I,2,K)*P(2,K)
          F(3) = SURF(I,3,K)*P(3,K)-SURF(I,4,K)*P(7,K)
          F(4) = SURF(I,3,K)*P(4,K)+SURF(I,4,K)*P(8,K)
          F(5) = SURF(I,1,K)*P(1,K)
          F(6) = SURF(I,2,K)*P(1,K)
          F(7) = SURF(I,3,K)*P(5,K)+SURF(I,4,K)*P(7,K)
          F(8) = -SURF(I,3,K)*P(6,K)-SURF(I,4,K)*P(9,K)
C
          DO 6 J = 1,8
            F(J)    = F(J)*R*POIDS(K)
            BE(I,J) = BE(I,J)+F(J)
    6     CONTINUE
    5   CONTINUE
        DO 7 J =1,8
          BE(I,J) = AL*BE(I,J)
    7   CONTINUE
    4 CONTINUE
C
C CONTRIBUTION PONCTUELLE
C ----------------------
      END
