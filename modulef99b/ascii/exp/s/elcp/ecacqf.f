      SUBROUTINE ECACQF(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     *                    X,Y,SUR,LSUR,NSIGMA,SIGMAE,DSIGMA)
C ***************************************************************
C BUT: CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES DE
C ---            L'ELEMENT DE COQUE SEGM_ACQF
C PARAMETRES D'ENTREE:
C -------------------
C  NOCAL  : NO D'APPEL DU SP    1:INITIALISATION DES
C                                 CARACTERISTIQUES DU TABLEAU
C                               2:CALCUL DE CE TABLEAU
C  NOTEL  : NOTEL(1) OPTION DE  >0 CAS ISOTROPE
C           TRAITEMENT          <0 CAS ANISOTROPE:NON PROGRAMME
C  NMMAST : NBRE DE MOTS DU TABLEAU
C  NTYTA  : TYPE DU TABLEAU (5:REELLE DOUBLE PRECISION)
C  NINDI  : NBRE D'INDICES (1)
C  NSTOC  : CODE DE STOCKAGE (-1:NON SYMETRIQUE)
C  X,Y    : COORDONNEES DES SOMMETS DE L'ELEMENT
C  SUR    : CAS ISOTROPE : SUR(1) = MODULE DE YOUNG
C                          SUR(2) = COEFFICIENT DE POISSON
C                          SUR(3) = EPAISSEUR
C                          SUR(4) = MODE
C           LE CAS ANISOTROPE N'EST PAS PROGRAMME
C  LSUR   : NBRE DE MOTS DU TABLEAU SUR
C
C PARAMETRES RESULTATS:
C --------------------
C NSIGMA : TABLEAU DESCRIPTIF DE SIGMAE ET DSIGMA - TYPE ENTIER-
C SIGMAE : COORDONNEES DES POINTS DE CALCUL       - TYPE REEL  -
C DSIGMA : TABLEAU DES CONTRAINTES ELEMENTAIRES ELASTIQUES (NTHELA=0)
C          CALCULEES AU POINT MILIEU    - TYPE DOUBLE PRECISION-
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C ***************************************************************
      INTEGER M(*),NOTEL(*),NSIGMA(10)
      REAL    X(*),Y(*),SIGMAE(2)
      INTEGER NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LSUR,NBREMO,LOPT,
     *          IMPRIM,IINFO,I,K,INDICV,INDICS,INDICA,INDICP,ICAL,
     *          NPS,J,NWW
      DOUBLE PRECISION BASE(8,8),B(6,8),SUR(4),C(6,6),DSIGMA(48),
     *       CNT1(6,8),CNT2(6,8),XX,YY,AL,CS,SN,EPS,C2,S2,CSN,USAL,
     *       XSI,R,P,Q(12,1)
C
  100 FORMAT(1X,'%%ERREUR:LE CAS ANISOTROPE N"EST PAS PROGRAMME')
C
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,ICAL,NW1,XX,YY,AL,CS,
     *                SN,C2,S2,CSN,USAL,P(12,3),NWW(928)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
C NBRE DE POINTS DE CALCUL DES CONTRAINTES
C ----------------------------------------
      NPS    = 1
C
      NMMAST = 12+48*NBREMO
      NSTOC  = -1
      LOPT   = NOTEL(1)
      IF (NOCAL.EQ.1) THEN
        NINDI = 1
        IF (LOPT.LT.0) THEN
          IMPRIM = IINFO('I')
          WRITE(IMPRIM,100)
          STOP
        ENDIF
        LSUR  = 4*NBREMO
        RETURN
      ENDIF
      IF(INDICS.EQ.0) THEN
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
        INDICS = 1
      ENDIF
C
C MATRICE DE CHANGEMENT DE REPERE (GLOBAL > LOCAL)
C ------------------------------------------------
      CALL AZEROD(8,8,1,BASE)
      BASE(1,1) = SN
      BASE(1,3) =-CS
      BASE(2,2) = 1.D0
      BASE(3,1) = CS
      BASE(3,3) = SN
      BASE(4,4) = 1.D0
      BASE(5,5) = SN
      BASE(5,7) =-CS
      BASE(6,6) = 1.D0
      BASE(7,5) = CS
      BASE(7,7) = SN
      BASE(8,8) = 1.D0
C
C MATRICE RELIANT DEFORMATIONS & CONTRAINTES
C ------------------------------------------
      CALL AZEROD(6,6,1,C)
      C(1,1)  = SUR(1)*SUR(3)/(1.D0-SUR(2)*SUR(2))
      C(1,2)  = SUR(2)*C(1,1)
      C(2,1)  = C(1,2)
      C(2,2)  = C(1,1)
      C(3,3)  = (1.D0-SUR(2))*C(1,1)/2.D0
      C(4,4)  = C(1,1)*SUR(3)*SUR(3)/12.D0
      C(4,5)  = SUR(2)*C(4,4)
      C(5,4)  = C(4,5)
      C(5,5)  = C(4,4)
      C(6,6)  = C(4,4)*(1.D0-SUR(2))
C
C POLYNOMES D'INTERPOLATION AU POINT MILIEU
C -----------------------------------------
      USAL = 1.D0/AL
      DO 1 K = 1,NPS
        XSI     = 0.5D+00
        Q(1,K)  = XSI
        Q(2,K)  = 1.D0-XSI
        Q(3,K)  = (1.D0+2.D0*XSI)*Q(2,K)*Q(2,K)
        Q(4,K)  = AL*XSI*Q(2,K)*Q(2,K)
        Q(5,K)  = (3.D0-2.D0*XSI)*XSI*XSI
        Q(6,K)  = AL*XSI*XSI*Q(2,K)
        Q(7,K)  = 6.D0*XSI*Q(2,K)/AL
        Q(8,K)  = (1.D0-3.D0*XSI)*Q(2,K)
        Q(9,K)  = (2.D0-3.D0*XSI)*XSI
        Q(10,K) = 6.D0*(1.D0-2.D0*XSI)/(AL*AL)
        Q(11,K) = 2.D0*(2.D0-3.D0*XSI)/AL
        Q(12,K) = 2.D0*(1.D0-3.D0*XSI)/AL
    1 CONTINUE
C
C LE PREMIER TABLEAU
C ------------------
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 12
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = NPS
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 6
      NSIGMA(9) = 8
      NSIGMA(10)= 0
C
      CALL AZEROD(6,8,1,B)
      DO 4 K = 1,NPS
        XSI = 0.5D+00
        R   = DBLE(X(1)+XSI*AL*SN)
        R   = DABS(R)
C
C LE TABLEAU SIGMAE DES COORDONNEES
C DU POINT DE CALCUL (POINT MILIEU)
C ---------------------------------
        SIGMAE(2*(K-1)+1) = (X(1)+X(2))/2.
        SIGMAE(2*(K-1)+2) = (Y(1)+Y(2))/2.
C
C LA MATRICE [B] RELIANT DEFORMATIONS ET DEPLACEMENTS NODAUX :
C MATRICE(8X8) CALCULEE POUR UN MODE FIXE ET AU POINT MILIEU.
C -----------------------------------------------------------
C 1ERE COLONNE
        B(1,1) = -USAL
        B(2,1) = SN*Q(2,K)/R
        B(3,1) = -SUR(4)*Q(2,K)/R
C
C 2EME COLONNE
        B(2,2) = -B(3,1)
        B(3,2) = -USAL-SN*Q(2,K)/R
        B(5,2) = -SUR(4)*CS*Q(2,K)/(R*R)
        B(6,2) = -1.D0*(CSN*Q(2,K)/R+CS/AL)/R
C
C 3EME COLONNE
        B(2,3) = CS*Q(3,K)/R
        B(4,3) = -Q(10,K)
        B(5,3) = -(SUR(4)*SUR(4)*Q(3,K)/R+SN*Q(7,K))/R
        B(6,3) = -1.D0*SUR(4)*(SN*Q(3,K)/R+Q(7,K))/R
C
C 4EME COLONNE
        B(2,4) = CS*Q(4,K)/R
        B(4,4) = -Q(11,K)
        B(5,4) = (SN*Q(8,K)-SUR(4)*SUR(4)*Q(4,K)/R)/R
        B(6,4) = 1.D0*SUR(4)*(Q(8,K)-SN*Q(4,K)/R)/R
C
C 5EME COLONNE
        B(1,5) = USAL
        B(2,5) = SN*Q(1,K)/R
        B(3,5) = -SUR(4)*Q(1,K)/R
C
C 6EME COLONNE
        B(2,6) = -B(3,5)
        B(3,6) = USAL-SN*Q(1,K)/R
        B(5,6) = -SUR(4)*CS*Q(1,K)/(R*R)
        B(6,6) = 1.D0*(CS*USAL-CSN*Q(1,K)/R)/R
C
C 7EME COLONNE
        B(2,7) = CS*Q(5,K)/R
        B(4,7) = Q(10,K)
        B(5,7) = (SN*Q(7,K)-SUR(4)*SUR(4)*Q(5,K)/R)/R
        B(6,7) = 1.D0*SUR(4)*(Q(7,K)-SN*Q(5,K)/R)/R
C
C 8EME COLONNE
        B(2,8) = -CS*Q(6,K)/R
        B(4,8) = -Q(12,K)
        B(5,8) = (SUR(4)*SUR(4)*Q(6,K)/R-SN*Q(9,K))/R
        B(6,8) = -1.D0*SUR(4)*(Q(9,K)-SN*Q(6,K)/R)/R
C
C MATRICE [C][B] RELIANT CONTRAINTES ET DEPLACEMENTS (6X8)
C --------------------------------------------------------
        CALL AB0D(6,6,8,C,B,CNT1)
C
C PASSAGE DANS LE REPERE GLOBAL
C -----------------------------
        CALL AB0D(6,8,8,CNT1,BASE,CNT2)
C
        DO 3 J=1,8
          DO 2 I=1,6
            DSIGMA(6*(J-1)+I) = CNT2(I,J)
    2     CONTINUE
    3   CONTINUE
    4 CONTINUE
      END
