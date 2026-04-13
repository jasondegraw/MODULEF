        SUBROUTINE ERACQF(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     *                    X,Y,SUR,LSUR,AE)
C ***************************************************************
C BUT: CALCUL DE LA MATRICE DE RIGIDITE POUR L'ELEMENT
C ---               DE COQUE SEGM_ACQF
C PARAMETRES D'ENTREE:
C -------------------
C  NOCAL  : NO D'APPEL DU SP    1:INITIALISATION DES
C                            CARACTERISTIQUES DE LA MATRICE
C                          2:CALCUL DE CETTE MATRICE
C  NOTEL  : NOTEL(1)            >0 CAS ISOTROPE
C                               <0 CAS ANISOTROPE:NON PROGRAMME
C  NMMAST : NBRE DE MOTS DE LA MATRICE
C  NTYTA  : TYPE DE LA MATRICE (5:REELLE DOUBLE PRECISION)
C  NINDI  : NBRE D'INDICES (1)
C  NSTOC  : CODE DE STOCKAGE (ICI=1:SYMETRIQUE)
C  X,Y    : COORDONNEES DES SOMMETS DE L'ELEMENT
C  SUR    : CAS ISOTROPE : SUR(1) = MODULE DE YOUNG
C                          SUR(2) = COEFFICIENT DE POISSON
C                     SUR(3) = EPAISSEUR
C                        SUR(4) = MODE
C           LE CAS ANISOTROPE N'EST PAS PROGRAMME
C  LSUR   : NBRE DE MOTS DU TABLEAU SUR
C
C PARAMETRES DE SORTIE:
C -------------------
C  AE  : MATRICE DE RIGIDITE DE L'ELEMENT. SEULE LA PARTIE
C        SUPERIEURE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C        EST STOCKEE. A(N,N) DONNE A(N*(N+1)/2).
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C ***************************************************************
        INTEGER M(*),NOTEL(*)
        REAL    X(*),Y(*)
        DOUBLE PRECISION  AE(*)
        INTEGER NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LSUR,NBREMO,LOPT,
     *          IMPRIM,IINFO,I,K,INDICV,INDICS,INDICA,INDICP,ICAL,
     *          NWW
        DOUBLE PRECISION  BASE(8,8),RIGID(36),B(6,8),TBCB(36),SUR(4),
     *         GAUSS(3),POIDS(3),XX,YY,AL,CS,SN,EPS,C2,S2,CSN,USAL,
     *         XSI,R,P,C(21)
C
100     FORMAT(1X,'%%ERREUR:LE CAS ANISOTROPE N"EST PAS PROGRAMME')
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
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
        NMMAST = 36*NBREMO
        NSTOC  = 1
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
           CALL AZEROD(21,1,1,C)
           C(1)  = SUR(1)*SUR(3)/(1.D0-SUR(2)*SUR(2))
           C(2)  = SUR(2)*C(1)
           C(3)  = C(1)
           C(6)  = (1.D0-SUR(2))*C(1)/2.D0
           C(10) = C(1)*SUR(3)*SUR(3)/12.D0
           C(14) = SUR(2)*C(10)
           C(15) = C(10)
           C(21) = C(10)*(1.D0-SUR(2))
C
           INDICS = 1
        ENDIF
C
C POLYNOMES D'INTERPOLATION
C -------------------------
        IF(ICAL.EQ.0) THEN
           USAL = 1.D0/AL
           DO 1 K = 1,3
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
1          CONTINUE
           ICAL = 1
        ENDIF
C
C MATRICE DE RIGIDITE(8X8): RIGID(36) POUR UN MODE DONNE
C ------------------------------------------------------
        CALL AZEROD(6,8,1,B)
        CALL AZEROD(36,1,1,RIGID)
        DO 3 K = 1,3
           XSI = GAUSS(K)
           R   = DBLE(X(1)+XSI*AL*SN)
           R   = DABS(R)
C
C 1ERE COLONNE
           B(1,1) = -USAL
           B(2,1) = SN*P(2,K)/R
           B(3,1) = -SUR(4)*P(2,K)/R
C
C 2EME COLONNE
           B(2,2) = -B(3,1)
           B(3,2) = -USAL-SN*P(2,K)/R
           B(5,2) = -SUR(4)*CS*P(2,K)/(R*R)
           B(6,2) = -1.D0*(CSN*P(2,K)/R+CS/AL)/R
C
C 3EME COLONNE
           B(2,3) = CS*P(3,K)/R
           B(4,3) = -P(10,K)
           B(5,3) = -(SUR(4)*SUR(4)*P(3,K)/R+SN*P(7,K))/R
           B(6,3) = -1.D0*SUR(4)*(SN*P(3,K)/R+P(7,K))/R
C
C 4EME COLONNE
           B(2,4) = CS*P(4,K)/R
           B(4,4) = -P(11,K)
           B(5,4) = (SN*P(8,K)-SUR(4)*SUR(4)*P(4,K)/R)/R
           B(6,4) = 1.D0*SUR(4)*(P(8,K)-SN*P(4,K)/R)/R
C
C 5EME COLONNE
           B(1,5) = USAL
           B(2,5) = SN*P(1,K)/R
           B(3,5) = -SUR(4)*P(1,K)/R
C
C 6EME COLONNE
           B(2,6) = -B(3,5)
           B(3,6) = USAL-SN*P(1,K)/R
           B(5,6) = -SUR(4)*CS*P(1,K)/(R*R)
           B(6,6) = 1.D0*(CS*USAL-CSN*P(1,K)/R)/R
C
C 7EME COLONNE
           B(2,7) = CS*P(5,K)/R
           B(4,7) = P(10,K)
           B(5,7) = (SN*P(7,K)-SUR(4)*SUR(4)*P(5,K)/R)/R
           B(6,7) = 1.D0*SUR(4)*(P(7,K)-SN*P(5,K)/R)/R
C
C 8EME COLONNE
           B(2,8) = -CS*P(6,K)/R
           B(4,8) = -P(12,K)
           B(5,8) = (SUR(4)*SUR(4)*P(6,K)/R-SN*P(9,K))/R
           B(6,8) = -1.D0*SUR(4)*(P(9,K)-SN*P(6,K)/R)/R
C
           CALL TABA0D(8,6,B,C,TBCB)
           DO 2 I = 1,36
              RIGID(I) = RIGID(I)+POIDS(K)*TBCB(I)*R
2          CONTINUE
3       CONTINUE
C
C PASSAGE DANS LE REPERE GLOBAL
C -----------------------------
        CALL TABA0D(8,8,BASE,RIGID,AE)
C
        DO 4 I = 1,36
           AE(I) = AL*AE(I)
4       CONTINUE
        END
