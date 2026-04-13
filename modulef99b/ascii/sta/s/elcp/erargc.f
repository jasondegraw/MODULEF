      SUBROUTINE ERARGC(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURFAC,LSURFA,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT
C  ---     DE COQUE TRIA-ARGC (ARGYRIS-BERNADOU).
C  PARAMETRES D'ENTREE  :
C  -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE RIGIDITE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5  :REELLE DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAC  : SURFAC(1) = MODULE DE YOUNG
C            SURFAC(2) = COEFFICIENT DE POISSON
C  LSURFA  : NBRE DE MOTS DU TABLEAU SURFAC
C  X , Y   : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C  PARAMETRE DE SORTIE  :
C  -------------------
C  AE    : MATRICE DE RIGIDITE DE L'ELEMENT.SEULE LA PARTIE SUPERIEURE
C          DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA SEPTEMBRE 1982
C ....................................................................
      DOUBLE PRECISION SURFAC,AE,X21,X31,Y21,Y31,DELTA,BG,CB,POIDS,
     +       TDA,DL,YOUNG,POISON,PHI,XI,YI,RA,ACON,BMIX,PVEC,GLAM,GM,
     +       AIJ,A1(6),A2(3,3),A3(6),A4(3,6),A5(3,6),A6(21),AN1(231),
     +       AN2(21,21),AN3(231),AN4(21,21),AN5(21,21),AN6(231),
     +       BLOC1(21,21),BLOC2(21,21),BLOC3(21,21),BLOC4(21,21),
     +       BLOC5(21,21),BLOC6(21,21),AUX(21,21),ACOV(3),BCOV(3),
     +       D1(15,15)
      DIMENSION X(3),Y(3),AE(*),SURFAC(2),NPERMU(63)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
      COMMON/GEODIF/CB(3,16),POIDS(16),DL(21,6,16),PHI(3,11,16),RA(16),
     +              ACON(3,16),BMIX(4,16),PVEC(3,16),GLAM(4,12,16),
     +              GM(4,12,16),INDEP
      DATA NPERMU/1,2,3,4,5,6, 19,20,21,22,23,24, 37,38,39,40,41,42,
     +            55,58,61,       7,8,9,10,11,12, 25,26,27,28,29,30,
     +            43,44,45,46,47,48, 56,59,62,    13,14,15,16,17,18,
     +            31,32,33,34,35,36, 49,50,51,52,53,54, 57,60,63   /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 2016*NBREMO 
      NSTOC  = 1
      IF(NOCAL-1)1,1,2
    1 NINDI  = 1
      LSURFA = 2*NBREMO
      RETURN
    2 IF(INDS)3,3,5
C
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21*Y31-X31*Y21
C  CALCUL DE TRANSPOSEE DE [D]*[A] ARGYRIS-BERNADOU (CF. 3.1.22)
C    '     '     '       ' [BG]                     (CF. 3.1.22)
      CALL CADAGA(X,Y,1,D1)
C
C  REMPLIR LE COMMON GEODIF.(GEOMETRIE DIFFERENTIELLE).
C      BOUCLE SUR LES NOEUDS D'INTEGRATION.
          INDEP    = 0
          DO 4 IN  = 1,16
C      ON RECUPERE LE POIDS ET LES COORDONNEES BARYC. DU IN-EME NOEUD
          CALL INTE16(CB(1,IN),POIDS(IN),IN)
          POIDS(IN) = .5D0 * POIDS(IN) * ABS(DELTA)
C      LAMBDA ET SES DERIVEES [ L ; DXL ; DYL ; DXXL ; DXYL ; DYYL ]
          CALL CADLAM(CB(1,IN),DL(1,1,IN),D1,4)
C      ON RECUPERE LA CARTE
          IF(INDEP.EQ.1) GO TO 4
          XI  = CB(1,IN) * X(1) + CB(2,IN) * X(2) + CB(3,IN) * X(3)
          YI  = CB(1,IN) * Y(1) + CB(2,IN) * Y(2) + CB(3,IN) * Y(3)
          CALL CARTFI(XI,YI,PHI(1,1,IN),INDEP)
C
C      APPEL CALGEO GEOMETRIE DIFFERENTIELLE
          CALL CALGEO(PHI(1,1,IN),RA(IN),ACON(1,IN),BMIX(1,IN),
     +                PVEC(1,IN),GLAM(1,1,IN),GM(1,1,IN),ACOV,BCOV)
    4     CONTINUE
      INDS   = 2
C
    5 CONTINUE
C
C    BOUCLE SUR LES NOEUDS D INTEGRATION
C
      DO 15 IN = 1,16
C
C  CALCUL DE [ AIJ ]  .(CF. 1.5.10)  EN 6 BLOCS .
C                12*12
      CALL CADAIJ(SURFAC,GLAM(1,1,IN),GM(1,1,IN),POIDS(IN),
     +            PHI(1,11,IN),RA(IN),A1,A2,A3,A4,A5,A6)
C
C  CALCUL EN 6 BLOCS DU [NOYAU] DE LA MATRICE ELEMENTAIRE (CF. 3.2.10)
C                           63*63
C        BLOC 1  [ AN1 ] = [ AN1 ] + [ DL ] * [ A1 ] * TRANSP[ DL ]
C                      S         S      21*3       S             3*21
           CALL ABTAXD(21,3,DL(1,1,IN),A1,AN1,AUX,IN)
C        BLOC 2  [ AN2 ] = [ AN2 ] + [ DL ] * [ A2 ] * TRANSP[ DL ]
C                    21*21     21*21    21*3      3*3            3*21
           CALL ABTAWD(21,3,DL(1,1,IN),A2,AN2,AUX,IN)
C        BLOC 3  [ AN3 ] = [ AN3 ] + [ DL ] * [ A3 ] * TRANSP[ DL ]
C                      S         S      21*3       S             3*21
           CALL ABTAXD(21,3,DL(1,1,IN),A3,AN3,AUX,IN)
C        BLOC 4 ( AUX = DL(21,3) * A4(3,6) ;
C                 AN4(N) = AN4(N) + AUX * TRANS( DL(21,6) )  )
           CALL AB0D(21,3,6,DL(1,1,IN),A4,AUX)
      IF (IN .EQ. 1) THEN
           CALL ATB0D(21,6,21,AUX,DL(1,1,IN),AN4)
      ELSE
           CALL ATB1D(21,6,21,AUX,DL(1,1,IN),AN4)
      END IF
C        BLOC 5 ( AUX = DL(21,3) * A5(3,6) ;
C                 AN5(N) = AN5(N) + AUX(21,6) * TRANS( DL(21,6) )  )
           CALL AB0D(21,3,6,DL(1,1,IN),A5,AUX)
      IF (IN .EQ. 1) THEN
           CALL ATB0D(21,6,21,AUX,DL(1,1,IN),AN5)
      ELSE
           CALL ATB1D(21,6,21,AUX,DL(1,1,IN),AN5)
      END IF
C        BLOC 6  [ AN6 ] = [ AN6 ] + [ DL ] * [ A6 ] * TRANSP[ DL ]
C                      S         S      21*6       S             6*21
           CALL ABTAXD(21,6,DL(1,1,IN),A6,AN6,AUX,IN)
C
   15 CONTINUE
C
C  CALCUL DE LA MATRICE [63*63] DE RIGIDITE ELEMENTAIRE EN 6 BLOCS.
C
C        BLOC 1 ( BLOC1(N) = 0 + TRANSP(TDA) * AN1(S) * TDA )
            CALL TABAZD(21,21,TDA,AN1,BLOC1,AUX,1)
C        BLOC 2 ( BLOC2(N) = 0 + TRANSP(TDA) * AN2(N) * TDA )
            CALL TABAWD(21,21,TDA,AN2,BLOC2,AUX,1)
C        BLOC 3 ( BLOC3(N) = 0 + TRANSP(TDA) * AN3(S) * TDA )
            CALL TABAZD(21,21,TDA,AN3,BLOC3,AUX,1)
C        BLOC 4 ( BLOC4(N) = 0 + TRANSP(TDA) * AN4(N) * TDA )
            CALL TABAWD(21,21,TDA,AN4,BLOC4,AUX,1)
C        BLOC 5 ( BLOC5(N) = 0 + TRANSP(TDA) * AN5(N) * TDA )
            CALL TABAWD(21,21,TDA,AN5,BLOC5,AUX,1)
C        BLOC 6 ( BLOC6(N) = 0 + TRANSP(TDA) * AN6(S) * TDA )
            CALL TABAZD(21,21,TDA,AN6,BLOC6,AUX,1)
C  RANGEMENT PAR INC. VARIATIONNELLES ==> RANGEMENT PAR NOEUD ( D.L.)
           DO 18 I = 1,21
           I1      = NPERMU(I)
           I2      = NPERMU(I+21)
           I3      = NPERMU(I+42)
             JJ      = I
             DO 16 J = JJ,21
             J1      = NPERMU(J)
             J2      = NPERMU(J+21)
             J3      = NPERMU(J+42)
C        BLOC 1 ( I1 ET J1 )
             K1      = ( J1 * (J1-1) ) / 2 + I1
             AE(K1)  = BLOC1(I,J)
C        BLOC 3 ( I2 ET J2 )
             K1      = ( J2 * (J2-1) ) / 2 + I2
             AE(K1)  = BLOC3(I,J)
C        BLOC 6 ( I3 ET J3 )
             K1      = ( J3 * (J3-1) ) / 2 + I3
             AE(K1)  = BLOC6(I,J)
   16    CONTINUE
           DO 17 J = 1,21
C           J1      = NPERMU(J)     OPTIM
           J2      = NPERMU(J+21)
           J3      = NPERMU(J+42)
C        BLOC 2 ( I1 ET J2 )
             JJ1    = MAX(I1,J2)
             II1    = MIN(I1,J2)
             K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
             AE(K1) = BLOC2(I,J)
C        BLOC 4 ( I1 ET J3 )
             JJ1    = MAX(I1,J3)
             II1    = MIN(I1,J3)
             K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
             AE(K1) = BLOC4(I,J)
C        BLOC 5 ( I2 ET J3 )
             JJ1    = MAX(I2,J3)
             II1    = MIN(I2,J3)
             K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
             AE(K1) = BLOC5(I,J)
   17    CONTINUE
   18 CONTINUE
      END
