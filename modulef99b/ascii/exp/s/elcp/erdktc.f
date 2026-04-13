      SUBROUTINE ERDKTC(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     &                  X,Y,SURFAC,LSURFA,NOTEL,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. ERDKTC
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L'ELEMENT DE COQUE 
C ---   'TRIA DKTC'
C
C PARAMETRES D'ENTREE :
C -------------------
C  NOCAL  : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                DE LA MATRICE DE RIGIDITE
C                             2: CALCUL DE CETTE MATRICE
C  NMMAST : NBRE DE MOTS DE LA MATRICE
C  NSTOC  : CODE DE STOCKAGE (1 SYMMETRIQUE) 
C  NTYTA  : TYPE DE LA MATRICE (5 : REELLE DOUBLE PRECISION)
C  NINDI  : NOMBRE D'INDICES (1)
C  SURFAC : SURFAC(1) = MODULE DE YOUNG
C           SURFAC(2) = COEFFICIENT DE POISSON
C  LSURFA : NBRE DE MOTS DU TABLEAU SURFAC
C  NOTEL =  3 : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DEGRE 2
C  NOTEL =  6 : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DEGRE 4
C  NOTEL = 12 : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DEGRE 6
C  X      : ABSCISSE DES SOMMETS DE L'ELEMENT
C  Y      : ORDONNEE DES SOMMETS DE L'ELEMENT
C
C PARAMETRE DE SORTIE :
C -------------------
C  AE     : MATRICE DE RIGIDITE DE L'ELEMENT.SEULE LA PARTIE
C           SUPERIEURE DE HAUT EN BAS ET DE LA GAUCHE VERS LA
C           DROITE EST STOCKEE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C 
      DOUBLE PRECISION  AE,SURFAC,X21,X31,Y21,Y31,DELTA,BG,DA2,DKV1,
     &       DKV2,DKV3,CB,POIDS,DLAM2,DLAM3,PHI,RA,ACON,BMIX,PVEC,
     &       GLAM,GM,ACOV(3,12),BCOV(3,12),DABS,XI,YI,A1(6),A2(3,3),
     &       A3(6),A4(3),A5(3),A6(1),A7(3,3),A8(3,3),A9(3),A10(6),
     &       A11(3,3),A12(3,3),A13(3),A14(3,3),A15(6),AN1(21),
     &       AN2(6,6),AN3(21),AN4(6,10),AN5(6,10),AN6(55),AN7(6,6),
     &       AN8(6,6),AN9(10,6),AN10(21),AN11(6,6),AN12(6,6),
     &       AN13(10,6),AN14(6,6),AN15(21),AUX(10,22),ANN4(6,22),
     &       ANN5(6,22),ANN6(253),ZID(6,6),X1(6,6),Y1(6,22),X2(6,6),
     &       X3(6,6),Y2(6,22),Y3(6,22),Y4(6,22),Z1(6,9),Z2(6,9),
     &       BLOC1(6,6),BLOC2(6,6),BLOC3(6,6),BLOC4(6,9),BLOC5(6,9),
     &       BLOC6(9,9)
      DIMENSION X(3),Y(3),AE(*),SURFAC(2),NPERMU(21)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     &              BG(2,3),DA2(6,6),DKV1(6,22),DKV2(6,22),
     &              DKV3(9,22),NWW(2)
      COMMON/GEODI1/CB(3,12),POIDS(12),DLAM2(6,3,12),DLAM3(10,12),
     &              PHI(3,11,12),RA(12),ACON(3,12),BMIX(4,12),
     &              PVEC(3,12),GLAM(4,13,12),GM(4,13,12)
      DATA NPERMU/1,6,11,18,20,16,2,7,12,19,21,17,3,8,13,4,9,14,5,10,15/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C      NMMAST = 462
      NMMAST = 231*NBREMO
      NSTOC  = 1
C
      IF(NOCAL-1) 1, 1, 2
    1 NINDI  = 1
      LSURFA = 2*NBREMO
      RETURN
C
    2 IF(INDS) 3, 3, 4
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21 * Y31 - X31 * Y21
C
C     ON RECUPERE LA MATRICE  ^ B ^
C                               21*34
      CALL CDBIJC(X,Y)
C
C     REMPLIR LE COMMON GEODIF.(GEOMETRIE DIFFERENTIELLE)
C     BOUCLE SUR LES NOEUDS D'INTEGRATION
C
      NOP   = 0
C
      DO 5 IN = 1, NOTEL
C
C     ON RECUPERE LE POIDS ET LES COORDONNEES BARYC. DU IN-EME NOEUD
C
        IF(NOTEL-6) 6, 7, 8
    6   CALL INTEG3(CB(1,IN),POIDS(IN),IN)
        GO TO 9
    7   CALL INTEG6(CB(1,IN),POIDS(IN),IN)
        GO TO 9
    8   CALL INTEG2(CB(1,IN),POIDS(IN),IN)
C
    9   POIDS(IN) = .5D0 * POIDS(IN) * ABS(DELTA)
C
C       ON RECUPERE LA MATRICE  ^ LAMBD ^   PAR BLOCS :
C                                     34*13
C         ^ DLAM2 ^  ,  ^ DLAM3 ^
C                6*3          10*1
C
        CALL CDLAMC(CB(1,IN),DLAM2(1,1,IN),DLAM3(1,IN))
C
C       ON RECUPERE LA CARTE
C
        XI  = CB(1,IN) * X(1) + CB(2,IN) * X(2) + CB(3,IN) * X(3)
        YI  = CB(1,IN) * Y(1) + CB(2,IN) * Y(2) + CB(3,IN) * Y(3)
        CALL CARTFI(XI,YI,PHI(1,1,IN),NOP)
C
C       ON RECUPERE LA GEOMETRIE DIFFERENTIELLE
C
        CALL CALGEC(PHI(1,1,IN),RA(IN),ACON(1,IN),BMIX(1,IN),
     &              PVEC(1,IN),GLAM(1,1,IN),GM(1,1,IN),ACOV,BCOV,NOP)
    5 CONTINUE
C
      INDS = 2
C
    4 CONTINUE
C
C     BOUCLE SUR LES NOEUDS D'INTEGRATION
C
CPP PLUS 94
      IF (NOTEL .NE. 3 .AND. NOTEL .NE. 6 .AND. NOTEL .NE. 12) THEN
         NOTEL = 3
      ENDIF
CPP FIN PLUS 94
      DO 15 IN = 1, NOTEL
C
C     CALCUL DE  ^ AIJ ^  EN 15 BLOCS
C                    13*13
C
      CALL CDAIJC(SURFAC,GLAM(1,1,IN),GM(1,1,IN),POIDS(IN),
     &            PHI(1,11,IN),RA(IN),A1,A2,A3,A4,A5,A6,A7,
     &            A8,A9,A10,A11,A12,A13,A14,A15)
C
C     CALCUL EN 15 BLOCS DU ^ NOYAU ^ DE LA MATRICE ELEMENTAIRE
C                                 34*34
C                                                         T
C        BLOC 1  ^ AN1 ^ = ^ AN1 ^ + ^ DLAM2 ^ * ^ A1 ^ *  ^ DLAM2 ^
C                      S         S          6*3       S           3*6
           CALL ABTAXD(6,3,DLAM2(1,1,IN),A1,AN1,AUX,IN)
C
C                                                         T
C        BLOC 2  ^ AN2 ^ = ^ AN2 ^ + ^ DLAM2 ^ * ^ A2 ^ *  ^ DLAM2 ^
C                     6*6       6*6         6*3      3*3          3*6
           CALL ABTAWD(6,3,DLAM2(1,1,IN),A2,AN2,AUX,IN)
C
C                                                         T
C        BLOC 3  ^ AN3 ^ = ^ AN3 ^ + ^ DLAM2 ^ * ^ A3 ^ *  ^ DLAM2 ^
C                      S         S          6*3       S           3*6
           CALL ABTAXD(6,3,DLAM2(1,1,IN),A3,AN3,AUX,IN)
C
C
C        BLOC 4  ( ^ AUX ^ = ^ DLAM2 ^ * ^ A4 ^
C                       6*1         6*3      3*1
C                                                T
C                  ^ AN4 ^ = ^ AN4 ^ + ^ AUX ^ *  ^ DLAM3 ^  )
C                       6*10      6*10      6*1          1*10
           CALL AB0D(6,3,1,DLAM2(1,1,IN),A4,AUX)
      IF (IN  .EQ.  1) THEN
           CALL ATB0D(6,1,10,AUX,DLAM3(1,IN),AN4)
      ELSE
           CALL ATB1D(6,1,10,AUX,DLAM3(1,IN),AN4)
      END IF
C
C
C        BLOC 5  ( ^ AUX ^ = ^ DLAM2 ^ * ^ A5 ^
C                       6*1         6*3      3*1
C                                                T
C                  ^ AN5 ^ = ^ AN5 ^ + ^ AUX ^ *  ^ DLAM3 ^  )
C                       6*10      6*10      6*1          1*10
           CALL AB0D(6,3,1,DLAM2(1,1,IN),A5,AUX)
      IF (IN  .EQ.  1) THEN
           CALL ATB0D(6,1,10,AUX,DLAM3(1,IN),AN5)
      ELSE
           CALL ATB1D(6,1,10,AUX,DLAM3(1,IN),AN5)
      END IF
C
C                                                         T
C        BLOC 6  ^ AN6 ^ = ^ AN6 ^ + ^ DLAM3 ^ * ^ A6 ^ *  ^ DLAM3 ^
C                      S         S         10*1       S           1*10
           CALL ABTAXD(10,1,DLAM3(1,IN),A6,AN6,AUX,IN)
C
C                                                         T
C        BLOC 7  ^ AN7 ^ = ^ AN7 ^ + ^ DLAM2 ^ * ^ A7 ^ *  ^ DLAM2 ^
C                     6*6       6*6         6*3      3*3          3*6
           CALL ABTAWD(6,3,DLAM2(1,1,IN),A7,AN7,AUX,IN)
C
C                                                         T
C        BLOC 8  ^ AN8 ^ = ^ AN8 ^ + ^ DLAM2 ^ * ^ A8 ^ *  ^ DLAM2 ^
C                     6*6       6*6         6*3      3*3          3*6
           CALL ABTAWD(6,3,DLAM2(1,1,IN),A8,AN8,AUX,IN)
C
C
C        BLOC 9  ( ^ AUX ^ = ^ DLAM3 ^ * ^ A9 ^
C                      10*3        10*1      1*3
C                                                T
C                  ^ AN9 ^ = ^ AN9 ^ + ^ AUX ^ *  ^ DLAM2 ^ )
C                      10*6      10*6      10*3          3*6
           CALL AB0D(10,1,3,DLAM3(1,IN),A9,AUX)
      IF (IN .EQ. 1) THEN
           CALL ATB0D(10,3,6,AUX,DLAM2(1,1,IN),AN9)
      ELSE
           CALL ATB1D(10,3,6,AUX,DLAM2(1,1,IN),AN9)
      END IF
C
C                                                            T
C        BLOC 10  ^ AN10 ^ = ^ AN10 ^ + ^ DLAM2 ^ * ^ A10 ^ * ^ DLAM2 ^
C                        S          S          6*3        S          3*6
           CALL ABTAXD(6,3,DLAM2(1,1,IN),A10,AN10,AUX,IN)
C
C                                                            T
C        BLOC 11  ^ AN11 ^ = ^ AN11 ^ + ^ DLAM2 ^ * ^ A11 ^ * ^ DLAM2 ^
C                       6*6        6*6         6*3       3*3         3*6
           CALL ABTAWD(6,3,DLAM2(1,1,IN),A11,AN11,AUX,IN)
C
C                                                            T
C        BLOC 12  ^ AN12 ^ = ^ AN12 ^ + ^ DLAM2 ^ * ^ A12 ^ * ^ DLAM2 ^
C                       6*6        6*6         6*3       3*3         3*6
           CALL ABTAWD(6,3,DLAM2(1,1,IN),A12,AN12,AUX,IN)
C
C
C        BLOC 13  ( ^ AUX ^ = ^ DLAM3 ^ * ^ A13 ^
C                       10*3        10*1       1*3
C                                                   T
C                   ^ AN13 ^ = ^ AN13 ^ + ^ AUX ^ *  ^ DLAM2 ^ )
C                        10*6       10*6      10*3          3*6
           CALL AB0D(10,1,3,DLAM3(1,IN),A13,AUX)
      IF (IN .EQ. 1) THEN
           CALL ATB0D(10,3,6,AUX,DLAM2(1,1,IN),AN13)
      ELSE
           CALL ATB1D(10,3,6,AUX,DLAM2(1,1,IN),AN13)
      END IF
C
C                                                            T
C        BLOC 14  ^ AN14 ^ = ^ AN14 ^ + ^ DLAM2 ^ * ^ A14 ^ * ^ DLAM2 ^
C                       6*6        6*6         6*3       3*3         3*6
            CALL ABTAWD(6,3,DLAM2(1,1,IN),A14,AN14,AUX,IN)
C
C                                                            T
C        BLOC 15  ^ AN15 ^ = ^ AN15 ^ + ^ DLAM2 ^ * ^ A15 ^ * ^ DLAM2 ^
C                        S          S          6*3        S          3*6
            CALL ABTAXD(6,3,DLAM2(1,1,IN),A15,AN15,AUX,IN)

   15 CONTINUE
C
C     CALCUL EN 6 BLOCS DU ^ NOYAU ^ DE LA MATRICE ELEMENTAIRE
C                                34*34
C
C           ^ AN1 ^ , ^ AN2 ^ , ^ AN3 ^  NE CHANGENT PAS
C                6*6       6*6       6*6
C
C           ^ ANN4 ^  = ^ AN4 , AN7 , AN11 ^
C                 6*22
C
C           ^ ANN5 ^  = ^ AN5 , AN8 , AN12 ^
C                 6*22
C
      DO  20  I = 1, 6
      DO  21  J = 1, 10
      ANN4(I,J) = AN4(I,J)
      ANN5(I,J) = AN5(I,J)
   21 CONTINUE
      DO  22  J = 1, 6
      ANN4(I,J+10) = AN7(I,J)
      ANN5(I,J+10) = AN8(I,J)
      ANN4(I,J+16) = AN11(I,J)
      ANN5(I,J+16) = AN12(I,J)
   22 CONTINUE
   20 CONTINUE
C
C                  ^  AN6   AN9   AN13  ^  SEULE LA PARTIE SUPERIEURE
C                  ^ T                  ^  DE HAUT EN BAS ET DE LA
C     ^ ANN6 ^   = ^  AN9   AN10  AN14  ^  GAUCHE VERS LA DROITE EST
C          22*22   ^ T     T            ^  STOCKEE.
C                  ^  AN13  AN14  AN15  ^
C
      DO  23  I = 1, 22
      J1 = I
      DO  24  J = J1, 22
      IJ = J*(J-1)/2+I
      IF (I .GE. 11) GO TO 25
        IF (J .LE. 10) GO TO 26
        IF (J .LE. 16) GO TO 27
      ANN6(IJ) = AN13(I,J-16)
      GO TO 24
   26 ANN6(IJ) = AN6(IJ)
      GO TO 24
   27 ANN6(IJ) = AN9(I,J-10)
      GO TO 24
   25 IF (I .GE. 17) GO TO 28
        IF (J .LE. 16) GO TO 29
      ANN6(IJ) = AN14(I-10,J-16)
      GO TO 24
   29 IJ1 = (J-10)*(J-11)/2+I-10
      ANN6(IJ) = AN10(IJ1)
      GO TO 24
   28 IJ1 = (J-16)*(J-17)/2+I-16
      ANN6(IJ) = AN15(IJ1)
   24 CONTINUE
   23 CONTINUE
C
C     CALCUL DE LA MATRICE DE RIGIDITE ELEMENTAIRE EN 6 BLOCS
C
           CALL AZEROD(6,6,1,ZID)
C
      DO 30 I = 1, 6
      ZID(I,I)=1.D0
   30 CONTINUE
C                                    T
C        ^ X1 ^ = ^ DA2 ^ * ^ AN1 ^ * ^ DA2 ^
C            6*6       6*6        S        6*6
           CALL ABTAZD(6,6,DA2,AN1,X1,AUX,1)
C
C        ^ Y1 ^ = ^ DA2 ^ * ^ ANN4 ^
C            6*22      6*6        6*22
           CALL AB0D(6,6,22,DA2,ANN4,Y1)
C                         T
C        ^ X2 ^ = ^ Y1 ^ * ^ DKV1 ^
C            6*6      6*22      22*6
           CALL ATB0D(6,22,6,Y1,DKV1,X2)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X2 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,X1)
C                T
C        ^ X3 ^ = ^ X2 ^
C            6*6      6*6
           CALL TAB0D(6,6,6,X2,ZID,X3)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X3 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X3,X1)
C
C        ^ Y2 ^ = ^ DKV1 ^ * ^ ANN6 ^
C            6*22       6*22        S
           CALL AB2D(6,22,DKV1,ANN6,Y2)
C                                      T
C        ^ X2 ^ = ^ DKV1 ^ * ^ ANN6 ^ * ^ DKV1 ^
C            6*6        6*22        S        22*6
           CALL ABTAZD(6,22,DKV1,ANN6,X2,AUX,1)
C
C********** ^ BLOC1 ^ = ^ X1 ^ + ^ X2 ^ **********
C                  6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,BLOC1)
C
C                                    T
C        ^ X1 ^ = ^ DA2 ^ * ^ AN2 ^ * ^ DA2 ^
C            6*6       6*6       6*6       6*6
           CALL ABTAWD(6,6,DA2,AN2,X1,AUX,1)
C                         T
C        ^ X2 ^ = ^ Y1 ^ * ^ DKV2 ^
C            6*6      6*22      22*6
           CALL ATB0D(6,22,6,Y1,DKV2,X2)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X2 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,X1)
C
C        ^ Y3 ^ = ^ DA2 ^ * ^ ANN5 ^
C            6*22      6*6        6*22
           CALL AB0D(6,6,22,DA2,ANN5,Y3)
C                           T
C        ^ X2 ^ = ^ DKV1 ^ * ^ Y3 ^
C            6*6        6*22    22*6
           CALL ATB0D(6,22,6,DKV1,Y3,X2)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X2 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,X1)
C                         T
C        ^ X2 ^ = ^ Y2 ^ * ^ DKV2 ^
C            6*6      6*22      22*6
           CALL ATB0D(6,22,6,Y2,DKV2,X2)
C
C********** ^ BLOC2 ^ = ^ X1 ^ + ^ X2 ^ **********
C                  6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,BLOC2)
C
C                                    T
C        ^ X1 ^ = ^ DA2 ^ * ^ AN3 ^ * ^ DA2 ^
C            6*6       6*6        S        6*6
           CALL ABTAZD(6,6,DA2,AN3,X1,AUX,1)
C                         T
C        ^ X2 ^ = ^ Y3 ^ * ^ DKV2 ^
C            6*6      6*22      22*6
           CALL ATB0D(6,22,6,Y3,DKV2,X2)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X2 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,X1)
C                T
C        ^ X3 ^ = ^ X2 ^
C            6*6      6*6
           CALL TAB0D(6,6,6,X2,ZID,X3)
C
C        ^ X1 ^ = ^ X1 ^ + ^ X3 ^
C            6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X3,X1)
C
C        ^ Y4 ^ = ^ DKV2 ^ * ^ ANN6 ^
C            6*22       6*22        S
           CALL AB2D(6,22,DKV2,ANN6,Y4)
C                         T
C        ^ X2 ^ = ^ Y4 ^ * ^ DKV2 ^
C            6*6      6*22      22*6
           CALL ATB0D(6,22,6,Y4,DKV2,X2)
C
C********** ^ BLOC3 ^ = ^ X1 ^ + ^ X2 ^ **********
C                  6*6      6*6      6*6
           CALL SOMABD(6,6,X1,X2,BLOC3)
C
C                         T
C        ^ Z1 ^ = ^ Y1 ^ * ^ DKV3 ^
C            6*9      6*22      22*9
           CALL ATB0D(6,22,9,Y1,DKV3,Z1)
C                         T
C        ^ Z2 ^ = ^ Y2 ^ * ^ DKV3 ^
C            6*9      6*22      22*9
           CALL ATB0D(6,22,9,Y2,DKV3,Z2)
C
C********** ^ BLOC4 ^ = ^ Z1 ^ + ^ Z2 ^ **********
C                  6*9      6*9      6*9
           CALL SOMABD(6,9,Z1,Z2,BLOC4)
C
C                         T
C        ^ Z1 ^ = ^ Y3 ^ * ^ DKV3 ^
C            6*9      6*22      22*9
           CALL ATB0D(6,22,9,Y3,DKV3,Z1)
C                         T
C        ^ Z2 ^ = ^ Y4 ^ * ^ DKV3 ^
C            6*9      6*22      22*9
           CALL ATB0D(6,22,9,Y4,DKV3,Z2)
C
C********** ^ BLOC5 ^ = ^ Z1 ^ + ^ Z2 ^ **********
C                  6*9      6*9      6*9
           CALL SOMABD(6,9,Z1,Z2,BLOC5)
C
C                                            T
C********** ^ BLOC6 ^ = ^ DKV3 ^ * ^ ANN6 ^ * ^ DKV3 ^ **********
C                  9*9        9*22        S        22*9
           CALL ABTAZD(9,22,DKV3,ANN6,BLOC6,AUX,1)
C
C     RANGEMENT PAR NOEUD (D.L.) VIA PERMUTATION (NPERMU)
C
      DO 40 I = 1, 6
      I1 = NPERMU(I)
      I2 = NPERMU(I+6)
      JJ = I
      DO 41 J = JJ, 6
      J1 = NPERMU(J)
      J2 = NPERMU(J+6)
C
C     BLOC 1
C
      JJ1 = MAX(I1,J1)
      II1 = MIN(I1,J1)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC1(I,J)
C
C     BLOC 3
C
      JJ1 = MAX(I2,J2)
      II1 = MIN(I2,J2)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC3(I,J)
   41 CONTINUE
      DO 42 J = 1, 6
      J2 = NPERMU(J+6)
C
C     BLOC 2
C
      JJ1 = MAX(I1,J2)
      II1 = MIN(I1,J2)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC2(I,J)
   42 CONTINUE
      DO 43 J = 1, 9
      J3 = NPERMU(J+12)
C
C     BLOC 4
C
      JJ1 = MAX(I1,J3)
      II1 = MIN(I1,J3)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC4(I,J)
C
C     BLOC 5
C
      JJ1 = MAX(I2,J3)
      II1 = MIN(I2,J3)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC5(I,J)
   43 CONTINUE
   40 CONTINUE
      DO 44 I = 1, 9
      I3 = NPERMU(I+12)
      JJ = I
      DO 45 J = JJ, 9
      J3 = NPERMU(J+12)
C
C     BLOC 6
C
      JJ1 = MAX(I3,J3)
      II1 = MIN(I3,J3)
      K1 = (JJ1*(JJ1-1))/2+II1
      AE(K1) = BLOC6(I,J)
   45 CONTINUE
   44 CONTINUE
      RETURN
      END
