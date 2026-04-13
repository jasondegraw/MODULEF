      SUBROUTINE ERARGA(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURFAC,LSURFA,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT
C  ---     DE COQUE TRIA-ARGA (GANEV-ARGYRIS).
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
C  X ,Y    : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C  PARAMETRE DE SORTIE  :
C  -------------------
C  AE   : MATRICE DE RIGIDITE DE L'ELEMENT.SEULE LA PARTIE SUPERIEURE
C         DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA JANVIER 1984
C ...................................................................
      DOUBLE PRECISION SURFAC,AE,X21,X31,Y21,Y31,DELTA,BG,CB,POIDS,XI,
     +     YI,TDA,TDG,DLA,DLG,PHI,RA,ACON,BMIX,PVEC,GLAM,GM,ACOV(3),
     +     BCOV(3),AIJ,A1(6),A2(3,3),A3(6),A4(3,6),A5(3,6),A6(21),
     +     AN1(120),AN2(15,15),AN3(120),AN4(15,21),AN5(15,21),AN6(231),
     +     BLOC1(15,15),BLOC2(15,15),BLOC3(15,15),BLOC4(15,21),
     +     BLOC5(15,21),BLOC6(21,21),AUXA(21,21),AUXG(15,21),C1,C2,P1
      DIMENSION X(3),Y(3),AE(*),SURFAC(2),NPERMU(51)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
      COMMON/GEOMGA/CB(3,12),POIDS(12),DLA(21,6,12),DLG(15,3,12),
     +           PHI(3,11,12),RA(12),ACON(3,12),BMIX(4,12),PVEC(3,12),
     +           GLAM(4,12,12),GM(4,12,12),TDG(15,15),INDEP
      DATA NPERMU/1,2,3, 13,14,15, 25,26,27, 37,38, 42,43, 47,48,
     +            4,5,6, 16,17,18, 28,29,30, 39,40, 44,45, 49,50,
     + 7,8,9,10,11,12, 19,20,21,22,23,24, 31,32,33,34,35,36, 41,46,51/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 1326*NBREMO 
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
C    '     '     '       ' [D]*[A] GANEV.
C    '     '     '       ' [BG]                     (CF. 3.1.22)
      CALL CADAGA(X,Y,2,TDG)
C
C  REMPLIR LE COMMON GEOMGA.(GEOMETRIE DIFFERENTIELLE GANEV).
C      BOUCLE SUR LES NOEUDS D'INTEGRATION.
          INDEP    = 0
          DO 4 IN  = 1,12
C      ON RECUPERE LE POIDS ET LES COORDONNEES BARYC. DU IN-EME NOEUD
          CALL INTE12(CB(1,IN),POIDS(IN),IN)
          POIDS(IN) = .5D0 * POIDS(IN) * ABS(DELTA)
C      ARGYRIS LAMBDA ET SES DERIVEES [L; DXL; DYL; DXXL; DXYL; DYYL]
C      GANEV   LAMBDA ET SES DERIVEES [L; DXL; DYL]
          CALL CADLAM(CB(1,IN),DLA(1,1,IN),DLG(1,1,IN),5)
C      ON RECUPERE LA CARTE
          IF(INDEP.EQ.1) GO TO 4
          XI  = CB(1,IN) * X(1) + CB(2,IN) * X(2) + CB(3,IN) * X(3)
          YI  = CB(1,IN) * Y(1) + CB(2,IN) * Y(2) + CB(3,IN) * Y(3)
          CALL CARTFI(XI,YI,PHI(1,1,IN),INDEP)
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
      DO 15 IN = 1,12
C
C  CALCUL DE [ AIJ ]  .(CF. 1.5.10)  EN 6 BLOCS .
C                12*12
      CALL CADAIJ(SURFAC,GLAM(1,1,IN),GM(1,1,IN),POIDS(IN),
     +            PHI(1,11,IN),RA(IN),A1,A2,A3,A4,A5,A6)
C
C  CALCUL EN 6 BLOCS DU [NOYAU] DE LA MATRICE ELEMENTAIRE (CF. 3.2.10)
C                           51*51
C     BLOC 1 [ AN1 ] = [ AN1 ] + [ DLG ] * [ A1 ] * TRANS. [ DLG ]
C                  S         S       15*3       S               3*15
           CALL ABTAXD(15,3,DLG(1,1,IN),A1,AN1,AUXG,IN)
C     BLOC 2 [ AN2 ] = [ AN2 ] + [ DLG ] * [ A2 ] * TRANS. [ DLG ]
C                15*15     15*15     15*3      3*3              3*15
           CALL ABTAWD(15,3,DLG(1,1,IN),A2,AN2,AUXG,IN)
C     BLOC 3 [ AN3 ] = [ AN3 ] + [ DLG ] * [ A3 ] * TRANS. [ DLG ]
C                  S         S       15*3       S               3*15
           CALL ABTAXD(15,3,DLG(1,1,IN),A3,AN3,AUXG,IN)
C     BLOC 4 ET 5 [ AN4 ] = [ AN4 ] + [ AUXG ] * TRANSP[ DLA ]
C                     15*21     15*21      15*6             6*21
C         (  AVEC  AUXG(15,6) = DLG(15,3) * A4(3,6) )
           CALL AB0D(15,3,6,DLG(1,1,IN),A4,AUXG)
           IF (IN .EQ. 1) THEN
             CALL ATB0D(15,6,21,AUXG,DLA(1,1,IN),AN4)
           ELSE
             CALL ATB1D(15,6,21,AUXG,DLA(1,1,IN),AN4)
           END IF
           CALL AB0D(15,3,6,DLG(1,1,IN),A5,AUXG)
           IF (IN .EQ. 1) THEN
             CALL ATB0D(15,6,21,AUXG,DLA(1,1,IN),AN5)
           ELSE
             CALL ATB1D(15,6,21,AUXG,DLA(1,1,IN),AN5)
           END IF
C     BLOC 6 [ AN6 ] = [ AN6 ] + [ DLA ] * [ A6 ] * TRANS. [ DLA ]
C                  S         S       21*6      6*6              6*21
           CALL ABTAXD(21,6,DLA(1,1,IN),A6,AN6,AUXA,IN)
C
   15 CONTINUE
C
C  CALCUL DE LA MATRICE [51*51] DE RIGIDITE ELEMENTAIRE EN 6 BLOCS.
C
C     BLOC 1 [ BLOC1 ] = 0 + TRANSP[ TDG ] * [ AN1 ] * [ TDG ]
C                  15*15               15*15       S       15*15
           CALL TABAZD(15,15,TDG,AN1,BLOC1,AUXG,1)
C     BLOC 2 [ BLOC2 ] = 0 + TRANSP[ TDG ] * [ AN2 ] * [ TDG ]
C                  15*15               15*15     15*15     15*15
           CALL TABAWD(15,15,TDG,AN2,BLOC2,AUXG,1)
C     BLOC 3 [ BLOC3 ] = 0 + TRANSP[ TDG ] * [ AN3 ] * [ TDG ]
C                  15*15               15*15       S       15*15
           CALL TABAZD(15,15,TDG,AN3,BLOC3,AUXG,1)
C     BLOC 4 [ BLOC4 ] = 0 + TRANSP[ TDG ] * [ AN4 ] * [ TDA ]
C                  15*21               15*15     15*21     21*21
           CALL TAB0D(15,15,21,TDG,AN4,AUXG)
           CALL AB0D(15,21,21,AUXG,TDA,BLOC4)
C     BLOC 5 [ BLOC5 ] = 0 + TRANSP[ TDG ] * [ AN5 ] * [ TDA ]
C                  15*21               15*15     15*21     21*21
           CALL TAB0D(15,15,21,TDG,AN5,AUXG)
           CALL AB0D(15,21,21,AUXG,TDA,BLOC5)
C     BLOC 6 [ BLOC6 ] = 0 + TRANSP[ TDA ] * [ AN6 ] * [ TDA ]
C                  21*21               21*21       S       21*21
           CALL TABAZD(21,21,TDA,AN6,BLOC6,AUXA,1)
C
C  RANGEMENT PAR INC. VAR. ==> RANGEMENT PAR NOEUD ( INC.VAR,D.L.)
       DO 18 I = 1,15
       I1      = NPERMU(I)
       I2      = NPERMU(I+15)
          DO 16 J = I,15
             J1      = NPERMU(J)
             J2      = NPERMU(J+15)
C         BLOC 1 ( I1 ET J1 )
             K1      = ( J1 * (J1-1) ) / 2 + I1
             AE(K1)  = BLOC1(I,J)
C         BLOC 3 ( I2 ET J2 )
             K1      = ( J2 * (J2-1) ) / 2 + I2
             AE(K1)  = BLOC3(I,J)
   16     CONTINUE
            DO 17 J = 1,15
              J2    = NPERMU(J+15)
C           BLOC 2 ( I1 ET J2 )
              JJ1    = MAX(I1,J2)
              II1    = MIN(I1,J2)
              K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
              AE(K1) = BLOC2(I,J)
   17       CONTINUE
               DO 19 J = 1,21
               J3   = NPERMU(J+30)
C              BLOC 4 ( I1 ET J3 )
                 JJ1    = MAX(I1,J3)
                 II1    = MIN(I1,J3)
                 K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
                 AE(K1) = BLOC4(I,J)
C              BLOC 5 ( I2 ET J3 )
                 JJ1    = MAX(I2,J3)
                 II1    = MIN(I2,J3)
                 K1     = ( JJ1 * (JJ1-1) ) / 2 + II1
                 AE(K1) = BLOC5(I,J)
   19          CONTINUE
   18 CONTINUE
      DO 20 I = 1,21
         I3   = NPERMU(I+30)
         DO 21 J = I,21
           J3   = NPERMU(J+30)
C        BLOC 6 ( I3 ET J3 )
             K1      = ( J3 * (J3-1) ) / 2 + I3
             AE(K1)  = BLOC6(I,J)
   21    CONTINUE
   20 CONTINUE
      END
