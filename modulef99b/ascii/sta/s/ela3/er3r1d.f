      SUBROUTINE ER3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ER3R1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RIGIDITE
C  ---     PENTAEDRE R1 DROIT
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE:  -2 ANISOTROPE
C                              -102 ANISOTROPE AVEC PERTES
C                                -1 ORTHOTROPE
C                              -101 ORTHOTROPE AVEC PERTES
C                                 1 ISOTROPE
C                               101 ISOTROPE AVEC PERTES
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( 1 SYMETRIQUE , 0 DIAGONALE )
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C   LVOL    : SA LONGUEUR
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOVEMBRE 1982
C                 TECHSONIC   1994  ( AJOUT PERTES)  TEL : 93 74 94 71
C ...................................................................
      DOUBLE PRECISION AE,VOL,DELTA,DED,DEDFP,DFDF,DP,DFINV,DFIDP,S
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*)
      DIMENSION DP(3,6,6),IJT(18),IBLT(6),JBLT(6),NBLOC(6)
      COMMON/THELA0/INDICV,INDICP,N3,N4,DELTA(6),DED(54,2),DFINV(3,3,6),
     +              DFIDP(3,6,6),DEDFP(3,6,2),DFDF(6,6,2),NXZ(252)
      DATA DP/ -1.D0, -1.D0, -1.D0, 1.D0, 3*0.D0, 1.D0, 3*0.D0, 1.D0,
     +         6*0.D0, -1.D0, -1.D0, 0.D0, 1.D0, 0.D0, -1.D0, 0.D0,
     +         1.D0, 6*0.D0, 1.D0, 3*0.D0, -1.D0, -1.D0, 0.D0, 1.D0,
     +         3*0.D0, 1.D0, -1.D0,8*0.D0, 1.D0, 2*0.D0, -1.D0,6*0.D0
     +        , -1.D0, -1.D0, 1.D0, 1.D0, 3*0.D0, 1.D0,6*0.D0, -1.D0,
     +        3*0.D0,-1.D0,-1.D0, 0.D0, 1.D0, 0.D0, 1.D0, 0.D0, 1.D0
     +         ,9*0.D0, -1.D0, -1.D0, -1.D0, 0.D0, 1.D0,3*0.D0, 1.D0,
     +         1.D0/
      DATA IJT/ 1, 4, 7, 10, 13, 16,   2, 5, 8, 11, 14, 17,
     +          3, 6, 9, 12, 15, 18/
      DATA IBLT/  0, 0, 6,  0,  6, 12/
      DATA JBLT/  0, 6, 6, 12, 12, 12/
      DATA NBLOC/ 1, 0, 1,  0,  0,  1/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      IF (IABS(NOTEL(1)).LT.100) THEN
         NMMAST  = 171*NBREMO
      ELSE
         NMMAST  = 171*NBREMO*2
      END IF
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      IF (IABS(NOTEL(1)).LT.100 ) THEN
         LVOL    = 21*NBREMO
      ELSE
         LVOL    = 21*NBREMO*2
      END IF
      RETURN
    2 CONTINUE
      NNN  = NMMAST / NBREMO
      NNN2 = NNN / 2
C
C  CALCUL DU DETERMINANT AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
      INDICV =1
    4 CONTINUE
C
C  CALCUL DE L INVERSE DE DF AUX 6 POINTS
C
      IF (INDICP) 5,5,8
    5 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,1))
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,2))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,4))
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,5))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,6))
C
C  CALCUL DE DFINV*DP AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      DO 7 K=1,6
         DO 7 I=1,3
            DO 7 J=1,6
               S = 0.D0
               DO 6 L=1,3
                  S = S + DFINV(I,L,K) * DP(L,J,K)
    6          CONTINUE
               DFIDP(I,J,K) = S
    7 CONTINUE
      INDICP = 1
    8 CONTINUE
C
C  CALCUL DE LA MATRICE D ELASTICITE : EN FAIT CALCUL DE DED
C
      IF ( IABS(NOTEL(1)).LT.100) THEN
         NOTE = NOTEL(1) + 3
      ELSE IF (NOTEL(1).LT.0) THEN
         NOTE = NOTEL(1) + 3 +100
      ELSE IF (NOTEL(1).GT.0) THEN
         NOTE = NOTEL(1) + 3 -100
      END IF

      CALL E43DED(VOL,NOTEL,DED(1,1))
      NIN3 = 1

      IF (NOTEL(1).EQ.101) THEN
         CALL E43DED(VOL(3),NOTEL(1),DED(1,2))
         NIN3 = 2
      ELSE IF (NOTEL(1).EQ.-101) THEN
         CALL E43DED(VOL(10),NOTEL(1),DED(1,2))
         NIN3 = 2
      ELSE IF (NOTEL(1).EQ.-102) THEN
         CALL E43DED(VOL(22),NOTEL(1),DED(1,2))
         NIN3 = 2
      END IF
C
      CALL AZEROD(1,1,NNN,AE)
C
C  CALCUL DE T D * E * D * DFIDP PAR BLOC ET PAR POINT
C
      DO 35 KIN=1,6
         IBLOC  = 0
         IF (NOTE.LT.2) GO TO 25
C
C   BLOC NUMERO 1 (1.1)
C
         DO 14 J=1,6
            DO 14 I=1,3
               DO 14 IKK = 1,NIN3 
                  DEDFP(I,J,IKK) = DED(I,IKK) * DFIDP(I,J,KIN)
   14    CONTINUE
         IBLOC = 1
         GO TO 28
C
C  BLOC NUMERO 2 (1.2)
C
   15    CONTINUE
         DO 16 J=1,6
            DO 16 IKK = 1,NIN3
               DEDFP(1,J,IKK) = DED(4,IKK) * DFIDP(2,J,KIN)
               DEDFP(2,J,IKK) = DED(5,IKK) * DFIDP(1,J,KIN)
               DEDFP(3,J,IKK) = DED(6,IKK)
   16    CONTINUE
         IBLOC = 2
         GO TO 28
C
C  BLOC NUMERO 3 (2.2)
C
   17    CONTINUE
         DO 18 J=1,6
            DO 18 I=1,3
               I6 =I + 6
               DO 18 IKK = 1,NIN3
                  DEDFP(I,J,IKK) = DED(I6,IKK) * DFIDP(I,J,KIN)
   18    CONTINUE
         IBLOC = 3
         GO TO 28
C
C  BLOC NUMERO 4 (1.3)
C
   19    CONTINUE
         DO 20 J=1,6
            DO 20 IKK = 1,NIN3
               DEDFP(1,J,IKK) = DED(10,IKK) * DFIDP(3,J,KIN)
               DEDFP(2,J,IKK) = DED(11,IKK)
               DEDFP(3,J,IKK) = DED(12,IKK) * DFIDP(1,J,KIN)
   20    CONTINUE
         IBLOC = 4
         GO TO 28
C
C  BLOC NUMERO 5 (2.3)
C
   21    CONTINUE
         DO 22 J=1,6
            DO 22 IKK = 1,NIN3
               DEDFP(1,J,IKK) = DED(13,IKK)
               DEDFP(2,J,IKK) = DED(14,IKK) * DFIDP(3,J,KIN)
               DEDFP(3,J,IKK) = DED(15,IKK) * DFIDP(2,J,KIN)
   22    CONTINUE
         IBLOC = 5
         GO TO 28
C
C  BLOC NUMERO 6 (3.3)
C
   23    CONTINUE
         DO 24 J=1,6
            DO 24 I=1,3
               I15 = I + 15
               DO 24 IKK = 1,NIN3
               DEDFP(I,J,IKK) = DED(I15,IKK) * DFIDP(I,J,KIN)
   24    CONTINUE
         IBLOC = 6
         GO TO 28
   25    CONTINUE
C
C  CAS ANISOTROPE GENERAL
C
         IBLOC = IBLOC+1
         DO 270 IKK = 1,NIN3
          DO 27 J=1,6
            DO 27 I=1,3
               S = 0.D0
               DO 26 L=1,3
                  KK = 9*(IBLOC-1) + 3*(L-1) + I
                  S = S + DED(KK,IKK) * DFIDP(L,J,KIN)
   26          CONTINUE
            DEDFP(I,J,IKK) = S
   27     CONTINUE
  270    CONTINUE
C
C  CALCUL DE T DFIDP * DEDFP PAR BLOC
C
   28    CONTINUE
         DO 300 IKK = 1,NIN3
           DO 30 J=1,6
            DO 30 I=1,6
               S = 0.D0
               DO 29 K=1,3
                  S = S + DFIDP(K,I,KIN) * DEDFP(K,J,IKK)
   29          CONTINUE
            DFDF(I,J,IKK) = S
   30      CONTINUE
  300    CONTINUE
C
C    CALCUL DE AE ( CONTRIBUTION DU BLOC )
C     1.  GESTION DES BLOCS (IBLOC)
C     2.  PASSAGE AU RANGEMENT PAR D.L.
C
        DO 330 IKK = 1,NIN3
          DO 33 J=1,6
            IFIN = J
            IF ( NBLOC(IBLOC) .EQ. 0) IFIN = 6
            DO 33 I=1,IFIN
               I1 = IBLT(IBLOC) + I
               J1 = JBLT(IBLOC) + J
               IF (IJT(I1) .GT. IJT(J1)) GO TO 31
               KK = IJT(J1) * (IJT(J1)-1) / 2 + IJT(I1)
               KK2 = KK + NNN2*(IKK-1) 
               GO TO 32
   31          CONTINUE
               KK = IJT(I1) * (IJT(I1)-1) / 2 + IJT(J1)
               KK2 = KK + NNN2*(IKK-1)
   32          CONTINUE
               AE(KK2) = AE(KK2) + DFDF(I,J,IKK) / (DELTA(KIN)*12.D0)
   33    CONTINUE
  330   CONTINUE
         IF (IBLOC.EQ.6 .AND. KIN.EQ.6) RETURN
         IF (NOTE.LT.2) GO TO 34
         GO TO (15,17,19,21,23,34),IBLOC
   34    CONTINUE
         IF( NOTE.LT.2 .AND. IBLOC.LT.6) GO TO 25
   35 CONTINUE
      END
