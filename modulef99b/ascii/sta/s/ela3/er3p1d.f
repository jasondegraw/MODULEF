      SUBROUTINE ER3P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RIGIDITE
C  ---     TETRAEDRE P1 DROIT
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : -2   ANISOTROPE
C                                -102 ANISOTROPE AVEC PERTES
C                                -1   ORTHOTROPE
C                                -101 ORTHOTROPE AVEC PERTES
C                                 1   ISOTROPE
C                                 101 ISOTROPE AVEC PERTES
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
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  : PL GEORGE INRIA MARS 1981
C                  TECHSONIC  1994      TEL : 93 74 94 71
C ...................................................................
C
      DOUBLE PRECISION AE,VOL,DELTA,DED,DEDFP,DFDF,DP,DFINV,DFIDP,S
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*)
      DIMENSION DP(3,4),IJT(12),IBLT(6),JBLT(6),NBLOC(6)
      COMMON/THELA0/INDICV,IN2,INDICR,INDICP,DELTA,DED(54,2),DFINV(3,3),
     +              DFIDP(3,4),DEDFP(3,4,2),DFDF(4,4,2),NXZ(648)
      DATA DP/-1.D0 ,-1.D0 ,-1.D0 , 1.D0,3*0.D0,1.D0,3*0.D0,1.D0/
      DATA IJT / 1, 4, 7, 10,  2, 5, 8, 11,  3, 6, 9, 12/
      DATA IBLT / 0, 0, 4, 0, 4, 8/
      DATA JBLT / 0, 4, 4, 8, 8, 8/
      DATA NBLOC/ 1, 0, 1, 0, 0, 1/
C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
C
      IF (IABS(NOTEL(1)).LT.100) THEN
         NMMAST  =78*NBREMO
      ELSE
         NMMAST  =78*NBREMO*2
      END IF
C
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 1
      IF (IABS(NOTEL(1)).LT.100) THEN
          LVOL    = 21*NBREMO
      ELSE
          LVOL    = 21*NBREMO*2
      END IF

      RETURN
    2 CONTINUE
      NNN  = NMMAST /NBREMO 
      NNN2 = NNN / 2
C
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICV =1
    4 CONTINUE
C
C  CALCUL DE L INVERSE DE DF
C
      IF (INDICP) 5,5,8
    5 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1))
C
C  CALCUL DE DFINV*DP
C
      DO 7 I=1,3
         DO 7 J=1,4
            S = 0.D0
            DO 6 L=1,3
               S = S + DFINV(I,L) * DP(L,J)
    6       CONTINUE
         DFIDP(I,J) = S
    7 CONTINUE
      INDICP = 1
    8 CONTINUE
C
C  CALCUL DE LA MATRICE D ELASTICITE : EN DE DED
C
      IF ( IABS(NOTEL(1)).LT.100) THEN
         NOTE = NOTEL(1) + 3 
      ELSE IF (NOTEL(1).LT.0) THEN
         NOTE = NOTEL(1) + 3 +100
      ELSE IF (NOTEL(1).GT.0) THEN
         NOTE = NOTEL(1) + 3 -100
      END IF
C
      CALL E43DED(VOL,NOTEL(1),DED(1,1))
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
         
      IBLOC = 0
      GO TO (24,12,12,12),NOTE
   12 CONTINUE
C
C  CALCUL DE T D * E * D * DFIDP PAR BLOC
C
C   BLOC NUMERO 1 (1.1)
C
      DO 13 J=1,4
         DO 13 I=1,3
            DO 13 KK = 1,NIN3
               DEDFP(I,J,KK) = DED(I,KK) * DFIDP(I,J)
   13 CONTINUE
      IBLOC = 1
      GO TO 27
C
C  BLOC NUMERO 2 (1.2)
C
   14 CONTINUE
      DO 15 J=1,4
         DO 15 KK = 1,NIN3
            DEDFP(1,J,KK) = DED(4,KK) * DFIDP(2,J)
            DEDFP(2,J,KK) = DED(5,KK) * DFIDP(1,J)
            DEDFP(3,J,KK) = DED(6,KK)
   15 CONTINUE
      IBLOC = 2
      GO TO 27
C
C  BLOC NUMERO 3 (2.2)
C
   16 CONTINUE
      DO 17 J=1,4
         DO 17 I=1,3
            I6 =I + 6
            DO 170 KK = 1,NIN3
               DEDFP(I,J,KK) = DED(I6,KK) * DFIDP(I,J)
  170       CONTINUE
   17 CONTINUE
      IBLOC = 3
      GO TO 27
C
C  BLOC NUMERO 4 (1.3)
C
   18 CONTINUE
      DO 19 J=1,4
         DO 19 KK = 1,NIN3
            DEDFP(1,J,KK) = DED(10,KK) * DFIDP(3,J)
            DEDFP(2,J,KK) = DED(11,KK)
            DEDFP(3,J,KK) = DED(12,KK) * DFIDP(1,J)
   19 CONTINUE
      IBLOC = 4
      GO TO 27
C
C  BLOC NUMERO 5 (2.3)
C
   20 CONTINUE
      DO 21 J=1,4
         DO 21 KK = 1,NIN3
            DEDFP(1,J,KK) = DED(13,KK)
            DEDFP(2,J,KK) = DED(14,KK) * DFIDP(3,J)
            DEDFP(3,J,KK) = DED(15,KK) * DFIDP(2,J)
   21 CONTINUE
      IBLOC = 5
      GO TO 27
C
C  BLOC NUMERO 6 (3.3)
C
   22 CONTINUE
      DO 23 J=1,4
         DO 23 I=1,3
            I15 = I + 15
            DO 230 KK = 1,NIN3
               DEDFP(I,J,KK) = DED(I15,KK) * DFIDP(I,J)
  230       CONTINUE 
   23 CONTINUE
      IBLOC = 6
      GO TO 27
   24 CONTINUE
C
C  CAS ANISOTROPE GENERAL
C
      IBLOC = IBLOC + 1
      DO 260 KKK = 1,NIN3
       DO 26 J=1,4
         DO 26 I=1,3
            S = 0.D0
            DO 25 L=1,3
               KK = 9*(IBLOC-1) + 3*(L-1) + I
                  S = S + DED(KK,KKK) * DFIDP(L,J)
   25       CONTINUE
         DEDFP(I,J,KKK) = S
   26  CONTINUE
  260 CONTINUE
C
C  CALCUL DE T DFIDP * DEDFP PAR BLOC
C
   27 CONTINUE
      DO 290 KKK = 1,NIN3
       DO 29 J=1,4
         DO 29 I=1,4
            S = 0.D0
            DO 28 K=1,3
               S = S + DFIDP(K,I) * DEDFP(K,J,KKK)
   28       CONTINUE
         DFDF(I,J,KKK) = S
   29  CONTINUE
  290 CONTINUE
 
C  CALCUL DE AE ( CONTRIBUTION DU BLOC )
C   1.  GESTION DES BLOCS (IBLOC)
C   2.  PASSAGE AU RANGEMENT PAR D.L.
 
      DO 320 IND3 = 1,NIN3
       DO 32 J=1,4
         IFIN = J
         IF ( NBLOC(IBLOC) .EQ. 0) IFIN = 4
         DO 32 I=1,IFIN
            I1 = IBLT(IBLOC) + I
            J1 = JBLT(IBLOC) + J
            IF (IJT(I1) .GT. IJT(J1)) GO TO 30
            KKK = IJT(J1) * (IJT(J1)-1) / 2 + IJT(I1)
            KKKK = KKK + NNN2*(IND3-1)
            GO TO 31
   30       CONTINUE
            KKK = IJT(I1) * (IJT(I1)-1) / 2 + IJT(J1)
            KKKK = KKK + NNN2*(IND3-1)
   31       CONTINUE
            AE(KKKK) = DFDF(I,J,IND3) / (DELTA*6.D0)
   32  CONTINUE
  320 CONTINUE
      IF (IBLOC .EQ. 6)  RETURN 
      IF (NOTE .LT. 2) GO TO 24
      GO TO (14,16,18,20,22),IBLOC
      END
