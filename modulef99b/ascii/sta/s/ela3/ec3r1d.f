      SUBROUTINE EC3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VO1F,LVO1F,VOLM,LVOLM,NDSM,NOPTIO,ICNTR1,
     +                  CNTR2,CNTR3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. EC3R1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES
C          AU BARYCENTRE DE L ELEMENT
C          PENTAEDRE R1 DROIT
C          4 CAS SONT ENVISAGES  : CONTRAINTES ELASTIQUES
C                             ' + THERMIQUES , ' + INITIALES , LES 3
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE:   -2  ANISOTROPE
C                               -102  ANISOTROPE AVEC PERTES
C                                 -1  ORTHOTROPE
C                               -101  ORTHOTROPE AVEC PERTES
C                                  1  ISOTROPE
C                                101  ISOTROPE AVEC PERTES
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( -1 NON SYMETRIQUE   )
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOLM    : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES (EIJ ET ALPHA)
C   LVOLM   : SA LONGUEUR
C   VO1F    : TABLEAU DES CONTRAINTES INITIALES
C   LVO1F   : SA LONGUEUR
C   NDSM    : NOMBRE DE CAS DE CHARGE
C   NOPTIO  : DESCRIPTION DU CAS ENVISAGE
C             0  : CONTRAINTES ELASTIQUES SEULEMENT
C             1  : NON UTILISE
C             2  : CONTRAINTES ELASTIQUES + THERMIQUES
C             3  : CONTRAINTES ELASTIQUES + THERMIQUES + INITIALES
C             4  : CONTRAINTES ELASTIQUES + INITIALES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C  ICNTR1  : TABLEAU DESCRIPTIF DES TABLEAUX CNTR2 ET CNTR3
C  CNTR2   : LES COORDONNEES DU BARYCENTRE
C  CNTR3   : MATRICE ELEMENTAIRE DES CONTRAINTES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOVEMBRE 1982
C                 TECHSONIC 1994     TEL : 93 74 94 71
C ...................................................................
C
      DOUBLE PRECISION CNTR3,VOLM,VO1F,DELTA,ED,EDFP,DP,DFINV,
     +                 DFIDP,S,DF,EE,ALP1S6
      INTEGER EXNOT,EXIMAG
      DIMENSION CNTR3(*),X(*),Y(*),Z(*),VOLM(*),VO1F(NDSM,*),NOTEL(*)
      DIMENSION DP(3,6),IJT(18),IBLT(6),JBLT(6),ICNTR1(10),CNTR2(4)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,N12(12),ED(54,2),DFINV(3,3),
     +                 DFIDP(3,6),EDFP(3,6,2),DF(9),EE(6),NXZ(636)
      DATA DP/ -.5D0, -.5D0, -.333333333333333D0, .5D0, 0.D0,
     +         -.333333333333333D0, 0.D0, .5D0, -.333333333333333D0,
     +         -.5D0, -.5D0, .333333333333333D0, .5D0, 0.D0,
     +          .333333333333333D0, 0.D0, .5D0, .333333333333333D0/
      DATA IJT/ 1, 4, 7, 10, 13, 16,
     +          2, 5, 8, 11, 14, 17,
     +          3, 6, 9, 12, 15, 18/
      DATA IBLT/ 0, 3, 0, 3, 0, 3/
      DATA JBLT/ 0, 0, 6, 6, 12, 12/
      SAVE EXNOT,EXIMAG
C
      IMPRIM = IINFO('I')
C
      NSTOC   = -1
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)

      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
         NINDI   = 1
         EXNOT   = NOTEL(1)
         EXIMAG  = INT( IABS( EXNOT ) / 100 ) +1

         NMMAST  = 14 + 108 * NBREMO * EXIMAG
         IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) 
     +             NMMAST = NMMAST + 6 * NBREMO * NDSM * EXIMAG
         IF (NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3)  
     +             NMMAST = NMMAST + 36 * NBREMO * EXIMAG
         LVOLM   = 21 * NBREMO * EXIMAG
         IF ( NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) 
     +             LVOLM = 22 * NBREMO * EXIMAG
         LVO1F = 18 * NBREMO * NDSM * EXIMAG
         IF (NOPTIO .GE. 3) LVO1F = LVO1F + 6 * NBREMO * NDSM * EXIMAG
         RETURN

    2 CONTINUE

      NMMAST  = 14 + 108 * NBREMO * EXIMAG
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) 
     +          NMMAST = NMMAST + 6 * NBREMO * NDSM * EXIMAG
      IF (NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3)  
     +          NMMAST = NMMAST + 36 * NBREMO * EXIMAG

      NNN  = (NMMAST - 14) / NBREMO
      NNN2 = NNN / 2
      CALL AZEROD(1,1,NNN,CNTR3)
C
C  CALCUL DU DETERMINANT
C
      DF(1)  = 0.5D0* ( X(2)-X(1) + X(5)-X(4))
      DF(2)  = 0.5D0* ( X(3)-X(1) + X(6)-X(4))
      DF(3)  = ( X(4)-X(1) + X(5)-X(2) + X(6)-X(3))/ 3.D0
      DF(4)  = 0.5D0* ( Y(2)-Y(1) + Y(5)-Y(4))
      DF(5)  = 0.5D0* ( Y(3)-Y(1) + Y(6)-Y(4))
      DF(6)  = ( Y(4)-Y(1) + Y(5)-Y(2) + Y(6)-Y(3))/ 3.D0
      DF(7)  = 0.5D0* ( Z(2)-Z(1) + Z(5)-Z(4))
      DF(8)  = 0.5D0* ( Z(3)-Z(1) + Z(6)-Z(4))
      DF(9)  = ( Z(4)-Z(1) + Z(5)-Z(2) + Z(6)-Z(3))/ 3.D0
C
      DELTA = DF(1) * ( DF(5)*DF(9) - DF(6)*DF(8))
     +       -DF(2) * ( DF(4)*DF(9) - DF(6)*DF(7))
     +       +DF(3) * ( DF(4)*DF(8) - DF(5)*DF(7))
C
C  CALCUL DE L INVERSE DE DF
C
      DFINV(1,1) = DF(5)*DF(9) - DF(8)*DF(6)
      DFINV(1,2) = DF(7)*DF(6) - DF(4)*DF(9)
      DFINV(1,3) = DF(4)*DF(8) - DF(7)*DF(5)
      DFINV(2,1) = DF(8)*DF(3) - DF(2)*DF(9)
      DFINV(2,2) = DF(1)*DF(9) - DF(7)*DF(3)
      DFINV(2,3) = DF(7)*DF(2) - DF(1)*DF(8)
      DFINV(3,1) = DF(2)*DF(6) - DF(5)*DF(3)
      DFINV(3,2) = DF(4)*DF(3) - DF(1)*DF(6)
      DFINV(3,3) = DF(1)*DF(5) - DF(4)*DF(2)
C
C  CALCUL DE DFINV*DP
C
      DO 7 I=1,3
         DO 7 J=1,6
            S = 0.D0
            DO 6 L=1,3
               S = S + DFINV(I,L) * DP(L,J)
    6       CONTINUE
         DFIDP(I,J) = S
    7 CONTINUE
C
C  DEFINITION DES TABLEAUX 2 ET 3
C
      ICNTR1( 1) = 1
      ICNTR1( 2) = 10
      ICNTR1( 3) = 14
      ICNTR1( 4) = 2
      ICNTR1( 5) = 3
      ICNTR1( 6) = 1
      ICNTR1( 7) = NTYTA
      ICNTR1( 8) = 6 
      ICNTR1( 9) = 18
      ICNTR1(10) = NOPTIO
C
      CNTR2(1) = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6))/6.
      CNTR2(2) = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6))/6.
      CNTR2(3) = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6))/6.
C
C  CALCUL DE LA MATRICE D ELASTICITE : EN FAIT ED ET EE SI NOPTIO
C
      IF (IABS(NOTEL(1)).LT.100) THEN
         NOTE = NOTEL(1) + 3
      ELSE IF (NOTEL(1).LT.0) THEN
         NOTE = NOTEL(1) + 3 + 100
      ELSE IF (NOTEL(1).GT.0) THEN
         NOTE = NOTEL(1) + 3 -100
      END IF

      CALL E63EDE(VOLM,NOTEL,NOPTIO,ED(1,1),EE)
      NIN3 = 1
      IF (NOTEL(1).EQ.101) THEN
         CALL E63EDE(VOLM(3),NOTEL,NOPTIO,ED(1,2),EE)
         NIN3 = 2
      ELSE IF (NOTEL(1).EQ.-101) THEN
         CALL E63EDE(VOLM(10),NOTEL,NOPTIO,ED(1,2),EE)
         NIN3 = 2
      ELSE IF (NOTEL(1).EQ.-102) THEN
         CALL E63EDE(VOLM(22),NOTEL,NOPTIO,ED(1,2),EE)
         NIN3 = 2
      END IF

      IBLOC = 0
      GO TO (24,12,12,12),NOTE
C
C  CALCUL DE  E * D * DFIDP PAR BLOC
C
C   BLOC NUMERO 1 (1.1)
C
   12 CONTINUE
      DO 13 J=1,6
         DO 13 I=1,3
            DO 13 IKK = 1,NIN3 
               EDFP(I,J,IKK) = ED(I,IKK) * DFIDP(1,J)
   13 CONTINUE
      IBLOC = 1
      GO TO 27
C
C  BLOC NUMERO 2 (1.2)
C
   14 CONTINUE
      DO 15 J=1,6
         DO 15 IKK = 1,NIN3
            EDFP(1,J,IKK) = ED(4,IKK) * DFIDP(2,J)
            EDFP(2,J,IKK) = ED(5,IKK)
            EDFP(3,J,IKK) = ED(6,IKK) * DFIDP(3,J)
   15 CONTINUE
      IBLOC = 2
      GO TO 27
C
C  BLOC NUMERO 3 (2.2)
C
   16 CONTINUE
      DO 17 J=1,6
         DO 17 I=1,3
            I6 =I+6
            DO 17 IKK = 1,NIN3
               EDFP(I,J,IKK) = ED(I6,IKK) * DFIDP(2,J)
   17 CONTINUE
      IBLOC = 3
      GO TO 27
C
C  BLOC NUMERO 4 (1.3)
C
   18 CONTINUE
      DO 19 J=1,6
         DO 19 IKK = 1,NIN3
            EDFP(1,J,IKK) = ED(10,IKK) * DFIDP(1,J)
            EDFP(2,J,IKK) = ED(11,IKK) * DFIDP(3,J)
            EDFP(3,J,IKK) = ED(12,IKK)
   19 CONTINUE
      IBLOC = 4
      GO TO 27
C
C  BLOC NUMERO 5 (2.3)
C
   20 CONTINUE
      DO 21 J=1,6
         DO 21 I=1,3
            I12 = I+12
            DO 21 IKK = 1,NIN3
               EDFP(I,J,IKK) = ED(I12,IKK) * DFIDP(3,J)
   21 CONTINUE
      IBLOC = 5
      GO TO 27
C
C  BLOC NUMERO 6 (3.3)
C
   22 CONTINUE
      DO 23 J=1,6
         DO 23 IKK = 1,NIN3
            EDFP(1,J,IKK) = ED(16,IKK)
            EDFP(2,J,IKK) = ED(17,IKK) * DFIDP(2,J)
            EDFP(3,J,IKK) = ED(18,IKK) * DFIDP(1,J)
   23 CONTINUE
      IBLOC = 6
      GO TO 27
   24 CONTINUE
C
C  CAS ANISOTROPE GENERAL
C
      IBLOC = IBLOC + 1
      DO 260 IKK = 1,NIN3
       DO 26 J=1,6
         DO 26 I=1,3
            S = 0.D0
            DO 25 L=1,3
               KK = 9*(IBLOC-1) + 3*(L-1) + I
               S = S + ED(KK,IKK) * DFIDP(L,J)
   25       CONTINUE
            EDFP(I,J,IKK) = S
   26  CONTINUE
 260  CONTINUE
C
C
C  CALCUL DE CNTR3 ( CONTRIBUTION DU BLOC )
C   1.  GESTION DES BLOCS (IBLOC)
C   2.  PASSAGE AU RANGEMENT PAR D.L.
C
   27 CONTINUE
      DO 320 IKK = 1,NIN3
       DO 32 J=1,6
          DO 32 I=1,3
          I1 = IBLT(IBLOC) + I
          J1 = JBLT(IBLOC) + J
          KK = 6 * ( IJT(J1) - 1) + I1
          KK2 = KK + NNN2*(IKK-1)  
          CNTR3(KK2) = EDFP(I,J,IKK) / DELTA
   32  CONTINUE
  320 CONTINUE
      IF (IBLOC .EQ. 6) GO TO 33
      IF (NOTE .LT. 2) GO TO 24
      GO TO (14,16,18,20,22),IBLOC
   33 CONTINUE
      KK = 108 
C
C  CONTRIBUTIONS DES CONTRAINTES INITIALES
C
      IF (NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 2) GO TO 36
      IF (IABS(EXNOT).GT.100) THEN
         WRITE(IMPRIM,1000)
         CALL ARRET(1000)
      END IF
      DO 35 N=1,NDSM
         DO 34 I=1,6
            KKI = KK + N + NDSM*(I-1)
            CNTR3(KKI) = VO1F(N,I)
C            CNTR3(KKI) = VO1F(N,I + 18)
   34    CONTINUE
   35 CONTINUE
      KK = KKI
C
C  CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C
   36 CONTINUE
      IF ( NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 4) RETURN
      IF ( IABS(EXNOT) . GT. 100) THEN
           WRITE(IMPRIM,2000)
           CALL ARRET(2000)
      END IF

      ALP1S6 = VOLM(22) / 6.D0
      KKT = KK
      DO 38 J=1,6
         DO 37 I=1,6
C            KKTN = KKT + 6*(I-1) +J
            KKTN = KKT + 6*(J-1) +I
            CNTR3(KKTN) = -ALP1S6 * EE(I)
   37    CONTINUE
   38 CONTINUE
C1000 FORMAT (1X,'%% ERROR EC3R1D :  INTIAL STRESSES WITH LOSSES',/,    #GB
C    +           '   NOT YET IMPLEMENTED ')                             #GB
C2000 FORMAT (1X,'%% ERROR EC3R1D : THERMIC STRESSES WITH LOSSES ',/,   #GB
C    +           '   NOT YET IMPLEMENTED ')                             #GB
C
 1000 FORMAT (1X,'%% ERREUR EC3R1D :CONTRAINTES INTIALES AVEC PERTES',/,#F
     +           '   NON IMPLEMENTEES ')                                #F
 2000 FORMAT (1X,'%% ERREUR EC3R1D :CONTRAINTES THERMIQUES AVEC PERTES',#F
     +          /, '   NON IMPLEMENTEES ')                              #F

      END
