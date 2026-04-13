      SUBROUTINE EC3Q1D(NOCAL,NOTELM,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,Z,VO1F,LVO1F,VOLM,LVOLM,NDSM,NOPTIO,
     +                  ICNTR1,CNTR2,CNTR3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C S.P. EC3Q1D : CALCUL DES CONTRAINTES ELEMENTAIRES POUR L' HEXA3Q1D
C -----------   AU BARYCENTRE DE L ELEMENT
C               4 CAS SONT PREVUS : CONTRAINTES ELASTIQUES
C                              ' + THERMIQUES , ' + INITIALES , LES 3
C PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ECXDOC
C ----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   VOLM    : TABLEAU DES DONNEES VOLUMIQUES ( EIJ ET ALPHA)
C   LVOLM   : SA LONGUEUR
C   VO1F    : TABLEAU DES CONTRAINTES INITIALES
C   LVO1F   : SA LONGUEUR
C   NOTELM  : OPTION DE TRAITEMENT :
C                -2   : ANISOTROPE
C              -102   : ANISOTROPE AVEC PERTES
C                -1   : ORTHOTROPE
C              -101   : ORTHOTROPE AVEC PERTES
C                 1   : ISOTROPE
C               101   : ISOTROPE AVEC PERTES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA 1983
C                 TECHSONIC  1994   TEL : 93 74 94 71
C ...................................................................
      PARAMETER(NOEUDS = 8, NCONTS = 6)
      DOUBLE PRECISION CNTR3,VOLM,VO1F,DELTA,ED,DP,DFINV,ELAS,
     +                 DFIDP,DF,EE,ALP125,F1,F2,F3,DEFO,XX,YY,ZZ,C,
     +                 GBLOC
      INTEGER EXNOT
      DIMENSION CNTR3(*),X(*),Y(*),Z(*),VOLM(*),VO1F(NDSM,*),NOTELM(*),
     +    NOTELF(*),DP(3,8),ICNTR1(10),CNTR2(*),IP(24),DEFO(6,9),
     +    ED(6,9,2),C(3,8,2),GBLOC(2,3,9,2),ELAS(6,6,2),EE(6,2)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,IJT(24),F1(9),F2(9),F3(9),
     +              DFINV(3,3),DFIDP(3,8),DF(3,3),NXX(858)
      DATA DEFO/1.D+00, 8*0D0, 1.D+00, 7*0D0, 1.D+00, 3*0D0, 1.D+00,
     +          3*0D0, 1.D+00, 8*0D0, 1.D+00, 6*0D0, 1.D+00, 4*0D0,
     +          1.D+00, 3*0D0, 1.D+00, 3*0D0 /
      DATA DP / -.25D0, -.25D0, -.25D0, .25D0, -.25D0, -.25D0,
     +           .25D0,  .25D0, -.25D0, -.25D0, .25D0, -.25D0,
     +          -.25D0, -.25D0,  .25D0,  .25D0,  -.25D0, .25D0,
     +           .25D0,  .25D0, .25D0, -.25D0, .25D0, .25D0/
      DATA IP / 1, 4, 7, 10, 13, 16, 19, 22,
     +          2, 5, 8, 11, 14, 17, 20, 23,
     +          3, 6, 9, 12, 15, 18, 21, 24/
      SAVE EXNOT

      CALL TRTATA(IP,IJT,24)
C
      IMPRIM = IINFO('I') 
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) NMMAST=NMMAST+6*NBREMO*NDSM
      IF (NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) NMMAST=NMMAST + 48*NBREMO
      NSTOC   = -1

      IF (NOCAL .LE.1) THEN 
C    INITIALISATIONS
C    ---------------
         NINDI  = 1
         EXNOT  = NOTELM(1)

         NMMAST = 14 + 3 * NOEUDS * NCONTS * NBREMO * (INT(EXNOT/100)+1)
         IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) 
     +          NMMAST = NMMAST + 6 * NBREMO * NDSM * (INT(EXNOT/100)+1)
         IF (NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) 
     +          NMMAST = NMMAST + 48 * NBREMO * (INT(EXNOT/100)+1)

         LVOLM  = 21 * NBREMO * (INT(EXNOT/100)+1)
         IF ( NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) 
     +          LVOLM = 22 * NBREMO * (INT(EXNOT/100)+1)
         LVO1F = 24 * NBREMO * NDSM * (INT(EXNOT/100)+1)
         IF (NOPTIO .GE. 3) 
     +          LVO1F = LVO1F + 6 * NBREMO * NDSM * (INT(EXNOT/100)+1)
         RETURN
      END IF
      
      NXIM = INT( EXNOT / 100) + 1
      NMMAST = 14 + 3 * NOEUDS * NCONTS * NBREMO * NXIM 
      IF (NOPTIO .EQ. 3 .OR. NOPTIO .EQ. 4) 
     +       NMMAST = NMMAST + 6 * NBREMO * NDSM * NXIM
      IF (NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) 
     +       NMMAST = NMMAST + 48 * NBREMO * NXIM
     
      NNN  = 3 * NCONTS * NOEUDS * NXIM
      NNN2 = NNN / 2

C
C    CALCUL DU DETERMINANT ET DE DFINV
C    ---------------------------------
      DF(1,1) = .25D0* ( X(2)-X(1) + X(3)-X(4) + X(6)-X(5) + X(7)-X(8))
      DF(2,1) = .25D0* ( X(4)-X(1) + X(3)-X(2) + X(8)-X(5) + X(7)-X(6))
      DF(3,1) = .25D0* ( X(5)-X(1) + X(6)-X(2) + X(7)-X(3) + X(8)-X(4))
      DF(1,2) = .25D0* ( Y(2)-Y(1) + Y(3)-Y(4) + Y(6)-Y(5) + Y(7)-Y(8))
      DF(2,2) = .25D0* ( Y(4)-Y(1) + Y(3)-Y(2) + Y(8)-Y(5) + Y(7)-Y(6))
      DF(3,2) = .25D0* ( Y(5)-Y(1) + Y(6)-Y(2) + Y(7)-Y(3) + Y(8)-Y(4))
      DF(1,3) = .25D0* ( Z(2)-Z(1) + Z(3)-Z(4) + Z(6)-Z(5) + Z(7)-Z(8))
      DF(2,3) = .25D0* ( Z(4)-Z(1) + Z(3)-Z(2) + Z(8)-Z(5) + Z(7)-Z(6))
      DF(3,3) = .25D0* ( Z(5)-Z(1) + Z(6)-Z(2) + Z(7)-Z(3) + Z(8)-Z(4))
C
      CALL AINV3D(DF,DFINV,DELTA)
C
C    CALCUL DE DFINV * DP
C    --------------------
      CALL AB0D(3,3,8,DFINV,DP,DFIDP)
C
C    DEFINITION DES TABLEAUX 2 ET 3
C    ------------------------------
      ICNTR1( 1) = 1
      ICNTR1( 2) = 10
      ICNTR1( 3) = 14
      ICNTR1( 4) = 2
      ICNTR1( 5) = 3
      ICNTR1( 6) = 1
      ICNTR1( 7) = NTYTA
      ICNTR1( 8) = NCONTS 
      ICNTR1( 9) = 3 * NOEUDS 
      ICNTR1(10) = NOPTIO
C
      IF ( INDICV .EQ. 0 ) THEN
         F1(9) = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8))/8.
         F2(9) = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8))/8.
         F3(9) = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8))/8.
      END IF
      CNTR2(1) = F1(9)
      CNTR2(2) = F2(9)
      CNTR2(3) = F3(9)
C
C    CALCUL DE LA MATRICE D ELASTICITE
C    ---------------------------------
      IF ( (IABS(NOTELM(1)).LT.20) .OR. 
     +   (IABS(NOTELM(1)).GT.100 .AND. IABS(NOTELM(1)).LT.120)) GO TO 3

      IF ( NOTELM(1) .GE. 0 ) THEN
          NOTELM(1) = NOTELM(1) - 20
      ELSE
          NOTELM(1) = NOTELM(1) + 20
      END IF

      XX = F1(9)
      YY = F2(9)
      ZZ = F3(9)
      NCOMP = 1
      IF ( NOTELM(1) .LE. 0 .AND. IABS(NOTELM(1)).LT.100) THEN
         LVAL = 21
         CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
      ELSE IF ( NOTELM(1) .LE. 0 .AND. IABS(NOTELM(1)).GE.100) THEN
         LVAL = 21*2
         CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
      ELSE IF ( NOTELM(1) .GE. 0 .AND. NOTELM(1).LT.100) THEN
         LVAL = 2
         CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
      ELSE IF ( NOTELM(1) .GE. 0 .AND. NOTELM(1).GE.100) THEN
         LVAL = 2
         CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
      END IF

    3 CONTINUE
C
      IF ( IABS(NOTELM(1)).LT.100) THEN
         NOTE = NOTELM(1)
      ELSE IF (NOTELM(1).LT.0) THEN
         NOTE = NOTELM(1)  + 100
      ELSE IF (NOTELM(1).GT.0) THEN
         NOTE = NOTELM(1)  - 100
      END IF

      CALL E73ELA(VOLM,NOTE,ELAS(1,1,1))
      NIN3 = 1
      IF (NOTELM(1).EQ.101) THEN
         CALL E73ELA(VOLM(3),NOTE,ELAS(1,1,2))
         NIN3 = 2
      ELSE IF (NOTELM(1).EQ.-101) THEN
         CALL E73ELA(VOLM(10),NOTE,ELAS(1,1,2))
         NIN3 = 2
      ELSE IF (NOTELM(1).EQ.-102) THEN
         CALL E73ELA(VOLM(22),NOTE,ELAS(1,1,2))
         NIN3 = 2
      END IF

      DO 100 IND3 = 1,NIN3
         CALL AB0D(6,6,9,ELAS(1,1,IND3),DEFO,ED(1,1,IND3))
 100  CONTINUE
C
C     RANGER ED DANS LES 6 BLOCS GBLOC
C     --------------------------------
      DO 4 I=1,3
         DO 4 J=1,3
            J2 = 3 * (J-1) + I
            DO 4 K=1,2
               DO 4 M=1,3
                  I1 = 3 * (K-1) + I
                  J1 = 3 * (M-1) + J
                  DO 200 IND3 = 1,NIN3
                     GBLOC(K,M,J2,IND3) = ED(I1,J1,IND3)
 200              CONTINUE
    4 CONTINUE
C
C    CALCUL DE  E * D * DFIDP PAR BLOC ET RANGEMENT DANS CNTR3
C    ---------------------------------------------------------
      DO 6 K=1,2
         DO 6 M=1,3
            DO 5 I=1,3
               DO 5 J=1,8
                  DO 300 IND3 = 1,NIN3
                      C(I,J,IND3) = 0.D+00
                      DO 51 KK=1,3
                         IND = 3 * (KK-1) + I
                         C(I,J,IND3) = C(I,J,IND3) + 
     +                       GBLOC(K,M,IND,IND3) * DFIDP(KK,J)
   51                 CONTINUE
                      I1 = 3 * (K-1) + I
                      J1 = 8 * (M-1) + J
                      KKE = 6 * ( IJT(J1) - 1 ) + I1
                      KKK = KKE + NNN2 * (IND3 -1) 
                      CNTR3(KKK) = C(I,J,IND3) / DELTA
  300             CONTINUE 
    5       CONTINUE
    6 CONTINUE

      KK = 144 
C
C    CONTRIBUTIONS DES CONTRAINTES INITIALES
C    ---------------------------------------
      IF (NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 2) GO TO 10

      IF (IABS(EXNOT).GT.100) THEN
         WRITE(IMPRIM,1000)
         CALL ARRET(1000)
      END IF

      IF ( IABS(NOTELF(1)) .LT. 20 ) GO TO 7
      XX = F1(9)
      YY = F2(9)
      ZZ = F3(9)
      NCOMP = 6
      CALL SPSIGM(NDSDE,XX,YY,ZZ,NDSM,NCOMP,VO1F(1,1))
    7 CONTINUE
      DO 9 N=1,NDSM
         DO 8 I=1,6
            KKI = KK + N + NDSM*(I-1)
            CNTR3(KKI) = VO1F(N,I)
    8    CONTINUE
    9 CONTINUE
      KK = KKI
C
C    CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C    ----------------------------------------
   10 CONTINUE
      IF ( NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 4) RETURN
      IF ( IABS(EXNOT) . GT. 100) THEN
           WRITE(IMPRIM,2000)
           CALL ARRET(2000)
      END IF

      IF ( IABS(NOTELM(1)) .LT. 20 ) GO TO 11
      XX = F1(9)
      YY = F2(9)
      ZZ = F3(9)
      NCOMP = 1
      LVAL = 1
      CALL SPDILA(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM(22))
   11 CONTINUE
      DO 12 J=1,6
         EE(J,1) = ELAS(J,1,1) + ELAS(J,2,1) + ELAS(J,3,1)
   12 CONTINUE
      ALP125 = VOLM(22) * .125D0
      KKT = KK
      DO 14 J=1,8
         DO 13 I=1,6
            KKTN = KKT + 6*(J-1) +I
            CNTR3(KKTN) = -ALP125 * EE(I,1)
   13    CONTINUE
   14 CONTINUE
C1000 FORMAT (1X,'%% ERROR EC3Q1D :  INTIAL STRESSES WITH LOSSES',/,    #GB
C    +           '   NOT YET IMPLEMENTED ')                             #GB
C2000 FORMAT (1X,'%% ERROR EC3Q1D : THERMIC STRESSES WITH LOSSES ',/,   #GB
C    +           '   NOT YET IMPLEMENTED ')                             #GB
 1000 FORMAT (1X,'%% ERREUR EC3Q1D :CONTRAINTES INTIALES AVEC PERTES',/,#F
     +           '   NON IMPLEMENTEES ')                                #F
 2000 FORMAT (1X,'%% ERREUR EC3Q1D :CONTRAINTE THERMIQUE AVEC PERTE',/, #F
     +           '   NON IMPLEMENTEE  ')                                #F
      END
