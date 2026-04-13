      SUBROUTINE ECAP2X(NBPOLY,NPI,POIDS,P26,DP26,NOTELM,
     +                  NOTELF,SURFAM,SIG0,NOPTIO,
     +                  R,Z,NDSDE,NOREF,NDSM,ICNTR1,CNTR2,CNTR3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES DE L ELEMENT TRIA AP2C
C  ---   TRIANGLE P2-LAGRANGE THERMO-ELASTIQUE
C        VOIR ECAP2D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1984   F. BAY
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SIG0(NDSM,4,*),CNTR3(*),F1,F2,DFM1,
     +                 DP,ELAS,D,POIDS(*),RD,ZD,ED1,ED2,EAP,ALF,
     +                 SIGMA1(4,12,3),P26(6,*),DP26(2,6,*)
      DIMENSION ICNTR1(10),NOTELM(*),NOTELF(*),R(*),Z(*),NOREF(*),
     +                    CNTR2(6)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(7),F2(7),DFM1(4,7),DP(2,6,7),NN14(14),ELAS(10),
     +              IP(12),NN2(2),ED1(4),ED2(4,3),EAP(4,6,3),NXX(544)
C
C    CALCUL DE F1,F2,DFM1,DP ( VIA LE COMMON )
C    -----------------------------------------
      NTYTA = IINFO('REEL2')
       IF(INDICS) 2 , 1 , 2
    1 CALL E2AP2C(NBPOLY,NPI,POIDS,P26,DP26,R,Z)
C
C    LE TABLEAU ICNTR1(10)
C    ---------------------
    2 NPS        =  3
      IASIT2 = 10
      IASIT3 = IASIT2 + 6
      ICNTR1( 1) =  1
      ICNTR1( 2) =  IASIT2
      ICNTR1( 3) =  IASIT3
      ICNTR1( 4) =  2
      ICNTR1( 5) =  2
      ICNTR1( 6) =  NPS
      ICNTR1( 7) =  NTYTA
      ICNTR1( 8) =  4
      ICNTR1( 9) =  2 * NBPOLY
      ICNTR1(10) =  NOPTIO
C
C    LE TABLEAU CNTR2 COORDONNEES DES POINTS DE CALCUL
C    -------------------------------------------------
      DO 3 L=1,NPS
         CNTR2(2 *(L-1) + 1 ) = F1(L+1)
         CNTR2(2 *(L-1) + 2 ) = F2(L+1)
    3 CONTINUE
C
C    LE TABLEAU CNTR3
C    -----------------
      IF ( INDICA .NE. 0 ) GO TO 6
C
C      APPEL DU SP SPELAS MODIFIANT SURFAM
C
      IF ( IABS(NOTELM(1)) .NE. 20 ) GO TO 5
      ZN     = 0
      RD     = F1(1)
      ZD     = F2(1)
      NCOMP  = 1
      LONG   = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 10
      CALL SPELAS(NDSDE,RD,ZD,ZN,LONG,NCOMP,SURFAM(1))
C
    5 CALL E72AXY(NOTELM(1),SURFAM,ELAS)
      INDICA = 1
C
C    ED = ( ED1 , ED2 , ED3 ) = (E) * (D)
C    ------------------------------------
    6 CONTINUE
      ED2 (1,1) = ELAS(2)
      ED2 (2,1) = ELAS(3)
      ED2 (3,1) = ELAS(5)
      ED2 (4,1) = ELAS(8)
C
      ED2 (1,2) = ELAS(7)
      ED2 (2,2) = ELAS(8)
      ED2 (3,2) = ELAS(9)
      ED2 (4,2) = ELAS(10)
C
      ED2 (1,3) = ELAS(1)
      ED2 (2,3) = ELAS(2)
      ED2 (3,3) = ELAS(4)
      ED2 (4,3) = ELAS(7)
C
      DO 9 L1=1,NPS
         L = L1 + 1
         D = 1.D0 / F1(L)
         ED1 ( 1 ) = ELAS(4) * D
         ED1 ( 2 ) = ELAS(5) * D
         ED1 ( 3 ) = ELAS(6) * D
         ED1 ( 4 ) = ELAS(9) * D
C
C        ED1 * P + ED2 (1 ET 2 ) * DP => SIGMA1(1 A 6)
C        ---------------------------------------------
         CALL AB0D(4,1,NBPOLY,ED1,P26(1,L),SIGMA1(1,1,L1))
         CALL AB1D(4,2,NBPOLY,ED2,DP(1,1,L),SIGMA1(1,1,L1))
C
C        ED2( 2 ET 3 ) * DP => SIGMA1( 7 A 12)
C        -------------------------------------
         CALL AB0D(4,2,NBPOLY,ED2(1,2),DP(1,1,L),SIGMA1(1,7,L1))
C
C        REORDONNER LE TABLEAU SIGMA :
C        ---------------------------
         IDECAL = 48 * ( L1 - 1 )
         DO 8 J = 1,12
            JJ = IP(J)
            DO 7 I = 1,4
               IJL = 4 * ( JJ - 1 ) + I + IDECAL
               CNTR3(IJL) = SIGMA1(I,J,L1)
    7       CONTINUE
    8    CONTINUE
    9 CONTINUE
      KK = 144 
C
C     LES CONTRAINTES INITIALES
C     -------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 15
      IF(NOTELF(1) .NE. 20) GO TO  13
      DO 12 L=1,NPS
         RD     = F1(L+1)
         ZD     = F2(L+1)
         ZN     = 0
         NCOMP  = 4
         CALL SPSIGM(NDSDE,RD,ZD,ZN,NDSM,NCOMP,SIG0(1,1,L))
   12 CONTINUE
   13 CONTINUE
C
C     RANGER SIG0 DANS CNTR3
C     ----------------------
      DO 14 L=1,NPS
         DO 14 J=1,4
            DO 14 N=1,NDSM
               KKI = KK + 4 * NDSM * ( L-1) + NDSM * (J-1) + N
               CNTR3(KKI) = SIG0(N,J,L)
   14 CONTINUE
      KK = KKI
C
C     LES CONTRAINTES THERMIQUES
C     --------------------------
   15 CONTINUE
      IF ( NOPTIO .EQ. 4 ) RETURN
      ALF = SURFAM(11)
      IF ( IABS( NOTELM(1) ) .NE. 20 ) GO TO 17
      IF ( INDICP .NE. 0 ) GO TO 18
      RD     = F1(1)
      ZD     = F2(1)
      ZN      = 0
      LONG   = 1
      CALL SPDILA(NDSDE,RD,ZD,ZN,LONG,LONG,ALF)
   17 CONTINUE
      INDICP = 1
   18 CONTINUE
C
C     SIGMA(TETA) = - (E) * (ALF) * (P) (R,Z)
C     ED1 = (E) * (ALF)
C
      ED1(1) = - (ELAS(1) + ELAS(2) + ELAS(4) ) * ALF
      ED1(2) = - (ELAS(2) + ELAS(3) + ELAS(5) ) * ALF
      ED1(3) = - (ELAS(4) + ELAS(5) + ELAS(6) ) * ALF
      ED1(4) = - (ELAS(7) + ELAS(8) + ELAS(9) ) * ALF
C
C     ED1 * P => EAP
C
      DO 19 L=1,NPS
         CALL AB0D(4,1,NBPOLY,ED1,P26(1,L+1),EAP(1,1,L))
   19 CONTINUE
C
C     RANGER LE RESULTAT DANS CNTR3
C     -----------------------------
      DO 20 L=1,NPS
         DO 20 I=1,4
            DO 20 J=1,6
               KKT = KK +  24 * (L - 1) + 4 * (J - 1) + I
               CNTR3(KKT) = EAP(I,J,L)
   20 CONTINUE
      END
