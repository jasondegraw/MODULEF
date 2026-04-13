      SUBROUTINE ECAP1X(NBPOLY,NPI,POIDS,P13,DP13,NOTELM,NOTELF,
     +                  SURFAM,SIG0,NOPTIO,
     +                  R,Z,NDSDE,NOREF,NDSM,ICNTR1,CNTR2,CNTR3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES DE L ELEMENT TRIA AP1D
C  ---   TRIANGLE P1-LAGRANGE THERMO-ELASTIQUE
C        VOIR ECAP1D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1984
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),SIG0(NDSM,4,*),CNTR3(*),
     +                 P13(3,*),DP13(2,3,*),F1,F2,DFM1,
     +                 DP,ELAS,D,POIDS(*),RD,ZD,ED1,ED2,EAP,ALF,SIGMA1
      DIMENSION ICNTR1(10),NOTELM(*),NOTELF(*),R(*),Z(*),NOREF(*),
     +                    CNTR2(2)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,NN2(2),IP(6),
     +              F1(4),F2(4),DFM1(4,4),DP(2,3,3),ELAS(10),NN6(6),
     +              ED1(4),ED2(4,3),EAP(4,3,3),SIGMA1(4,6,3),NXX(654)
C
C    CALCUL DE F1,F2,DFM1,DP ( VIA LE COMMON )
C    -----------------------------------------
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      IF(INDICS) 2 , 1 , 2
    1 CALL E1AP1D(NBPOLY,NPI,POIDS,P13,DP13,R,Z)
C
C    LE TABLEAU ICNTR1(10)
C    ---------------------
    2 NPS        =  1
      IASIT2 = 10
      IASIT3 = IASIT2 + 2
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
         CNTR2(2 *(L-1) + 1 ) = F1(L)
         CNTR2(2 *(L-1) + 2 ) = F2(L)
    3 CONTINUE
C
C    LE TABLEAU CNTR3
C    -----------------
      IF ( INDICA .NE. 0 ) GO TO 6
C
C      APPEL DU SP SPELAS MODIFIANT SURFAM
C
      IF ( IABS(NOTELM(1)) .NE. 20 ) GO TO 5
      N      = 0
      RD     = F1(1)
      ZD     = F2(1)
      NCOMP  = 1
      LONG   = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 10
      CALL SPELAS(NDSDE,RD,ZD,N,LONG,NCOMP,SURFAM(1))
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
      DO 9 L=1,NPS
         D = 1.D0 / F1(L)
         ED1 ( 1 ) = ELAS(4) * D
         ED1 ( 2 ) = ELAS(5) * D
         ED1 ( 3 ) = ELAS(6) * D
         ED1 ( 4 ) = ELAS(9) * D
C
C        ED1 * P + ED2 (1 ET 2 ) * DP => SIGMA1(1 A 3)
C        ---------------------------------------------
         CALL AB0D(4,1,NBPOLY,ED1,P13(1,L),SIGMA1(1,1,L))
         CALL AB1D(4,2,NBPOLY,ED2,DP(1,1,L),SIGMA1(1,1,L))
C
C        ED2( 2 ET 3 ) * DP => SIGMA1( 3 A 6)
C        ------------------------------------
         CALL AB0D(4,2,NBPOLY,ED2(1,2),DP(1,1,L),SIGMA1(1,4,L))
C
C        REORDONNER LE TABLEAU SIGMA :
C        ---------------------------
         IDECAL =  24 * ( L - 1 )
         DO 8 J = 1,6
            JJ = IP(J)
            DO 7 I = 1,4
               IJL = 4 * ( JJ - 1 ) + I + IDECAL
               CNTR3(IJL) = SIGMA1(I,J,L)
    7       CONTINUE
    8    CONTINUE
    9 CONTINUE
      KK = 24 
C
C     LES CONTRAINTES INITIALES
C     -------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 15
      IF(NOTELF(1) .NE. 20) GO TO  13
      DO 12 L=1,NPS
         RD     = F1(L)
         ZD     = F2(L)
         NCOMP  = 4
         CALL SPSIGM(NDSDE,RD,ZD,N,NDSM,NCOMP,SIG0(1,1,L))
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
      N      = 0
      LONG   = 1
      CALL SPDILA(NDSDE,RD,ZD,N,LONG,LONG,ALF)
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
         CALL AB0D(4,1,NBPOLY,ED1,P13(1,L),EAP(1,1,L))
   19 CONTINUE
C
C     RANGER LE RESULTAT DANS CNTR3
C     -----------------------------
      DO 20 L=1,NPS
         DO 20 I=1,4
            DO 20 J=1,3
               KKT = KK +  12 * (L - 1) + 4 * (J - 1) + I
               CNTR3(KKT) = EAP(I,J,L)
   20 CONTINUE
      END
