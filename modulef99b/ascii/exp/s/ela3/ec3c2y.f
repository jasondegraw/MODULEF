       SUBROUTINE EC3C2Y(NNO,NPO,X,Y,Z,NPI,IJT,POIDS,VP1,NBAR,
     +                  VDPQ2,VDPQ1,NOTELM,NDSDE,LVOL,VOL,ELAS,
     +                   SIGMAE,DSIGMA ,LVECT,
     +                  DELTA,DF,DFINV,XINT,YINT,ZINT,A2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES TABLEAUX SIGMAE ET DSIGMA
C  ---        CONTRAINTES ELEMENTAIRES D UN ELEMENT
C             HEXA3Q2D OU HEXA3Q2C ELASTIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C  -------------------
C  NTYP         : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C  NPE          : NOMBRE DE POINTS DE L ELEMENT
C  IJT          : PERMUTATION
C  NPI          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                 SUR LE CUBE DE REFERENCE
C  POIDS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  X,Y,Z        : COORDONNEES DES NOEUDS DE L ELEMENT
C  ELAS         : MATRICE D ELASTICITE DE L ELEMENT
C  VDPQ2        : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C  VDPQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C  POLQ2        : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C  POLQ1        : VALEURS DES POLYNOMES DE BASE DE Q1(R3)
C  POUR CES POL. OU DP. CES VALEURS  SONT AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  SIGMAE       : COORDONNEES DES POINTS OU ON CALCULE LES CONTRAINTE
C  DSIGMA       : VALEURS DES CONTRAINTES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  : D. STEER 1990
C  ...................................................................
      DIMENSION NOTELM(LVECT,*),XINT(LVECT,NPI),YINT(LVECT,NPI),
     +          ZINT(LVECT,NPI)
      REAL X(LVECT,NPO),Y(LVECT,NPO),Z(LVECT,NPO),SIGMAE(LVECT,3,*)
      DOUBLE PRECISION POIDS(NPI),VP1(NNO,NPI),
     +           VDPQ1(3,NPO,NPI),VDPQ2(3,NNO,NPI),DELTA(LVECT,NPI),
     +           A2(LVECT,3,NNO,NPI),ELAS(9,LVECT),
     +           DFINV(LVECT,3,3),DF(LVECT,3,3) ,VOL(LVOL,LVECT),
     +                 DSIGMA(LVECT,6,60,*)
      INTEGER IJT( *),NU(9)
C
      COMMON/THELA0/INDICV,IN2,IN3,IN4,NN(1020)
      DATA NU / 1, 3, 9, 7, 14, 19, 21, 27, 25/
      DATA NBPCC /9/
C
C   -----  CALCUL DE DELTA  -----
C
      IF(INDICV) 7,7,8
7      IF (ABS(NOTELM(1,1)) .GE. 20) THEN
      INDICE=2
      ELSE
         INDICE = 1
      END IF
      CALL FONBAS(3,3,NNO,NPO,NPI,VP,VP1,VDPQ2,VDPQ1,X,Y,Z,
     +            A2,XINT,YINT,ZINT,DELTA,DFINV,DF,INDICE,LVECT)
       INDICV=1
8      IF ( (NOTELM(1,1)) .EQ. 20 . OR . NOTELM(1,1) .EQ.-21 ) THEN
C
         LVAL1 = 1
         CALL SPUVEL('ELAS',NDSDE,XINT(1,NBAR),YINT(1,NBAR),
     +    ZINT(1,NBAR),LVAL1,LVOL,LVECT,VOL,1)
       ENDIF
         IF(NOTELM(1,1) .GT. 0) THEN
C           --------------
            DO 13 LV =1,LVECT
               XMU   = VOL(1,LV)/(2.*(1.+VOL(2,LV)))
               XLAM  = VOL(1,LV)*VOL(2,LV)/((1.+VOL(2,LV))*
     +                 (1.-2.*VOL(2,LV)))
               ELAS(1,LV) = XLAM + 2. * XMU
               ELAS(3,LV) = XLAM + 2. * XMU
               ELAS(6,LV) = XLAM + 2. * XMU
               ELAS(2,LV) = XLAM
               ELAS(4,LV) = XLAM
               ELAS(5,LV) = XLAM
               ELAS(7,LV) = XMU
               ELAS(8,LV) = XMU
               ELAS(9,LV) = XMU
13           CONTINUE
      END IF
C
      DO 11 L=1,NBPCC
      L1=NU(L)
C        B = DELTA * (DF)-1 * VDPQ2(NU(L))
C BLOC1
      DO 10 J=1,NNO
       DO 10 LV=1,LVECT
        J1=IJT(J)
           DSIGMA(LV,1,J1,L) = ELAS(1,LV)*A2(LV,1,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,2,J1,L) = ELAS(2,LV)*A2(LV,1,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,3,J1,L) = ELAS(4,LV)*A2(LV,1,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,4,J1,L) = ELAS(7,LV)*A2(LV,2,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,5,J1,L) = 0
            DSIGMA(LV,6,J1,L) = ELAS(9,LV)*A2(LV,3,J,L1) / DELTA(LV,L1)
C BLOC2
        J1=IJT(J+NNO)
            DSIGMA(LV,1,J1,L) = ELAS(2,LV)*A2(LV,2,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,2,J1,L) = ELAS(3,LV)*A2(LV,2,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,3,J1,L) = ELAS(5,LV)*A2(LV,2,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,4,J1,L) = ELAS(7,LV)*A2(LV,1,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,5,J1,L) = ELAS(8,LV)*A2(LV,3,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,6,J1,L) = 0
C BLOC3
        J1=IJT(J+NNO*2)
            DSIGMA(LV,1,J1,L) = ELAS(4,LV)*A2(LV,3,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,2,J1,L) = ELAS(5,LV)*A2(LV,3,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,3,J1,L) = ELAS(6,LV)*A2(LV,3,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,4,J1,L) = 0
            DSIGMA(LV,5,J1,L) = ELAS(8,LV)*A2(LV,2,J,L1) / DELTA(LV,L1)
            DSIGMA(LV,6,J1,L) = ELAS(9,LV)*A2(LV,1,J,L1) / DELTA(LV,L1)
   10        CONTINUE
   11        CONTINUE
      CALL AZEROR(1,3,NBPCC,SIGMAE)
      DO 14 NL=1,NBPCC
      DO 14 LV=1,LVECT
            SIGMAE(LV,1,NL) = XINT(LV,NU(NL))
            SIGMAE(LV,2,NL) = YINT(LV,NU(NL))
            SIGMAE(LV,3,NL) = ZINT(LV,NU(NL))
   14 CONTINUE
      END
