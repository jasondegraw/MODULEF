      SUBROUTINE ESCPHX(NP,NOREF,NDSM,VP,VPA,X,Y,Z,SURM,SURF,
     +                  ARETE,POINT,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: CALCUL DES SECONDS MEMBRES POUR L'ELEMENT DE PLAQUE TRIACPH1.
C  ---  COUPLAGE DE L'ELEMENT DE MEMBRANE TRIA2P3D ET DE L'ELEMENT
C       DE PLAQUE TRIACLTR
C  PARAMETRES D'ENTREE:
C   NP    : NOMBRE DE POINTS DE L ELEMENT
C   X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT (GLOBALES)
C   CSI,ETA: ABSCISSE ET ORDONNEE DES SOMMETS EN COORDONNEES LOCALES
C   SURM  : CAS ISOTROPE: SURM(1)=MODULE DE YOUNG
C                         SURM(2)=COEFFICIENT DE POISSON
C                         SURM(3)=EPAISSEUR
C                         SURM(4)=0. EFFORTS GLOBAUX
C                         SURM(4)=1. EFFORTS LOCAUX
C           CAS ANISOTROPE: PAS ENCORE PROGRAMME
C   SURF  : TABLEAU DES FORCES SURFACIQUES (VALEURS AUX 3 SOMMETS)
C         SURF(I,1)= I-EME CHARGE AU SOMMET. 1ERE COMPOSANTE
C         SURF(I,2)= I-EME CHARGE AU SOMMET. 2EME COMPOSANTE
C         SURF(I,3)= I-EME CHARGE AU SOMMET. 3EME COMPOSANTE
C   ARETE : TABLEAU DES FORCES LINEIQUES(VALEURS AUX 3 ARETES)
C    ARETE(I,1)= I-EME EFFORT SUR L ARETE. 1-ERE COMPOSANTE (FX)
C    ARETE(I,2)= I-EME EFFORT SUR L ARETE. 2-EME COMPOSANTE (FY)
C    ARETE(I,3)= I-EME EFFORT SUR L ARETE. 2-EME COMPOSANTE (FZ)
C    ARETE(I,4)= I-EME EFFORT SUR L ARETE. 2-EME COMPOSANTE (MT)
C   POINT : TABLEAU DES FORCES PONCTUELLES (DIRAC) TABLEAU EST ASSEMBLE
C           DANS S.P. THERM3    ET CONDUIT A UN TABLEAU ASSOCIE A TAE
C  NOREF  : NUMEROS DE REFERENCE DES ARETES
C  NDSM   : NBRE DES SECONDS MEMBRES
C  PARAMETRES RESULTATS:
C   BE    : TABLEAU DES SECONDS MEMBRES , BE(NDSM,27)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: S. FAYOLLE               INRIA    1986
C ....................................................................
      DOUBLE PRECISION X21,X31,Y21,Y31,X32,Y32,DELTA,DELTA1,DELTA2,
     +                 DELTA3,XL,YL,XLL,YLL,PDF,PDM,DSQRT,ARELON,XNU,
     +                 YNU,XJI,YJI,T(3,3),DEP(9),P(9),PX(9),PY(9),
     +                 ARETM(23,2,18),ARETF(23,12),SURFM(23,2,7),
     +                 SURFF(70),VP(7,9),VPA(3,3,9),B(9,23),A(9,9),
     +                 TAUX(23,18),GAUSS(2)
      DOUBLE PRECISION SURM,SURF,ARETE,POINT,BE
      DIMENSION SURM(*),SURF(NDSM,*),BE(NDSM,*),POINT(NDSM,*),
     +          ARETE(NDSM,*),X(*),Y(*),Z(*),NOREF(*),IP(18)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,X21,Y21,X31,Y31,DELTA,
     +              SOL(30,9),X32,Y32,A,T,CSI(3),ETA1(3),NW1(550)
      EQUIVALENCE(TAUX(1,10),B(1,1))
      DATA GAUSS/ -.577350269189626 D0 , .577350269189626 D0 /
      DATA IP/1,2,3,10,11,12,4,5,6,13,14,15,7,8,9,16,17,18/
C
      IF(INDICS) 8,8,9
    8 CALL LOCALE(X,Y,Z,T,CSI,ETA1)
      X21    = CSI(2) - CSI(1)
      Y21    = ETA1(2) - ETA1(1)
      X31    = CSI(3) - CSI(1)
      Y31    = ETA1(3) - ETA1(1)
      X32    = CSI(3) - CSI(2)
      Y32    = ETA1(3) - ETA1(2)
      DELTA  = X21*Y31 - X31*Y21
      CALL FBASE(CSI,ETA1)
      INDICS = 1
    9 CONTINUE
C
      IF(INDICE) 10,10,11
   10 DO 13 I1=1,9
        DO 12 I2=1,9
        A(I2,I1)=0.D0
   12   CONTINUE
   13 CONTINUE
C
      A(1,1)=1.D0
      A(4,4)=1.D0
      A(7,7)=1.D0
      A(2,2)=X21
      A(3,2)=X31
      A(2,3)=Y21
      A(3,3)=Y31
      A(5,5)=X32
      A(6,5)=-X21
      A(5,6)=Y32
      A(6,6)=-Y21
      A(8,8)=-X31
      A(9,8)=-A(5,5)
      A(8,9)=-Y31
      A(9,9)=-A(5,6)
      INDICE=1
C
   11 DO 17 I=1,NDSM
        IF (SURM(4) .EQ. 1) GO TO 15
        K1 = 1
        K2 = 2
        K3 = 3
        DO 16 J=1,3
          FX=ARETE(I,K1)
          FY=ARETE(I,K2)
          FZ=ARETE(I,K3)
          ARETE(I,K1)=T(1,1)*FX+T(1,2)*FY+T(1,3)*FZ
          ARETE(I,K2)=T(2,1)*FX+T(2,2)*FY+T(2,3)*FZ
          ARETE(I,K3)=T(3,1)*FX+T(3,2)*FY+T(3,3)*FZ
          K1 = K1 + 4
          K2 = K2 + 4
          K3 = K3 + 4
   16   CONTINUE
        FX=SURF(I,1)
        FY=SURF(I,2)
        FZ=SURF(I,3)
        SURF(I,1)=T(1,1)*FX+T(1,2)*FY+T(1,3)*FZ
        SURF(I,2)=T(2,1)*FX+T(2,2)*FY+T(2,3)*FZ
        SURF(I,3)=T(3,1)*FX+T(3,2)*FY+T(3,3)*FZ
   15 CONTINUE
C
      DO 14 J=1,27
   14   BE(I,J)=0.D0
   17 CONTINUE
C
C   STOCKAGE DE BE : ALLURE STANDARD
C
      DO 23 I=1,NDSM
        DO 18 K=1,7
         SURFM(I,1,K)=SURF(I,1)
          SURFM(I,2,K)=SURF(I,2)
   18   CONTINUE
        DO 19 K=1,3
          SURFF(K+17*(I-1))=SURF(I,3)
   19   CONTINUE
        K1 = 1
        K2 = 2
        K3 = 3
        K4 = 4
        DO 22 L=1,3
          DO 20 K=1,3
            ARETM(I,1,K+3*(L-1))=ARETE(I,K1)
            ARETM(I,2,K+3*(L-1))=ARETE(I,K2)
   20     CONTINUE
          K1 = K1 + 4
          K2 = K2 + 4
          DO 21 K=1,2
            ARETF(I,2*K-1+4*(L-1))=ARETE(I,K3)
            ARETF(I,2*K+4*(L-1))=ARETE(I,K4)
   21     CONTINUE
          K3 = K3 + 4
          K4 = K4 + 4
   22   CONTINUE
   23 CONTINUE
C
      DO 51 J=1,2
        DO 24 I=1,NDSM
          DO 24 NP=1,9
          B(NP,I) = 0.D0
   24   CONTINUE
C
C CONTRIBUTIONS SURFACIQUES DE MEMBRANE
C
        DO 27 I=1,NDSM
          DO 26 NP=1,9
            DO 25 K=1,7
              B(NP,I)=B(NP,I)+VP(K,NP)*SURFM(I,J,K)
   25       CONTINUE
            B(NP,I)=B(NP,I)*DELTA
   26     CONTINUE
   27   CONTINUE
C
C   CONTRIBUTIONS LINEIQUES DE MEMBRANE
C
        IF(NOREF(1)) 28,28,29
   29   DELTA1=DSQRT(X21*X21+Y21*Y21)
        DO 32 I=1,NDSM
          DO 31 NP=1,2
            DO 30 K=1,3
              B(NP,I)=B(NP,I)+VPA(K,1,NP)*ARETM(I,J,K)*DELTA1
              NNP=NP+NP+2
              B(NNP,I)=B(NNP,I)+VPA(K,1,NNP)*ARETM(I,J,K)*DELTA1
   30       CONTINUE
   31     CONTINUE
   32   CONTINUE
C
   28   IF(NOREF(2)) 33,33,34
   34   DELTA2=DSQRT(X32*X32+Y32*Y32)
        DO 37 I=1,NDSM
          DO 36 NP=4,5
            DO 35 K=1,3
              B(NP,I)=B(NP,I)+VPA(K,2,NP)*ARETM(I,J,K+3)*DELTA2
              NNP=NP+NP-1
              B(NNP,I)=B(NNP,I)+VPA(K,2,NNP)*ARETM(I,J,K+3)*DELTA2
   35       CONTINUE
   36     CONTINUE
   37   CONTINUE
C
   33   IF(NOREF(3)) 38,38,39
   39   DELTA3=DSQRT(X31*X31+Y31*Y31)
        DO 44 I=1,NDSM
          DO 41 NP=1,3,2
            DO 40 K=1,3
              B(NP,I)=B(NP,I)+VPA(K,3,NP)*ARETM(I,J,K+6)*DELTA3
   40       CONTINUE
   41     CONTINUE
          DO 43 NP=7,8
            DO 42 K=1,3
              B(NP,I)=B(NP,I)+VPA(K,3,NP)*ARETM(I,J,K+6)*DELTA3
   42       CONTINUE
   43     CONTINUE
   44   CONTINUE
C
   38   CALL TAB0D(NDSM,9,9,B,A,BE)
C
        IF(J-1) 45,45,46
   45   DO 48 I=1,NDSM
          DO 47 NP=1,9
            TAUX(I,NP)=BE(I,NP)
   47    CONTINUE
   48   CONTINUE
        GO TO 51
   46   DO 50 I=1,NDSM
          DO 49 NP=1,9
            TAUX(I,NP+9)=BE(I,NP)
   49     CONTINUE
   50   CONTINUE
   51 CONTINUE
C
      DO 53 I=1,NDSM
        DO 52 NP=1,18
          BE(I,NP)=TAUX(I,IP(NP))
   52   CONTINUE
   53 CONTINUE
C
C CONTRIBUTIONS SURFACIQUES DE FLEXION
C
      CALL TNCLTR(NDSM,BE(NDSM,19),SURFF,CSI,ETA1)
      DO 54 K=1,NDSM
        DO 54 I=1,9
   54   BE(K,I+18)=DELTA*BE(K,I+18)/6.D0
C
C   CONTRIBUTIONS LINEIQUES DE FLEXION
C
      DO 60 I=1,3
        IF( NOREF(I) ) 55,60,55
   55   J = MOD(I,3) + 1
        XJI = CSI(J) - CSI(I)
        YJI = ETA1(J) - ETA1(I)
        ARELON = DSQRT(XJI**2 + YJI**2)
        XNU = YJI/ARELON
        YNU = -XJI/ARELON
        DO 59 L=1,2
          XL = .5D0*XJI*GAUSS(L) + .5D0*(DBLE(CSI(I)) + DBLE(CSI(J)))
          YL = .5D0*YJI*GAUSS(L) + .5D0*(DBLE(ETA1(I)) + DBLE(ETA1(J)))
          XLL = XL*XL
          YLL = YL*YL
          DO 58 K = 1,NDSM
            PDF = .5D0*ARELON * ARETF( K , 2*L-1 +4*(I-1) )
            PDM = .5D0*ARELON * ARETF( K , 2*L +4*(I-1) )
            IF(PDF .EQ. 0.D0 .AND. PDM .EQ. 0.D0) GO TO 59
            K1 = 0
            DO 56 JJ = 1,9
              IF( I .EQ. 1 ) K1 = 20
              IF( I .EQ. 3 ) K1 = 10
              P(JJ) = SOL(K1+1,JJ)+SOL(K1+2,JJ)*XL+SOL(K1+3,JJ)*YL+
     +                SOL(K1+4,JJ)*XLL+SOL(K1+5,JJ)*XL*YL+
     +                SOL(K1+6,JJ)*YLL+SOL(K1+7,JJ)*XLL*XL+
     +                SOL(K1+8,JJ)*YLL*YL+SOL(K1+9,JJ)*XLL*YL+
     +                SOL(K1+10,JJ)*XL*YLL
              PX(JJ) =SOL(K1+2,JJ)+2*SOL(K1+4,JJ)*XL+SOL(K1+5,JJ)*YL+
     +                3*SOL(K1+7,JJ)*XLL+2*SOL(K1+9,JJ)*XL*YL+
     +                SOL(K1+10,JJ)*YLL
              PY(JJ) =SOL(K1+3,JJ)+SOL(K1+5,JJ)*XL+2*SOL(K1+6,JJ)*YL+
     +                3*SOL(K1+8,JJ)*YLL+SOL(K1+9,JJ)*XLL+
     +                2*SOL(K1+10,JJ)*XL*YL
   56       CONTINUE
            DO 57 JJ=1,9
              BE(K,JJ+18) = BE(K,JJ+18) + PDF * P(JJ) +
     +                   PDM * ( PX(JJ) * XNU + PY(JJ) * YNU )
   57       CONTINUE
   58     CONTINUE
   59   CONTINUE
   60 CONTINUE
C
C   RE-AMENAGEMENT DE BE(NDSM,27): MATRICE DE PLAQUE
C
      IOPT=0
      CALL SCRICB(BE,NDSM,27,IOPT)
C
C   CHANGEMENT DE REPERE: LOCAL -> GLOBAL
C
      DO 61 I=1,9
        DO 61 J=1,9
   61   TAUX(I,J)=0.D0
      TAUX(1,1)=T(1,1)
      TAUX(1,4)=T(1,2)
      TAUX(1,7)=T(1,3)
      TAUX(2,2)=T(1,1)
      TAUX(2,3)=T(1,2)
      TAUX(3,2)=T(2,1)
      TAUX(3,3)=T(2,2)
      TAUX(4,1)=T(2,1)
      TAUX(4,4)=T(2,2)
      TAUX(4,7)=T(2,3)
      TAUX(5,5)=T(1,1)
      TAUX(5,6)=T(1,2)
      TAUX(6,5)=T(2,1)
      TAUX(6,6)=T(2,2)
      TAUX(7,1)=T(3,1)
      TAUX(7,4)=T(3,2)
      TAUX(7,7)=T(3,3)
      TAUX(8,8)=T(1,1)
      TAUX(8,9)=T(1,2)
      TAUX(9,8)=T(2,1)
      TAUX(9,9)=T(2,2)
C
      DO 66 I=1,NDSM
        J1=0
        DO 65 NBLOC=1,3
          DO 63 JC=1,9
          S=0.D0
            DO 62 IR=1,9
   62       S=S+TAUX(IR,JC)*BE(I,IR+J1)
   63     DEP(JC)=S
          DO 64 JC=1,9
   64       BE(I,JC+J1)=DEP(JC)
        J1=J1+9
   65   CONTINUE
   66 CONTINUE
C
      END
