      SUBROUTINE EM3Q1X(NBPOLY,NPI,POIDS,POL,DPOL,VOL,NDSDE,X,Y,Z,
     +                  NOTELM,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP EM3Q1X : CALCUL DE LA MASSE ELEMENTAIRE POUR L' HEXA3Q1D
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBPOLY : NOMBRE DE POLYNOMES
C  NPI    : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C           SUR LE CUBE DE REFERENCE
C  POIDS  : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  POL    : VALEURS DES POLYNOMES DE BASE DE Q1(R3)
C           AUX POINTS D INTEGRATION
C  DPOL   : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C           AUX POINTS D INTEGRATION
C  VOL    : MASSE VOLUMIQUE CONSTANTE SUR L ELEMENT
C  NDSDE  : SOUS DOMAINE DE L' ELEMENT
C  X,Y,Z  : COORDONNEES DES NOEUDS DE L ELEMENT
C  NOTELM : OPTION DE TRAITEMENT DU VOLUME
C  OUT :
C  ---
C  AE     : MATRICE ELEMENTAIRE DE MASSE STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :  PL.GEORGE INRIA 1983
C  ..................................................................
      DIMENSION X(*),Y(*),Z(*),NOTELM(*)
      DOUBLE PRECISION POL(8,*),DPOL(3,8,*),AE(*),F1,F2,F3,DFM1,
     +                 DELTA,DP,S,SS,VOL(*),XX,YY,ZZ,POIDS(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,IJT(24),F1(9),F2(9),F3(9),
     +              DFM1(3,3,8),DP(3,8,8),DELTA(8),SS(36),NXX(326)
C
      CALL AZEROD(1,1,300,AE)
      IF ( INDICV ) 1,1,2
    1 CALL E13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
      INDICV = 1
    2 CONTINUE
C
C    F1 , F2 , F3 , DFM1 , DELTA , IJT , DP PRETS A L EMPLOI
C    --------------------------------------------------------
      IF ( IABS(NOTELM(1) ) .NE. 20 ) GO TO 3
      XX = F1(9)
      YY = F2(9)
      ZZ = F3(9)
      LVAL = 1
      CALL SPROTC(NDSDE,XX,YY,ZZ,LVAL,LVAL,VOL)
    3 CONTINUE
C
      N  = 0
      DO 6 J=1,NBPOLY
         DO 5 I=1,J
            S = 0.D00
            DO 4 L=1,NPI
               S = S + POIDS(L) * DELTA(L) * POL(J,L) * POL(I,L)
    4       CONTINUE
            N = N + 1
            SS(N) = S * VOL(1)
    5    CONTINUE
    6 CONTINUE
C
C    PLONGER SS DANS AE
C    ------------------
      CALL PLMASD(NBPOLY,3,SS,IJT,AE)
      END
