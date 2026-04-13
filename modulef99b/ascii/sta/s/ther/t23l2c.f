      SUBROUTINE T23L2C(NBPOIN,NBPOF,NOPOF,POLYF,DPOLYF,X,
     +                  GL,DGL,DELTA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. T23L2C
C                         -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES COORDONNEES D UN POINT D UNE FACE
C ----- ET DU JACOBIEN DE L APPLICATION G : FACE R **2 -> FACE R **3
C
C PARAMETRES D ENTREE :
C ---------------------
C NBPOIN : NBRE DE POINTS DE L ELEMENT TRIDIMENSIONNEL COMPLET
C NBPOF  : NBRE DE POINTS DEFINISSANT L APPLICATION G DE LA FACE
C NOPOF  : NO DANS L ELEMENT DES NBPOF POINTS DE LA FACE
C POLYF  : POLYF(I)=VALEUR DU I-EME POLYNOME EN CE POINT
C DPOLYF : DPOLYF(I,J)=VALEUR DE LA I-EME DERIVEE DU J-EME
C                      POLYNOME EN CE POINT
C X      : COORDONNEES DES POINTS DE L ELEMENT  (NBPOIN,3)
C
C PARAMETRE RESULTAT :
C --------------------
C GL     : GL(3) LES 3 COORDONNEES DU POINT SUR LA FACE COURANTE
C DGL    : DGL(2,3) LES 2 DERIVEES DE G EN CE POINT DE LA FACE ACTUELLE
C          DGL(I,J) = D(GL)(J) / DXI
C DELTA  : JACOBIEN DE L APPLICATION G EN CE POINT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
      REAL             X(NBPOIN,*)
      INTEGER          NOPOF(*)
      DOUBLE PRECISION POLYF(NBPOF),DPOLYF(2,NBPOF),GL(*),DGL(2,*),
     +                 DELTA,PPP,DP1,DP2,XX,DSQRT
C
C
C          MISE A ZERO DES TABLEAUX GL ET DGL
C          ---------------------------------
C
           DO 10 I=1,3
           GL ( I ) = 0D0
           DGL(1,I) = 0D0
           DGL(2,I) = 0D0
   10      CONTINUE
C
C     CALCUL DE G : R **2 -> R ** 3 ET DE SES DERIVEES AUX POINTS
C     D INTEGRATION DE LA FACE
C     ----------------------------------------------------------
C
           DO 30 J=1,NBPOF
           K   = NOPOF(J)
           PPP = POLYF(J)
           DP1 = DPOLYF(1,J)
           DP2 = DPOLYF(2,J)
                DO 20 I=1,3
                XX    = X(K,I)
                GL(I) = GL(I) + PPP * XX
                DGL(1,I) = DGL(1,I) + DP1 * XX
                DGL(2,I) = DGL(2,I) + DP2 * XX
   20           CONTINUE
   30      CONTINUE
C
C     CALCUL DU JACOBIEN DELTA DE G
C     -----------------------------
C
      CALL JAR2R3( DGL , DELTA )
C
      END
