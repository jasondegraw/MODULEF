      SUBROUTINE T33L2C(NBPOIN,NBPOF,NOPOF,POLYF,DPOLYF,X,
     +                  NPIF,POIDSF,NFACE,NR,NOTELM,ECHANG,DRAIDF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CONTRIBUTION D UNE FACE A LA MATRICE DE CONDUCTIVITE
C ----- D UN ELEMENT TRIDIMENSIONNEL LAGRANGE DEGRE 2 ISOPARAMETRIQUE
C PARAMETRES D ENTREE :
C ---------------------
C NBPOIN : NBRE DE POINTS DE L ELEMENT TRIDIMENSIONNEL COMPLET
C NBPOF  : NBRE DE POINTS DEFINISSANT L APPLICATION G DE LA FACE
C NOPOF  : NO DANS L ELEMENT DES NBPOF POINTS DE LA FACE
C POLYF  : POLYF(I,J)=VALEUR DU I-EME POLYNOME AU J-EME POINT D INTEGRAT
C DPOLYF : DPOLYF(I,J,L)=VALEUR DE LA I-EME DERIVEE DU J-EME
C                      POLYNOME AU L-EME POINT D INTEGRATION DE LA
C                      FACE
C X      : COORDONNEES DES POINTS DE L ELEMENT  (NBPOIN,3)
C NPIF   : NOMBRE DE POINTS D INTEGRATION SUR CETTE FACE
C POIDSF : LES NPIF POIDS DE LA FORMULE D INTEGRATION DE LA FACE
C NR     : NO REFERENCE DE LA FACE
C PARAMETRE RESULTAT :
C --------------------
C DRAIDF : CONTRIBUTION DE LA FACE A LA MATRICE DE CONDUCTIVITE
C          MATRICE (NPIF,NPIF) REELLE DOUBLE PRECISION SYMETRIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
      REAL             X(NBPOIN,*),G(1)
      INTEGER          NOPOF(*)
      DOUBLE PRECISION POLYF(NBPOF,NPIF),DPOLYF(2,NBPOF,NPIF),GL,DGL,
     +                 DELTA,DRAIDF(*),POIDSF(NPIF)
              DIMENSION ECHANG(*)
      COMMON / THELA0 /NTHE(800),GL(3),DGL(6),DELTA,G,I,J,K,L,
     +                 NTHEL(199)
C
C     MISE A ZERO DU TABLEAU DRAIDF
C     -----------------------------
      CALL AZEROD(NBPOF * (NBPOF + 1) / 2 , 1,1,DRAIDF)
C
C     BOUCLE SUR LES NPIF POINTS D INTEGRATION DE LA FACE
C     ---------------------------------------------------
           DO 100 L=1,NPIF
C
C          RECHERCHE DES COORDONNEES DU POINT ET DU JACOBIEN DE G
C
           CALL T23L2C(NBPOIN,NBPOF,NOPOF,POLYF(1,L),DPOLYF(1,1,L),X,
     +                 GL,DGL,DELTA)
C
C          RECHERCHE DU COEFFICIENT D ECHANGE EN CE POINT DE LA FACE
C          ---------------------------------------------------------
           IF( ABS(NOTELM) .GE. 20 ) THEN
              J = NR
              K = 1
              XG = GL(1)
              YG = GL(2)
              ZG = GL(3)
              CALL SPUTTH('ECHA',J,XG,YG,ZG,K,G)
           ELSE
              G(1) = ECHANG( (NFACE-1)*NPIF + L )
           END IF
C
           IF( G(1) .EQ. 0D0 ) GOTO 100
C
C          CALCUL DE TRANSPOSEE(P(GL)) * (P(GL))
C          -------------------------------------
C
           DELTA = DELTA * POIDSF(L) * G(1)
           K = 0
                DO 40 I=1,NBPOF
                     DO 30 J=1,I
                     K = K + 1
                     DRAIDF(K) = DRAIDF(K) + DELTA * POLYF(I,L)
     +                                             * POLYF(J,L)
   30                CONTINUE
   40           CONTINUE
  100      CONTINUE
C
      END
