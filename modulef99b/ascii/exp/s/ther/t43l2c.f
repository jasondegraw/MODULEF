      SUBROUTINE T43L2C(NBPOIN,NBPOF,NOPOF,POLYF,DPOLYF,X,
     +                NPIF,POIDSF,NDSM,NFACE,NR,NOTELM,FLUX,SOUR,DSECM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CONTRIBUTION D UNE FACE AUX SECONDS MEMBRES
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
C NDSM   : NOMBRE DE SECONDS MEMBRES
C NR     : NO  DE LA FACE
C NOTELM  : TYPE D ENTREE DES FLUX
C FLUX   : FLUX(NDSM,NNR) LES NDSM FLUX POUR CHAQUE FACE
C SOUR   : TABLEAU AUXILIAIRE DE NDSM REELS DOUBLE PRECISION
C
C PARAMETRE D ENTREE ET RESULTAT :
C --------------------------------
C DSECM  : SECONDS MEMBRES ELEMENTAIRES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
      REAL             X(NBPOIN,*)
      INTEGER          NOPOF(*)
      DOUBLE PRECISION POLYF(NBPOF,NPIF),DPOLYF(2,NBPOF,NPIF),GL,DGL,
     +                 POIDSF(NPIF),DELTA,D
      DIMENSION DSECM(NDSM,*),SOUR(NDSM),FLUX(NDSM,*)
      COMMON / THELA0 /NTHE(800),GL(3),DGL(6),DELTA,D,I,J,K,L,N,
     +                 NTHEL(197)
C
C     BOUCLE SUR LES NPIF POINTS D INTEGRATION DE LA FACE
C     ---------------------------------------------------
C
           DO 100 L=1,NPIF
C
C          RECHERCHE DES COORDONNEES DU POINT ET DU JACOBIEN DE G
C
           CALL T23L2C(NBPOIN,NBPOF,NOPOF,POLYF(1,L),DPOLYF(1,1,L),X,
     +                 GL,DGL,DELTA)
C
C          RECHERCHE DES NDSM FLUX EN CE POINT DE LA FACE
C          ----------------------------------------------
C
           IF ( NOTELM. GE. 20 ) THEN
              J = NR
              K = NDSM
              XG = GL(1)
              YG = GL(2)
              ZG = GL(3)
              CALL SPUTTH('FLUX',J,XG,YG,ZG,K,SOUR)
              GOTO 20
           END IF
C
   10           DO 15 N = 1,NDSM
                SOUR(N) = FLUX(N,(NFACE-1)*NPIF+L)
   15           CONTINUE
C
C          CALCUL DE TRANSPOSEE(P(GL)) * SOUR
C          ----------------------------------
C
   20           DO 40 N=1,NDSM
                D = DELTA * POIDSF(L) * SOUR(N)
                     DO 30 J=1,NBPOF
                     K = NOPOF(J)
                     DSECM(N,K) = DSECM(N,K) + D * POLYF(J,L)
   30                CONTINUE
   40           CONTINUE
  100      CONTINUE
C
      END
