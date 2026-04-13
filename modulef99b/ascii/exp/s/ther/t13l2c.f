      SUBROUTINE T13L2C(NDIM,NBPOLY,NPI,BLC,POIDS,POLYP,DPOLYP,
     +                  DP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. T13L2C
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER DP   = DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION
C -----          DP   = (DF) ** -1   * (DP REFERENCE)
C                POIDEL PRODUIT DU POIDS PAR DELTA
C                       AUX POINTS D INTEGRATION NUMERIQUE
C                BL     COORDONNEES DES POINTS D INTEGRATION DE
C                       L ELEMENT COURANT
C       ELEMENTS TRIDIMENSIONNELS LAGRANGE DE DEGRE 2 ISOPARAMETRIQUES
C
C PARAMETRES D ENTREE :
C ---------------------
C NDIM   : DIMENSION DE L ESPACE DES COORDONNEES
C NBPOLY : NBRE DE POLYNOMES DE BASE
C NPI    : NBRE DE POINTS D INTEGRATION SUR L ELEMENT
C BLC    : COORDONNEES (NBPOLY,NDIM) DES POINTS DE L ELEMENT
C POIDS  : VALEUR DES NPI POIDS
C POLYP  : POLYP(I,J)=VALEUR DE PI(POINT J D INTEGRATION)
C DPOLYP : DPOLYP(I,J,L)=DERIVEE DPJ/DXI(POINT L)
C
C PARAMETRES RESULTATS DANS LE COMMON / THELA0 /
C ----------------------------------------------
C BL     : BL(I,J) I-EME COORDONNE DU J-EME POINT D INTEGRATION
C          DE L ELEMENT COURANT
C POIDEL : POUR CHAQUE POINT D INTEGRATION I (I=1,...,NPI)
C          POIDEL(I) = POIDS(I) * VALEUR ABSOLUE ( JACOBIEN(I) )
C
C PARAMETRE RESULTAT :
C --------------------
C DP     : VALEURS DES DERIVEES AUX NPI POINTS D INTEGRATION
C          DP(I,J,K) = DPJ/DXI (XK)   XK APPARTENANT A T COURANT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
C ......................................................................
      REAL             BLC(NBPOLY,NDIM)
      DOUBLE PRECISION DF,DF1,BL,POIDEL,DELTA,DABS,
     +                 POIDS(NPI),POLYP(NBPOLY,NPI),
     +                 DP(NDIM,NBPOLY,NPI),
     +                 DPOLYP(NDIM,NBPOLY,NPI)
      COMMON/ THELA0 / INDIC(10),BL(3,27),POIDEL(27),
     +                 DF(3,3),DF1(3,3),DELTA,I,J,K,L,NTHEL(756)
C
C
C     DP(BL) = (DF ** -1) * DP(BLC)
C     =============================
C
C           BOUCLE SUR LES NPI POINTS D INTEGRATION NUMERIQUE
C           -------------------------------------------------
C
            DO 100 L = 1,NPI
C
C           CALCUL DES NDIM COORDONNEES DU L-EME POINT D INTEGRATION
C           --------------------------------------------------------
C
            CALL FPOINT(3,NBPOLY,BLC,POLYP(1,L),BL(1,L))
C
C           CALCUL DE LA MATRICE JACOBIENNE DF
C           ----------------------------------
C
            CALL MATJAC(3,NBPOLY,BLC,DPOLYP(1,1,L),DF)
C
C           DF1 = DF ** -1 , DELTA = DETERMINANT( DF )
C           ------------------------------------------
C
            CALL DFM1R3( DF , DELTA , DF1 )
C
C           DP = DF1 * DP(POINT REFERENCE)
C           ------------------------------
C
            CALL AB0D(NDIM,NDIM,NBPOLY,DF1,DPOLYP(1,1,L),DP(1,1,L))
C
C           POIDEL = POIDS * JACOBIEN
C           -------------------------
C
            POIDEL(L) = POIDS(L) * DABS( DELTA )
  100       CONTINUE
C         SOM=0
C         DO 300 L=1,NPI
C         SOM=SOM+POIDEL(L)  OPTIMISATEUR
C  300    CONTINUE
C
      END
