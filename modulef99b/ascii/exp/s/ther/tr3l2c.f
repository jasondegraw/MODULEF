      SUBROUTINE TR3L2C(NO,NDSDE,NBPOLY,NPI,X,VOLUM,NBFACE,NOREFF,
     +                  NOTELM,ECHANG,DP,NBPOLT,NPIT,POIDST,
     +                  POLYT,DPOLYT,NBPOLQ,NPIQ,POIDSQ,POLYQ,DPOLYQ,
     +                  DRAIDE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE CONDUCTIVITE D UN ELEMENT
C ---  TRIDIMENSIONNEL LAGRANGE DEGRE 2 ISOPARAMETRIQUE
C PARAMETRES D'ENTREE : VOIR TR2P1D
C -------------------
C NO     : NUMERO DU TYPE DE L ELEMENT
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C NBFACE : NOMBRE DES FACES DE L ELEMENT
C NOREFF : NO REFERENCE DE CHACUNE DES FACES DE L ELEMENT
C          LE VOLUME
C          ---------
C DP     : DP(I,J,L) I-EME DERIVEE DE LA J-EME FONCTION DE BASE
C                    AU L-EME POINT D INTEGRATION DE L ELEMENT COURANT
C          LES FACES TRIANGULAIRES
C          -----------------------
C NBPOLT : NOMBRE DE POLYNOMES D INTERPOLATION SUR UNE FACE TRIANGULAIRE
C NPIT   : NOMBRE DE POINTS D INTEGRATION SUR UNE FACE TRIANGULAIRE
C POIDST : POIDS  D  INTEGRATION NUMERIQUE AUX POINTS
C POLYT  : POLYT(I,J)=VALEUR DU I-EME POLYNOME AU J-EME POINT D INTEGRAT
C DPOLYT : DPOLYT(I,J)=VALEUR DE LA DERIVEE DU I-EME POLYNOME DE BASE
C                      AU J-EME POINT D INTEGRATION SUR LE TRIANGLE
C                      UNITE
C          LES FACES QUADRANGULAIRES
C          -------------------------
C NBPOLQ : NOMBRE DE POLYNOMES D INTERPOLATION SUR UNE FACE QUADRANGULAI
C NPIQ   : NOMBRE DE POINTS D INTEGRATION SUR UNE FACE QUADRANGULAIRE
C POIDSQ : POIDS  D  INTEGRATION NUMERIQUE AUX POINTS
C POLYQ  : POLYQ(I,J)=VALEUR DU I-EME POLYNOME AU J-EME POINT D INTEGRAT
C DPOLYQ : DPOLYQ(I,J)=VALEUR DE LA DERIVEE DU I-EME POLYNOME DE BASE
C                      AU J-EME POINT D INTEGRATION SUR LE CARRE
C PARAMETRE RESULTAT :
C --------------------
C DRAIDE : MATRICE DE RAIDEUR STOCKEE   1 2 4 .
C                                         3 5 .
C                                           6 .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. PERRONNET LAN189 PARIS ET INRIA   JANVIER 1981
C ......................................................................
      REAL X(NBPOLY,*)
      INTEGER   NOTELM(*),NOREFF(NBFACE)
      DIMENSION VOLUM(*),ECHANG(*)
      DOUBLE PRECISION POIDST(NPIT),POLYT(NBPOLT,NPIT),
     +                 DPOLYT(2,NBPOLT,NPIT),
     +                 POIDSQ(NPIQ),POLYQ(NBPOLQ,NPIQ),
     +                 DPOLYQ(2,NBPOLQ,NPIQ),
     +                 DP(3,NBPOLY,NPI),DRAID(27*14),
     +                 C1,AUXI,AUXF,BL,POIDEL
      DIMENSION DRAIDE(*)
      COMMON /THELA0/  INDIC(10),BL(3,27),POIDEL(27),
     +                 C(6),C1(6),AUXI(20,3),AUXF(36),XX,YY,ZZ,I,J,K,L,
     +                 NR,KK,NI,NJ,NOE,
     +                 NBNOFK,N,NONOFK(8),NTHE(566)
      COMMON /UNITES/  LECTEU,IMPRIM,INTERA,NUNITE(29)
C
C BL     : COORDONNEES DES POINTS D INTEGRATION BL(1,.)=X,BL(2,.)=Y
C DP     : DP(I,J,K) DPJ/DXI (XK) I=1,2 J=1,NBPOLY K=1,NPI
C POIDEL : POIDS * DELTA AUX POINTS D INTEGRATION
C
C     MISE A ZERO DE LA MATRICE DE CONDUCTIVITE
C     -----------------------------------------
C
      L1 = NBPOLY * (NBPOLY + 1) / 2
      CALL AZEROR(L1,1,1,DRAIDE)
      CALL AZEROD(L1,1,1,DRAID)
C
C CALCUL DE LA MATRICE DE CONDUCTIVITE
C
       IF(NOTELM(1)) 9,9,10
C
C CAS ANISOTROPE
    9  CONTINUE
       DO 5 I=1,6
       C(I)=VOLUM(I)
    5  CONTINUE
       GO TO 12
C
C CAS ISOTROPE
   10  CONTINUE
       C(1)=VOLUM(1)
       C(3)=C(1)
       C(2)=0.D00
       C(4)=0.D00
       C(5)=0.D00
       C(6)=C(1)
   12  CONTINUE
C     CONTRIBUTION DU VOLUME
C     ======================
           DO 40 L=1,NPI
          IF(IABS(NOTELM(1)).LT.20) GO TO 32
C
C          CONDUCTIVITE ISOTROPE OU ANISOTROPE PAR CALL SPCOND
C
           K  = NDSDE
           XX = BL(1,L)
           YY = BL(2,L)
           ZZ = BL(3,L)
            IF(NOTELM(1).LT.0) THEN
           I=6
           CALL SPUTTH('COND',K,XX,YY,ZZ,I,C)
           ELSE
           I=1
           CALL SPUTTH('COND',K,XX,YY,ZZ,I,C)
             C(3)=C(1)
             C(2)=0.D00
             C(4)=0.D00
             C(5)=0.D00
             C(6)=C(1)
           END IF
C
C          C1 = CONDUCTIVITE * POIDS * DELTA
C
   32           DO 35 I=1,6
                C1(I) = C(I) * POIDEL(L)
   35           CONTINUE
C
C          DRAIDE = DRAIDE + T(DP) * C1 * (DP)
C
           CALL TABA9D(NBPOLY,3,DP(1,1,L),C1,DRAID,AUXI)
   40     CONTINUE
C
              DO 45 I =1,L1
   45         DRAIDE(I)=DRAID(I)
C     CONTRIBUTION DES FACES
C     ======================
  100      DO 200 K=1,NBFACE
           NR = NOREFF(K)
           IF( NR .LE. 0 ) GOTO 200
C
C          RECHERCHE DU NO DES POINTS=NOEUDS DE LA K-EME FACE
C          --------------------------------------------------
C
           CALL ELNOFA(NO,K,NBNOFK,NONOFK)
C
C          NBNOFK NOMBRE DE NOEUDS DE LA FACE K
C          NONOFK NO DES NBNOFK NOEUDS DE LA FACE
C
C          CONTRIBUTION A LA MATRICE DE CONDUCTIVITE DE LA FACE
C          MATRICE AUXF(NBNOFK,NBNOFK) STOCKEE SYMETRIQUEMENT
C          ------------------------------------------------
C
           IF(NBNOFK .EQ. 4  .OR.  NBNOFK .EQ. 8) GOTO 120
C
C          LA FACE EST TRIANGULAIRE
C
           CALL T33L2C(NBPOLY,NBNOFK,NONOFK,POLYT,DPOLYT,X,NPIT,
     +                 POIDST,K,NR,NOTELM(1+K),ECHANG,AUXF)
           GOTO 130
C
C          LA FACE EST QUADRANGULAIRE
C
  120      CALL T33L2C(NBPOLY,NBNOFK,NONOFK,POLYQ,DPOLYQ,X,NPIQ,
     +                 POIDSQ,K,NR,NOTELM(1+K),ECHANG,AUXF)
C
C          SOMMATION AVEC LA MATRICE ELEMENTAIRE
C          -------------------------------------
C
  130      KK = 0
                DO 190 I=1,NBNOFK
                NOE = NONOFK(I)
                     DO 180 J=1,I
C
C                    LE STOCKAGE SYMETRIQUE IMPOSE NO LIGNE>= NO COLONNE
C
                     NI = NOE
                     NJ = NONOFK(J)
                     IF(NI .GE. NJ) GOTO 170
                     NI = NJ
                     NJ = NOE
C
  170                KK = KK + 1
                     NJ = NI * (NI - 1) / 2 + NJ
                     DRAIDE(NJ) = DRAIDE(NJ) + AUXF(KK)
  180                CONTINUE
  190           CONTINUE
  200      CONTINUE
      END
