      SUBROUTINE PS3Q1X(NBPOLY,NPI,POL,DPOL,NOTELF,
     +                  NPIS,POIDSS,POLS,DPOLS,SUR,
     +                  NDSDE,X,Y,Z,NOREF,NDSM,NOPTIO,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP PS3Q1X :  CALCUL DU SECOND MEMBRE ELEMENTAIRE DE L' HEXAPQ1D
C  ---------    
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBPOLY   : NOMBRE DE POLYNOMES
C  NPI      : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION ( CUBE )
C  NPIS     : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION ( CARRE )
C  POIDSS   : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C  POL      : VALEURS DES POLYNOMES DE BASE DE Q1 (R3)
C  DPOL     : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C  POLS     : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C  DPOLS    : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2)
C  NOREF    : NUMERO DE REFERENCE DE L ELEMENT TRAITE
C  NDSM     : NOMBRE DE SECONDS MEMBRES
C  NDSDE    : SOUS DOMAINE DE L' ELEMENT
C  X,Y,Z    : COORDONNEES DES NOEUDS DE L ELEMENT
C  SUR      : DONNEES SURFACIQUES
C  NOTELF   : OPTION DE TRAITEMENT DE LA SURFACE 
C  NOPTIO   : OPTION DE TRAITEMENT
C  OUT :
C  ---
C  BE        : SECOND MEMBRE ELEMENTAIRE
C
C  REMARQUE :
C  ----------
C    LA VARIABLE EXIMAG DECLAREE DS LE COMMON DOIMAG SERT A IDENTIFIER
C    LE TRAITEMENT VISCOELASTIQUE (2: PRESENCE DE PARTIE IMAGINAIRE,
C    1: SINON)
C    CETTE FACON DE FAIRE EST RENDUE NECESSAIRE POUR LES FORCES CAR
C    LE NOTEL EST SYSTEMATIQUEMENT MIS A ZERO LORSQU'AUCUNE FORCE
C    N'EST IMPOSEE SUR L'ELEMENT ET IL EST DONC IMPOSSIBLE DE
C    CONNAITRE LA LONGUEUR DU TABLEAU DANS CE CAS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR   :  TECHSONIC  1994    TEL : 93 74 94 71 
C ......................................................................
      PARAMETER(NOEUDS = 8)
      DOUBLE PRECISION POIDSS(*),BE(NDSM,*),XX,YY,ZZ,
     +       SUR(NDSM,3,*),
     +       POL(8,*),DPOL(3,8,*),T,DFINS,
     +       POLS(4,*),DPOLS(2,4,*),DELTA,DELTS,F1,F2,F3,DFM1,DP
      DIMENSION X(*),Y(*),Z(*),NOTELF(*),NOREF(*),NLOC(4,6)
      INTEGER IJT(24),EXIMAG
      COMMON/THELA0/INDICM,INDICS,IN3,IN4,F1(9),F2(9),F3(9),
     +              DFM1(3,3,8),DP(3,8,8),DELTA(8),DELTS(4),T(8),
     +              DFINS(2,3,4),
     +              NXX(350)
      COMMON/DOIMAG/EXIMAG,NXZ(1023)
      DATA IJT/   1,   5,   9,  13,  17,  21,  25,  29,
     +            2,   6,  10,  14,  18,  22,  26,  30,
     +            3,   7,  11,  15,  19,  23,  27,  31/
      DATA NLOC/ 1, 4, 3, 2,    1, 5, 8, 4,
     +           1, 2, 6, 5,    5, 6, 7, 8,
     +           2, 3, 7, 6,    3, 4, 8, 7/
C
      IF(INDICM.LE.0) THEN
         CALL P13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
         INDICM = 1
      END IF
C
C   F1 , F2 , F3 , DFM1 , DELTA , IJT , DP PRETS A L' EMPLOI
C   --------------------------------------------------------
      NNN = 32 * EXIMAG
      CALL AZEROD(1,NDSM,NNN,BE)
C
C    TERMES DE BORDS
C    ---------------
C NF = NUMERO DE LA FACE TRAITEE
      LL = 0
      DO 26 NF=1,6
         IF (NOREF(NF).GT.0) THEN
C
            IF ( IABS(NOTELF(1+NF)) .EQ. 20 ) THEN 
               DO 11 L=1,NPIS
                  XX = F1(L)
                  YY = F2(L)
                  ZZ = F3(L)
                  CALL SPEFOF(NOREF(NF),XX,YY,ZZ,NDSM,NCOMP,SUR(1,1,L))
   11          CONTINUE
            END IF

            CALL AZEROD(2,3,NPIS,DFINS)
C
            DO 16 I=1,2
               DO 16 L=1,NPIS
                  DO 16 K=1,4
                     M = NLOC(K,NF)
                     S = DPOLS(I,K,L)
                     DFINS(I,1,L) = DFINS(I,1,L) + S * X(M)
                     DFINS(I,2,L) = DFINS(I,2,L) + S * Y(M)
                     DFINS(I,3,L) = DFINS(I,3,L) + S * Z(M)
   16       CONTINUE
C
            DO 20 L=1,NPIS
               DELTS(L) = DSQRT(
     +         (DFINS(1,1,L)*DFINS(2,2,L)-DFINS(1,2,L)*DFINS(2,1,L))**2
     +       + (DFINS(1,2,L)*DFINS(2,3,L)-DFINS(1,3,L)*DFINS(2,2,L))**2
     +      + (DFINS(1,3,L)*DFINS(2,1,L)-DFINS(1,1,L)*DFINS(2,3,L))**2 )
   20       CONTINUE

            DO 100 IND3 = 1,EXIMAG  
             DO 25 J=1,4
               DO 21 L=1,NPIS
                  T(L) = POLS(J,L) * DELTS(L) * POIDSS(L)
   21          CONTINUE

               DO 24 N=1,NDSM
                     DO 23 I=1,3
                       I1 = IJT(8 * (I-1) + NLOC(J,NF))
                       II1 = I1 + NOEUDS * 4 * (IND3-1)
                        DO 22 L=1,NPIS
                          BE(N,II1) = BE(N,II1) + T(L) * SUR(N,I,LL+L)
   22                   CONTINUE
   23                CONTINUE
   24          CONTINUE
   25        CONTINUE
             LL = LL + NPIS
  100       CONTINUE
         ELSE
            LL = LL + NPIS * EXIMAG
         END IF
   26 CONTINUE
      RETURN
      END
