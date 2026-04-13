      SUBROUTINE ES3Q1X(NBPOLY,NPI,POIDS,POL,DPOL,NOTELF,NOTELM,
     +                  VOLF,VO1F,NPIS,POIDSS,POLS,DPOLS,SUR,VOLM,
     +                  NDSDE,X,Y,Z,NOREF,NDSM,NOPTIO,TEMPER,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP ES3Q1X :  CALCUL DU SECOND MEMBRE ELEMENTAIRE DE L' HEXA3Q1D
C  ---------    OPTION THERMOELASTIQUE ET CONTRAINTES INITIALES
C               NON IMPLEMENTEES DS LE CAS DE PERTES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBPOLY   : NOMBRE DE POLYNOMES
C  NPI      : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION ( CUBE )
C  POIDS    : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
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
C  VOLF,VO1F,VOLM,SUR  : DONNEES VOLUMIQUES ET SURFACIQUES
C  NOTELM(F): OPTION DE TRAITEMENT DU VOLUME ( SURFACE )
C  NOPTIO   : OPTION DE TRAITEMENT
C  TEMPER   : TEMPERATURE AUX SOMMETS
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
C    LE NOTELF EST SYSTEMATIQUEMENT MIS A ZERO LORSQU'AUCUNE FORCE
C    N'EST IMPOSEE SUR L'ELEMENT ET IL EST DONC IMPOSSIBLE DE
C    CONNAITRE LA LONGUEUR DU TABLEAU DANS CE CAS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR   :    PL.GEORGE  INRIA 1983
C                        TECHSONIC 1994   TEL : 93 74 94 71
C ......................................................................
      PARAMETER(NOEUDS = 8)
      DOUBLE PRECISION POIDS(*),POIDSS(*),BE(NDSM,*),XX,YY,ZZ,
     +       VOLF(NDSM,3,*),VO1F(NDSM,*),VOLM(*),SUR(NDSM,3,*),
     +       POL(8,*),DPOL(3,8,*),T,DFINS,TEMPER(NDSM,*),DE,
     +       POLS(4,*),DPOLS(2,4,*),DELTA,DELTS,F1,F2,F3,DFM1,DP,
     +       ATSIG,ATCNTR,DFDE
      DIMENSION X(*),Y(*),Z(*),NOTELM(*),NOTELF(*),NOREF(*),NLOC(4,6),
     +          IBLT(6)
      INTEGER EXIMAG

      COMMON/THELA0/INDICV,INDICS,IN3,IN4,IJT(24),F1(9),F2(9),F3(9),
     +              DFM1(3,3,8),DP(3,8,8),DELTA(8),DELTS(4),T(8),
     +              DFINS(2,3,4),DE(54),DFDE(8,3),ATCNTR(8),
     +              NXX(154)
      COMMON/DOIMAG/EXIMAG,NXZ(1023)

      DATA IBLT/  0,  8, 16,  0,  8, 16/
      DATA NLOC/ 1, 4, 3, 2,   1, 5, 8, 4,
     +           1, 2, 6, 5,   5, 6, 7, 8,
     +           2, 3, 7, 6,   3, 4, 8, 7/
C     
      IMPRIM = IINFO('I')

      IF (INDICV .LE. 0) THEN
         CALL E13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
         INDICV = 1
      END IF
C
C   F1 , F2 , F3 , DFM1 , DELTA , IJT , DP PRETS A L' EMPLOI
C   --------------------------------------------------------
C   TERMES DE VOLUME
C   ----------------
      NNN = 24 * EXIMAG
      CALL AZEROD(1,NDSM,NNN,BE)

      NCOMP = 3
      IF ( IABS(NOTELF(1)) .EQ. 20 ) THEN 
         DO 3 L=1,NPI
            XX = F1(L)
            YY = F2(L)
            ZZ = F3(L)
            CALL SPEFOO(NDSDE,XX,YY,ZZ,NDSM,NCOMP,VOLF(1,1,L))
    3    CONTINUE
      END IF

      DO 9 J=1,8
         DO 5 L=1,NPI
    5       T(L) = POL(J,L) * POIDS(L) * DELTA(L)
         DO 8 N=1,NDSM
            DO 7 I=1,3
               I1 = IJT(8 * (I-1) + J)
               DO 6 L=1,NPI
                  BE(N,I1) = BE(N,I1) + T(L) * VOLF(N,I,L)
                  IF (EXIMAG.EQ.2) THEN
                     BE(N,I1+24) = BE(N,I1+24) + T(L) * VOLF(N,I,L+8)
                  END IF
    6          CONTINUE
    7       CONTINUE
    8    CONTINUE
    9 CONTINUE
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
                  CALL SPEFOF(NOREF(NF),XX,YY,ZZ,NDSM,NCOMP,
     1                   SUR(1,1,(NF-1)*NPIS+L))
C                 CALL SPEFOF(NOREF(NF),XX,YY,ZZ,NDSM,NCOMP,SUR(1,1,L))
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
     +        (DFINS(1,1,L)*DFINS(2,2,L)-DFINS(1,2,L)*DFINS(2,1,L))**2+
     +        (DFINS(1,2,L)*DFINS(2,3,L)-DFINS(1,3,L)*DFINS(2,2,L))**2+
     +        (DFINS(1,3,L)*DFINS(2,1,L)-DFINS(1,1,L)*DFINS(2,3,L))**2 )
   20       CONTINUE
            
            DO 100 IND3 = 1,EXIMAG
             DO 25 J=1,4
                DO 21 L=1,NPIS
                   T(L) = POLS(J,L) * DELTS(L) * POIDSS(L)
   21           CONTINUE

                DO 24 N=1,NDSM
                   DO 23 I=1,3
                      I1 = IJT(8 * (I-1) + NLOC(J,NF))
                      II1 = I1 + NOEUDS * 3 * (IND3-1)
                      DO 22 L=1,NPIS
                         BE(N,II1) = BE(N,II1) + T(L) * SUR(N,I,LL+L)
   22                 CONTINUE
   23              CONTINUE
   24           CONTINUE
   25        CONTINUE
             LL = LL + NPIS
  100       CONTINUE
         ELSE
            LL = LL + NPIS * EXIMAG
         END IF
   26 CONTINUE
C
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( EXIMAG.EQ.2) THEN
         WRITE(IMPRIM,2000)
         CALL ARRET(2000)
      END IF
C
C    TRAITEMENT THERMOELASTIQUE ET CONTRAINTES INITIALES
C    ---------------------------------------------------
      IF ( NOPTIO .NE. 4 ) THEN
         MOTEL = NOTELM(1)
         IF ( IABS(MOTEL) .GE. 20 ) THEN
            IF ( MOTEL .GE. 0 ) THEN
               MOTEL = MOTEL - 20
            ELSE
               MOTEL = MOTEL + 20
            END IF
         END IF
         CALL E53DEE(VOLM,MOTEL,DE)
      END IF
C
C    SAISIE PAR SP UTILISATEURS
C    --------------------------
      IF ( NOPTIO .GE. 3 ) THEN
         IF ( IABS(NOTELF(1)) .GE. 20 ) THEN
            XX = F1(9)
            YY = F2(9)
            ZZ = F3(9)
            NCOMP = 6
            CALL SPSIGM(NDSDE,XX,YY,ZZ,NDSM,NCOMP,VO1F(1,25))
         END IF
      END IF
      IF ( NOPTIO .NE. 4 ) THEN
         IF ( IABS(NOTELM(1)) .GE. 20 ) THEN
            XX = F1(9)
            YY = F2(9)
            ZZ = F3(9)
            NCOMP = 1
            LVAL = 1
            CALL SPDILA(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM(22))
         END IF
      END IF
C
C    TERMES DUS A LA TEMPERATURE
C    ---------------------------
      DO 63 KIN=1,NPI
         DO 62 N=1,NDSM
            IF ( NOPTIO .EQ. 4 ) GO TO 58
            IBLOC = 1
   43       CONTINUE
            DO 45 I=1,8
               DO 45 J=1,3
                  S = 0.D+00
                  DO 44 L=1,3
                     KK = 9 * ( IBLOC - 1 ) + 3 * ( J - 1 ) + L
                     S = S + DE(KK) * DP(L,I,KIN)
   44             CONTINUE
                  DFDE(I,J) = S
   45       CONTINUE
C
C    CALCUL DE ALPHA * T ( 1 1 1 0 0 0 ) * POL * TEMPER
C    --------------------------------------------------
            ATSIG = 0.D+00
            DO 46 I=1,8
               ATSIG = ATSIG + POL(I,KIN) * TEMPER(N,I)
   46       CONTINUE
            ATSIG = VOLM(22) * ATSIG
C
C    CONTRIBUTION AU SECOND MEMBRE DE LA THERMOELASTICITE
C    ----------------------------------------------------
C    1. GESTION DES BLOCS  2. RANGEMENT PAR D.L.
            IF ( IBLOC .GT. 3 ) GO TO 54
            DO 52 I=1,8
               S = 0.D+00
               DO 51 J=1,3
                  S = S + DFDE(I,J) * ATSIG
   51          CONTINUE
               I1 = IBLT(IBLOC) + I
               KK = IJT( I1 )
               BE(N,KK) = BE(N,KK) + S / 8.D+00
   52       CONTINUE
            IBLOC = IBLOC + 1
            IF ( IBLOC .LE. 3 ) GO TO  43
   54       CONTINUE
   56    CONTINUE
   57 CONTINUE
C
C    CONTRIBUTION AU SECOND MEMBRE DES CONTRAINTES INITIALES
C    -------------------------------------------------------
C    RANGEMENT PAR D.L.
   58 CONTINUE
      IF ( NOPTIO .LE. 2 ) GO TO 62
            DO 60 J=1,8
               ATCNTR(J) = DP(1,J,KIN)*VO1F(N,25) +
     +         DP(2,J,KIN)*VO1F(N,28) + DP(3,J,KIN)*VO1F(N,30)
               J8 = J+ 8
               ATCNTR(J8) = DP(2,J,KIN)*VO1F(N,26) +
     +         DP(1,J,KIN)*VO1F(N,28) + DP(3,J,KIN)*VO1F(N,29)
               J16 = J + 16
               ATCNTR(J16) = DP(3,J,KIN)*VO1F(N,27) +
     +         DP(2,J,KIN)*VO1F(N,29) + DP(1,J,KIN)*VO1F(N,30)
   60       CONTINUE
            DO 61 I=1,24
               KK = IJT(I)
               BE(N,KK) = BE(N,KK) - ATCNTR(I) / 8.D0
   61       CONTINUE
   62    CONTINUE
   63 CONTINUE
C2000 FORMAT(1X,'%% ERROR ES3Q1X :  LOSSES NOT YET IMPLEMENTED ')       #GB
 2000 FORMAT(1X,'%% ERREUR ES3Q1X : PERTES NON ENCORE IMPLEMENTEES')    #F
      END

