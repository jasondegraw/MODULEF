      SUBROUTINE ES3P1D(NOCAL,NOTEL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,Z,VOLF,VOLC,LVOL,SURF,LSUR,VOLM,LVOLM,
     +                  NOREF,NDSM,NOPTIO,TEMPER,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ES3P1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE ELASTIQUE
C  ---      TETRAEDRE P1 DROIT  . PRISE EN COMPTE :
C                                        DU CAS STANDARD
C                                        DE LA THERMOELASTICITE
C                                        DES CONTRAINTES INITIALES
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : -2      ANISOTROPE 
C                                -102    ANISOTROPE AVEC PERTES
C                                -1      ORTHOTROPE 
C                                -101    ORTHOTROPE AVEC PERTES
C                                1       ISOTROPE 
C                                101     ISOTROPE AVEC PERTES
C   X,Y,Z   : COORDONNEES DES POINTS DE L ELEMENT (SIMPLE PRECISION)
C   VOLF    : FORCES VOLUMIQUES
C   VOLC    : CONTRAINTES ELEMENTAIRES + INITIALES (FIN DE TABLEAU)
C   LVOL    : LONGUEUR DES TABLEAUX VOLF ET VOLC
C   SURF    : FORCES SURFACIQUES
C   LSUR    : LONGUEUR DU TABLEAU SURF
C   VOLM    : DONNEES PHYSIQUES VOLUMIQUES (MILI,EIJ ET ALPHA)
C   LVOLM   : LONGUEUR DE CE TABLEAU
C   NOREF   : TABLEAU DES NUMEROS DES FRONTIERES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C   NOPTIO  : INDICATEUR DE TRAITEMENT : 0 CAS STANDARD
C                                   2 STANDARD + THERMOELASTICITE
C                                   3 STAND. + THERMO. + CNTR INI
C                                   4 STAND. + CONTRAINTES INITIALES
C   TEMPER  : TEMPERATURES ELEMENTAIRES ( CAS THERMOELASTIQUE)
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   BE      : TABLEAU DES SECONDS MEMBRES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C  PROGRAMMEUR  : Y.-H. DE ROECK IFREMER BREST NOVEMBRE 1992
C  PROGRAMMEUR  : TECHSONIC    1994      TEL : 93 74 94 71
C ...................................................................
      DOUBLE PRECISION DVOL
      PARAMETER (NOEUDS=4, DVOL = 24.D0)
      INTEGER EXIMAG,NBNF(4),NUNF(3,4)
      DOUBLE PRECISION VOLF,VOLC,SURF,VOLM,TEMPER,BE,
     +                 V,S,ATSIG,ATCNTR,
     +                 DELTA,DESUR,DE,DFINV,DFIDP,DFDE,DP
      DIMENSION VOLF(NDSM,3,*),VOLC(NDSM,*),SURF(NDSM,3,*),VOLM(*),
     +          TEMPER(NDSM),BE(NDSM,NOEUDS*3*2),
     +          DESUR(12),
     +          DE(54,2),DFINV(3,3),DFIDP(3,NOEUDS),DFDE(NOEUDS,3,2),
     +          ATCNTR(3*NOEUDS),
     +          DP(3,NOEUDS)
      DIMENSION X(*),Y(*),Z(*)
      DIMENSION NOTEL(*),NOTELM(*),NOREF(*),
     +          IJT(3*NOEUDS),IBLT(6)
      COMMON/THELA0/INDICV,IN2,INDICR,INDICP,DELTA,DE,DFINV,
     +          DFIDP,DFDE,DESUR,
     +          NXZ(688)
      DATA DP/-1.D0 ,-1.D0 ,-1.D0 , 1.D0,3*0.D0,1.D0,3*0.D0,1.D0/
      DATA IJT / 1, 4, 7, 10,  2, 5, 8, 11,  3, 6, 9, 12/
      DATA IBLT / 0, 4, 8, 0, 4, 8/

C NBNF : NOMBRE DE NOEUDS PAR FACE
      DATA NBNF/3,3,3,3/

C NUNF : NUMEROS DES NOEUDS DE LA FACE
      DATA NUNF/1,3,2,
     +          1,4,3,
     +          1,2,4,
     +          2,3,4/
 
      SAVE EXIMAG
C
      IMPRIM = IINFO('I')
C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)

      NSTOC   =-1
      NCONTR  = 0
      IF (NOPTIO.GE.3) NCONTR = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
         NINDI   = 2
         EXIMAG  = INT( IABS(NOTEL(1)) /100) +1
         NMMAST  = 12 * NBREMO * NDSM * EXIMAG
         LVOL    = 12 * NBREMO * NDSM * EXIMAG
         LSUR    =  9 * NBREMO * NDSM * EXIMAG
         LVOLM   = 21 * NBREMO * EXIMAG
         IF ( NOPTIO.EQ.2 .OR. NOPTIO.EQ.3) 
     +                LVOLM = LVOLM + NBREMO*EXIMAG 
         RETURN
    2 CONTINUE

      NMMAST  = 12 * NBREMO * NDSM * EXIMAG
      NNO     = NOEUDS * EXIMAG 
C
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
C
      INDICV =1
    4 CONTINUE

      CALL AZEROD(NDSM,NNO,3,BE)
C
C  CONTRIBUTION DES FORCES VOLUMIQUES AUX SECONDS MEMBRES
C
      V  = DELTA / DVOL
      DO 5 ISM=1,NDSM
         DO 5 J=1,NOEUDS
            DO 5 I=1,3
               IJ = 3*(J-1) + I 
               BE(ISM,IJ) = VOLF(ISM,I,J) * V
               IF (EXIMAG.EQ.2) THEN
                  BE(ISM,IJ+12) = VOLF(ISM,I,J+NOEUDS) * V
               END IF
    5 CONTINUE
C
C  CONTRIBUTION DES FORCES SURFACIQUES AUX SECONDS MEMBRES
C
      NBFACE = 4
      NC     = 0
C NDDL = NOMBRE DE DDL PAR NOEUDS
      NDDL   = 3

C NMAXFA = NOMBRE MAXIMAL DE NOEUDS PAR FACE
      NMAXFA = 3
C
      DO 100 IFACE = 1,NBFACE
         IF (IFACE.EQ.1) THEN
            NCPT = 1
         ELSE
            NCPT = NCPT + NBNF(IFACE-1)
         END IF
         IF (NOREF(IFACE).GT.0) THEN
C
C NFACE = NB DE NOEUDS DE LA FACE
C INDi  = NUMERO DU ieme NOEUD DE LA FACE
            NFACE = NBNF(IFACE)
            IND1  = NUNF(1,IFACE)
            IND2  = NUNF(2,IFACE)
            IND3  = NUNF(3,IFACE)
            IND4  = 0
C
            CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(NCPT))
C
            DO 300 N = 1,NDSM
               DO 200 K = 1,EXIMAG
                  DO 150 III = 1,3
                     DO 110 II = 1,NBNF(IFACE)
                       NINC = (NUNF(II,IFACE)-1) * NDDL + III + 
     +                         NOEUDS * NDDL * (K-1)
                       BE(N,NINC) = BE(N,NINC) +
     +                       DESUR(NCPT+II-1)*SURF(N,III,NC+II)/.6D+01
 110                 CONTINUE
 150              CONTINUE
                  NC = NC + NMAXFA 
 200           CONTINUE
 300        CONTINUE
         ELSE
            NC = NC + NMAXFA * EXIMAG
         END IF
 100  CONTINUE


C
C ATTENTION  LES PERTES N'ONT PAS ETE IMPLEMENTEES DANS CE QUI SUIT
C
C  TRAITEMENT THERMOELASTIQUE
C
      IF (NOPTIO.EQ.0) RETURN
      IF ( EXIMAG.EQ.2) THEN
         WRITE(IMPRIM,2000)
         CALL ARRET(2000)
      END IF
      IF (NOPTIO.EQ.4) GO TO 27
C
C  MATRICE T D * E
C
      NOTE = NOTELM(1) + 3
      CALL E53DEE(VOLM,NOTELM,DE(1,1))
C
C  CALCUL DE L INVERSE DE DF
C
   27 CONTINUE
C      IF (INDICP) 28,28,31
   28 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV)
C
C  CALCUL DE DFINV*DP
C
      DO 30 I=1,3
         DO 30 J=1,NOEUDS
            S = 0.D0
            DO 29 L=1,3
               S = S + DFINV(I,L) * DP(L,J)
   29       CONTINUE
            DFIDP(I,J) = S
   30 CONTINUE
      INDICP = 1
   31 CONTINUE
C
      IF (NOPTIO.EQ.4) GO TO 58
C
C  THERMOELASTICITE SEULEMENT
C  CALCUL DE T DF-1* DP * TD * E
C
C LES BLOCS 4 5 ET 6 NE CONTRIBUENT PAS
C
      IF (NOTE .GE. 2)  CALL AZEROD(NOEUDS,3,1,DFDE(1,1,1))
C      INUTILE SI AU DEPART LE COMMON THELA0 EST INITIALISE A 0
      DO 57 ISM=1,NDSM
         IBLOC = 0
         IF (NOTE .LT. 2) GO TO 43
C
C  CAS ISOTROPE ET ORTHOTROPE
C
C  BLOC NUMERO 1 (1.1)
C
         DO 32 I=1,NOEUDS
            DO 32 J=1,3
               J1 = (J-1)*3 + 1
               DFDE(I,J,1) = DE(J1,1) * DFIDP(1,I)
   32    CONTINUE
         IBLOC = 1
         GO TO  46
C
C  BLOC NUMERO 2 (2.1)
C
   33    CONTINUE
         DO 34 I=1,NOEUDS
            DO 34 J=1,3
               J2 = 8 + J*3 
               DFDE(I,J,1) = DE(J2,1) * DFIDP(2,I)
   34    CONTINUE
         IBLOC = 2
         GO TO 46
C
C  BLOC NUMERO 3 ( 3.1)
C
   35    CONTINUE
         DO 36 I=1,NOEUDS
            DO 36 J=1,3
               J3 = 18 + J*3
               DFDE(I,J,1) = DE(J3,1) * DFIDP(3,I)
   36    CONTINUE
         IBLOC = 3
         GO TO 46
C
C  CAS ANISOTROPE GENERAL
C
   43    CONTINUE
         IBLOC = IBLOC + 1
         DO 45 I=1,NOEUDS
            DO 45 J=1,3
               S = 0.D0
               DO 44 L=1,3
                  KK = 9*(IBLOC-1) + 3*(J-1) + L
                  S = S + DE(KK,1) * DFIDP(L,I)
   44          CONTINUE
               DFDE(I,J,1) = S
   45    CONTINUE
C
C  CALCUL DE ALPHA * T ( 1 1 1 0 0 0)* TEMPER
C
   46    CONTINUE
         ATSIG = VOLM(22) * TEMPER(ISM)
C
C   CONTRIBUTION  AU SECOND MEMBRE DE LA THERMOELASTICITE
C     1.  GESTION DES BLOCS
C     2.  RANGEMENT PAR D.L.
         IF (IBLOC.GT.3) GO TO 54
         DO 52 I=1,NOEUDS
            S = 0.D0
            DO 51 J=1,3
               S = S + DFDE(I,J,1) * ATSIG
   51       CONTINUE
            I1 = IBLT(IBLOC) + I
            KK = IJT(I1)
            BE(ISM,KK) = BE(ISM,KK) + S/6.0D0
   52    CONTINUE
         IF (NOTE .LT. 2) GO TO 53
         GO TO (33,35,54),IBLOC
   53    CONTINUE
         IF ( (NOTE.LT.2) .AND. (IBLOC.LT.3)) GO TO 43
   54    CONTINUE
   57 CONTINUE
C
C CONTRIBUTION AU SECOND MEMBRE DES CONTRAINTES INITIALES
C   1. RANGEMENT PAR D.L.
   58 CONTINUE
      IF (NCONTR.EQ.0) RETURN
C      ISDEB = 3 * NOEUDS
      ISDEB = 0
      IS11 = ISDEB + 1
      IS22 = ISDEB + 2
      IS33 = ISDEB + 3
      IS12 = ISDEB + 4
      IS23 = ISDEB + 5
      IS31 = ISDEB + 6
      DO 63 ISM=1,NDSM
         DO 60 J=1,NOEUDS
            ATCNTR(J  ) = DFIDP(1,J)*VOLC(ISM,IS11) +
     +         DFIDP(2,J)*VOLC(ISM,IS12) + DFIDP(3,J)*VOLC(ISM,IS31)
            J6 = J + NOEUDS
            ATCNTR(J6 ) = DFIDP(2,J)*VOLC(ISM,IS22) +
     +         DFIDP(1,J)*VOLC(ISM,IS12) + DFIDP(3,J)*VOLC(ISM,IS23)
            J12 = J + 2 * NOEUDS
            ATCNTR(J12) = DFIDP(3,J)*VOLC(ISM,IS33) +
     +         DFIDP(2,J)*VOLC(ISM,IS23) + DFIDP(1,J)*VOLC(ISM,IS31)
   60    CONTINUE
         DO 61 I=1,3*NOEUDS
            KK = IJT(I)
            BE(ISM,KK) = BE(ISM,KK) - ATCNTR(I) * NOEUDS / DVOL
   61    CONTINUE
   63 CONTINUE
C
C2000 FORMAT(1X,'%% ERROR ES3P1D :  LOSSES NOT YET IMPLEMENTED ')       #GB
 2000 FORMAT(1X,'%% ERREUR ES3P1D : PERTES NON ENCORE IMPLEMENTEES')    #F
      END
