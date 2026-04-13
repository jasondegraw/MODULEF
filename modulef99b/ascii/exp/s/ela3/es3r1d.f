      SUBROUTINE ES3R1D(NOCAL,NOTEL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                 X,Y,Z,VOLF,VO1F,LVOLF,SURF,LSURF,VOLM,LVOLM,
     +                 NOREF,NDSM,NOPTIO,TEMPER,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ES3R1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE ELASTIQUE
C  ---      PENTAEDRE R1 DROIT  . PRISE EN COMPTE :
C                                        DU CAS STANDARD
C                                        DE LA THERMOELASTICITE
C                                        DES CONTRAINTES INITIALES
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL(M)   : CODE D ISOTROPIE :  -2   ANISOTROPE
C                                  -102   ANISOTROPE AVEC PERTES
C                                    -1   ORTHOTROPE
C                                  -101   ORTHOTROPE AVEC PERTES  
C                                     1   ISOTROPE
C                                   101   ISOTROPE AVEC PERTES
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOLF    : DONNEES PHYSIQUES VOLUMIQUES (2ND MEMBRE CLASSIQUE)
C   VO1F    : DONNEES PHYSIQUES VOLUMIQUES (CONTRAINTE INITIALE)
C   LVOLF   : LONGUEUR DE CES TABLEAUX
C   VOLM    : DONNEES PHYSIQUES VOLUMIQUES (MILI,EIJ ET ALPHA)
C   LVOLM   : LONGUEUR DE CE TABLEAU
C   SURF    : DONNEES PHYSIQUES SURFACIQUES (FORCE,2ND MEMBRE STANDARD)
C   LSURF   : LONGUEUR DE CE TABLEAU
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
C   BE      : TABLEAU DES SECONDS MEMBRES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOVEMBRE 1982
C                 TECHSONIC   1994    TEL : 93 74 94 71
C ...................................................................
      DOUBLE PRECISION BE,VO1F,VOLM,SURF,DESUR,DELTA,DE,DP,DFIDP
     +                 ,TEMPER,DFDE,VOLF,ATSIG,DFINV,ATCNTR
      INTEGER EXIMAG,NBNF(5),NUNF(4,5)
      DIMENSION BE(NDSM,*),X(*),Y(*),Z(*),NOREF(*),NOTEL(*),NOTELM(*)
      DIMENSION TEMPER(NDSM,*),IBLT(6),IJT(18),DP(3,6,6)
      DIMENSION SURF(NDSM,3,*),VOLF(NDSM,3,*),VO1F(NDSM,*),VOLM(*)
      COMMON/THELA0/INDICV,INDICP,IN3,NCONTR,DELTA(6),DE(54,2),
     +             DFINV(3,3,6),DFIDP(3,6,6),DESUR(18),DFDE(6,3,2),
     +             ATSIG,ATCNTR(18),NXZ(322)
      DATA DP/ -1.D0, -1.D0, -1.D0, 1.D0, 3*0.D0, 1.D0, 3*0.D0, 1.D0,
     +         6*0.D0, -1.D0, -1.D0, 0.D0, 1.D0, 0.D0, -1.D0, 0.D0,
     +         1.D0, 6*0.D0, 1.D0, 3*0.D0, -1.D0, -1.D0, 0.D0, 1.D0,
     +         3*0.D0, 1.D0, -1.D0,8*0.D0, 1.D0, 2*0.D0, -1.D0,6*0.D0
     +        , -1.D0, -1.D0, 1.D0, 1.D0, 3*0.D0, 1.D0,6*0.D0, -1.D0,
     +        3*0.D0,-1.D0,-1.D0, 0.D0, 1.D0, 0.D0, 1.D0, 0.D0, 1.D0
     +         ,9*0.D0, -1.D0, -1.D0, -1.D0, 0.D0, 1.D0,3*0.D0, 1.D0,
     +         1.D0/
      DATA IJT/ 1, 4, 7, 10, 13, 16,  2, 5, 8, 11, 14, 17,
     +          3, 6, 9, 12, 15, 18/
      DATA IBLT/ 0,6,12, 0,6,12/

C NBNF : NOMBRE DE NOEUDS PAR FACE
      DATA NBNF/3,4,4,3,4/

C NUNF : NUMEROS DES NOEUDS DE LA FACE
      DATA NUNF/1,3,2,0,
     +          1,4,6,3,
     +          1,2,5,4,
     +          4,5,6,0,
     +          2,3,6,5/

      SAVE EXIMAG
C
      IMPRIM   = IINFO('I')
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC   =-1
      NCONTR  = 0
      IF (NOPTIO.GE.3) NCONTR = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NINDI   = 2
      EXIMAG  = INT (IABS(NOTEL(1))/100 ) +1
      NMMAST  = 18 * NBREMO * NDSM * EXIMAG
      LVOLF   = NDSM * NBREMO * ( 18 + 6*NCONTR) * EXIMAG
      LVOLM   = 21 * NBREMO * EXIMAG
      IF ( NOPTIO .EQ. 2 .OR. NOPTIO .EQ. 3) LVOLM = 22*NBREMO*EXIMAG
      LSURF   = 12*NBREMO*NDSM*EXIMAG
      RETURN
    2 CONTINUE

      NMMAST  = 18 * NBREMO * NDSM * EXIMAG
      NNO     = 6 * EXIMAG
C
C  CALCUL DU DETERMINANT AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
C
      IND5 =5
      IND6 =2
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
C
      IND5 =6
      IND6 =3
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
C
      INDICV =1
    4 CONTINUE
      
      CALL AZEROD(NDSM,NNO,3,BE)
C
C  CONTRIBUTION VOLUMIQUE
C  A VERIFIER POUR PERTES
      DO 5 N=1,NDSM
         DO 5 J=1,6
            DO 5 I=1,3
               IJ  = 3 * (J-1) + I
               BE(N,IJ) = VOLF(N,I,J) * DELTA(J) / .12D+02
               IF (EXIMAG.EQ.2) THEN
                  BE(N,IJ+18) = VOLF(N,I,J+6) * DELTA(J) / .12D+02
               END IF 
    5 CONTINUE
C
C  CONTRIBUTION DES FACES
C
C-- BOUCLE SUR LES 5 FACES
      NBFACE = 5
      NC     = 0
C NDDL = NOMBRE DE DDL PAR NOEUD
      NDDL   = 3
C NOEUDS = NOMBRE DE NOEUDS
      NOEUDS = 6
C NMAXFA = NOMBRE MAXIMUM DE NOEUDS PAR FACE
      NMAXFA = 4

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
            IND4  = NUNF(4,IFACE)
C
            CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(NCPT))
C
            IF (NFACE.EQ.3) THEN
               POIDS = 1.D0/6.D0
            ELSE
               POIDS = 1.D0/4.D0
            END IF
C
            DO 300 N = 1,NDSM
               DO 200 K = 1,EXIMAG
                  DO 150 III = 1,3
                     DO 110 II = 1,NBNF(IFACE)
                       NINC = (NUNF(II,IFACE)-1) * NDDL + III + 
     +                        NOEUDS * NDDL * (K-1)
                       BE(N,NINC) = BE(N,NINC) +
     +                       DESUR(NCPT+II-1)*SURF(N,III,NC+II)*POIDS
 110                 CONTINUE
 150              CONTINUE
                  NC = NC + NMAXFA 
 200           CONTINUE
 300        CONTINUE
         ELSE
            NC = NC + NMAXFA *  EXIMAG
         END IF
 100  CONTINUE

C ATTENTION PAR LA SUITE LES PERTES N'ONT PAS ETE INTRODUITES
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
C  CALCUL DE L INVERSE DE DF AUX 6 POINTS
C
   27 CONTINUE
      IF (INDICP) 28,28,31
   28 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,1))
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,2))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,3))
C
      IND1 =5
      IND2 =4
      IND3 =6
      IND4 =4
      IND5 =4
      IND6 =1
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,4))
C
      IND5 =5
      IND6 =2
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,5))
C
      IND5 =6
      IND6 =3
      CALL E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV(1,1,6))
C
C  CALCUL DE DFINV*DP AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      DO 30 K=1,6
         DO 30 I=1,3
            DO 30 J=1,6
               S = 0.D0
               DO 29 L=1,3
                  S = S + DFINV(I,L,K) * DP(L,J,K)
   29          CONTINUE
         DFIDP(I,J,K) = S
   30 CONTINUE
      INDICP = 1
   31 CONTINUE
      IF (NOPTIO.EQ.4) GO TO 58
C
C  THERMOELASTICITE SEULEMENT
C  CALCUL DE T DF-1* DP * TD * E
C
      IF (NOTE .GE. 2)  CALL AZEROD(6,3,1,DFDE(1,1,1))
C      INUTILE SI AU DEPART LE COMMON THELA0 EST INITILISE A 0
      DO 57 N=1,NDSM
         DO 56 KIN=1,6
            IBLOC = 0
            IF (NOTE .LT. 2) GO TO 43
C
C  BLOC NUMERO 1 (1.1)
C
            DO 32 I=1,6
               DO 32 J=1,3
                  J1 = (J-1)*3 + 1
                  DFDE(I,J,1) = DE(J1,1) * DFIDP(1,I,KIN)
   32       CONTINUE
            IBLOC = 1
            GO TO  46
C
C  BLOC NUMERO 2 (2.1)
C
   33       CONTINUE
            DO 34 I=1,6
               DO 34 J=1,3
                 J2 = 8 + J*3 
                 DFDE(I,J,1) = DE(J2,1) * DFIDP(2,I,KIN)
   34       CONTINUE
            IBLOC = 2
            GO TO 46
C
C  BLOC NUMERO 3 ( 3.1)
C
   35       CONTINUE
            DO 36 I=1,6
               DO 36 J=1,3
                  J3 = 18 + J*3
                  DFDE(I,J,1) = DE(J3,1) * DFIDP(3,I,KIN)
   36       CONTINUE
            IBLOC = 3
            GO TO 46
C
C LES BLOCS 4 5 ET 6 NE CONTRIBUENT PAS
C
C  CAS ANISOTROPE GENERAL
C
   43       CONTINUE
            IBLOC = IBLOC + 1
            DO 45 I=1,6
               DO 45 J=1,3
                  S = 0.D0
                  DO 44 L=1,3
                     KK = 9*(IBLOC-1) + 3*(J-1) + L
                     S = S + DE(KK,1) * DFIDP(L,I,KIN)
   44             CONTINUE
            DFDE(I,J,1) = S
   45       CONTINUE
C
C  CALCUL DE ALPHA * T ( 1 1 1 0 0 0)* TEMPER
C
   46       CONTINUE
            ATSIG = VOLM(22) * TEMPER(N,KIN)
C
C   CONTRIBUTION  AU SECOND MEMBRE DE LA THERMOELASTICITE
C     1.  GESTION DES BLOCS
C     2.  RANGEMENT PAR D.L.
            IF (IBLOC.GT.3) GO TO 54
            DO 52 I=1,6
               S = 0.D0
               DO 51 J=1,3
                  S = S + DFDE(I,J,1) * ATSIG
   51          CONTINUE
            I1 = IBLT(IBLOC) + I
            KK = IJT(I1)
            BE(N,KK) = BE(N,KK) + S/12.D0
   52       CONTINUE
            IF (NOTE .LT. 2) GO TO 53
            GO TO (33,35,54),IBLOC
   53       CONTINUE
            IF ( (NOTE.LT.2) .AND. (IBLOC.LT.3)) GO TO 43
   54       CONTINUE
   56    CONTINUE
   57 CONTINUE
C
C CONTRIBUTION AU SECOND MEMBRE DES CONTRAINTES INITIALES 
C   1. RANGEMENT PAR D.L.
   58 CONTINUE
      IF (NCONTR.EQ.0) RETURN
      DO 63 N=1,NDSM
         DO 62 KIN=1,6
            DO 60 J=1,6
               ATCNTR(J) = DFIDP(1,J,KIN)*VO1F(N,1) +
     +         DFIDP(2,J,KIN)*VO1F(N,4) + DFIDP(3,J,KIN)*VO1F(N,6)
               J6 = J + 6
               ATCNTR(J6) = DFIDP(2,J,KIN)*VO1F(N,2) +
     +         DFIDP(1,J,KIN)*VO1F(N,4) + DFIDP(3,J,KIN)*VO1F(N,5)
               J12 = J + 12
               ATCNTR(J12) = DFIDP(3,J,KIN)*VO1F(N,3) +
     +         DFIDP(2,J,KIN)*VO1F(N,5) + DFIDP(1,J,KIN)*VO1F(N,6)
   60       CONTINUE
            DO 61 I=1,18
               KK = IJT(I)
               BE(N,KK) = BE(N,KK) - ATCNTR(I) / 12.D0
   61       CONTINUE
   62    CONTINUE
   63 CONTINUE
C2000 FORMAT(1X,'%% ERROR ES3R1D :  LOSSES NOT YET IMPLEMENTED ')       #GB
 2000 FORMAT(1X,'%% ERREUR ES3R1D : PERTES NON ENCORE IMPLEMENTEES')    #F
      END

