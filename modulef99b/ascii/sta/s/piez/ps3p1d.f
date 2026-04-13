      SUBROUTINE PS3P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  SURF,LSUR,
     +                  NOREF,NDSM,NOPTIO,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. PS3P1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE PIEZOELECTRIQUE
C  ---      TETRAEDRE P1 DROIT  . 
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : 1   EXPRIME DANS LE SYSTEME X,Y,Z
C                                101 EXPRIME DANS LE SYSTEME X,Y,Z
C                                    MAIS AVEC PARTIE IMAGINAIRE
C                                2   A PASSER DANS UN AUTRE REPERE
C                                102 A PASSER DANS UN AUTRE REPERE
C                                    MAIS AVEC PARTIE IMAGINAIRE
C   X,Y,Z   : COORDONNEES DES POINTS DE L ELEMENT (SIMPLE PRECISION)
C   SURF    : FORCES SURFACIQUES
C   LSUR    : LONGUEUR DU TABLEAU SURF
C   NOREF   : TABLEAU DES NUMEROS DES FRONTIERES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C   NOPTIO  :  INUTILISE POUR L'INSTANT
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   BE      : TABLEAU DES SECONDS MEMBRES
C  REMARQUE :
C  ----------
C    LA VARIABLE EXIMAG DECLAREE EN SAVE SERT A IDENTIFIER
C    LE TRAITEMENT VISCOELASTIQUE (2: PRESENCE DE PARTIE IMAGINAIRE,
C    1: SINON)
C    CETTE FACON DE FAIRE EST RENDUE NECESSAIRE POUR LES FORCES CAR
C    LE NOTEL EST SYSTEMATIQUEMENT MIS A ZERO LORSQU'AUCUNE FORCE
C    N'EST IMPOSEE SUR L'ELEMENT ET IL EST DONC IMPOSSIBLE DE
C    CONNAITRE LA LONGUEUR DU TABLEAU DANS CE CAS
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 94 71
C ...................................................................
      PARAMETER (NOEUDS=4)
      DOUBLE PRECISION SURF,BE,DELTA,DESUR
      INTEGER EXIMAG,NBNF(4),NUNF(3,4)
      DIMENSION SURF(NDSM,3,*),
     +          BE(NDSM,NOEUDS*4*2),
     +          DESUR(12)
      DIMENSION X(*),Y(*),Z(*)
      DIMENSION NOTEL(*),NOREF(*)
      COMMON/THELA0/INDICM,INDICR,INDICF,INDICC,DELTA,
     +          DESUR,NXZ(994)
      SAVE EXIMAG

C NBNF : NOMBRE DE NOEUDS PAR FACE
      DATA NBNF/3,3,3,3/

C NUNF : NUMEROS DES NOEUDS DE LA FACE
      DATA NUNF/1,3,2,
     +          1,4,3,
     +          1,2,4,
     +          2,3,4/ 
C
      NTYTA   = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC = -1

      IF (NOCAL.LE.1) THEN
C---INITIALISATIONS
         NINDI  = 2
         EXIMAG = INT( NOTEL(1) / 100 ) + 1
         NMMAST = 16 * NBREMO * NDSM * EXIMAG
         LSUR  = 9 * NBREMO * NDSM * EXIMAG
         RETURN
      END IF

      NMMAST = 16 * NBREMO * NDSM * EXIMAG
      NNO    = NOEUDS * EXIMAG

      IF (INDICM.LE.0) THEN
C---CALCUL DU DETERMINANT
         IND1 = 2
         IND2 = 1
         IND3 = 3
         IND4 = 1
         IND5 = 4
         IND6 = 1
         CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
         INDICM = 1
      END IF
C
C  CONTRIBUTION DES FORCES SURFACIQUES AUX SECONDS MEMBRES
C
      CALL AZEROD(NDSM,NNO,4,BE)

C-- BOUCLE SUR LES 4 FACES
      NBFACE = 4
      NC     = 0
C NDDL = NOMBRE DE DDL PAR NOEUDS
      NDDL   = 4
C NMAXFA = NOMBRE MAX DE NOEUDS PAR FACE
      NMAXFA = 3
      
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
            DO 30 N = 1,NDSM
               DO 20 K = 1,EXIMAG
                  DO 15 III = 1,3
                     DO 10 II = 1,NBNF(IFACE)
                       NINC = (NUNF(II,IFACE)-1) * NDDL + III +
     +                        NOEUDS * NDDL  * (K-1)
                       BE(N,NINC) = BE(N,NINC) +
     +                       DESUR(NCPT+II-1)*SURF(N,III,NC+II)/.6D+01
  10                 CONTINUE
  15              CONTINUE
                  NC = NC + NMAXFA 
  20           CONTINUE
  30        CONTINUE
         ELSE
            NC = NC + NMAXFA *  EXIMAG
         END IF
 100  CONTINUE

      RETURN 
      END
