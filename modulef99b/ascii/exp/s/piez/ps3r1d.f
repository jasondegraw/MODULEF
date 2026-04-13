      SUBROUTINE PS3R1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                 SURF,LSURF,NOREF,NDSM,NOPTIO,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. PS3R1D
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE PIEZOELECTRIQUE
C  ---      PENTAEDRE R1 DROIT  .
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL(M): CODE D ISOTROPIE   1   EXPRIME DANS LE SYSTEME X,Y,Z
C                                101 EXPRIME DANS LE SYSTEME X,Y,Z
C                                    MAIS AVEC PARTIE IMAGINAIRE
C                                2   A PASSER DANS UN AUTRE REPERE
C                                102 A PASSER DANS UN AUTRE REPERE
C                                    MAIS AVEC PARTIE IMAGINAIRE
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   SURF    : DONNEES PHYSIQUES SURFACIQUES (FORCE,2ND MEMBRE STANDARD)
C   LSURF   : LONGUEUR DE CE TABLEAU
C   NOREF   : TABLEAU DES NUMEROS DES FRONTIERES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C   NOPTIO  : INUTILISE POUR LE MOMENT
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   BE      : TABLEAU DES SECONDS MEMBRES
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C
C  REMARQUE :
C  ----------
C    LA VARIABLE EXIMAG DECLAREE EN SAVE SERT A IDENTIFIER
C    LE TRAITEMENT VISCOELASTIQUE (2: PRESENCE DE PARTIE IMAGINAIRE,
C    1: SINON)
C    CETTE FACON DE FAIRE EST RENDUE NECESSAIRE POUR LES FORCES CAR
C    LE NOTEL EST SYSTEMATIQUEMENT MIS A ZERO LORSQU'AUCUNE FORCE
C    N'EST IMPOSEE SUR L'ELEMENT ET IL EST DONC IMPOSSIBLE DE 
C    CONNAITRE LA LONGUEUR DU TABLEAU DANS CE CAS
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : TECHSONIC    1994      TEL : 93 74 94 71
C ...................................................................
      PARAMETER(NOEUDS=6) 
      REAL*8 BE(NDSM,*),SURF(NDSM,3,*)
      REAL*8 DESUR,DELTA
      INTEGER EXIMAG,NBNF(5),NUNF(4,5)
      DIMENSION X(*),Y(*),Z(*),NOREF(*),NOTEL(*)
      COMMON/THELA0/INDICM,INDICR,INDICF,INDICC,DELTA(6),NXZ1(324),
     +             DESUR(18),NXZ(648)
      SAVE EXIMAG

C NBNF : NOMBRE DE NOEUDS PAR FACE
      DATA NBNF/3,4,4,3,4/

C NUNF : NUMEROS DES NOEUDS DE LA FACE
      DATA NUNF/1,3,2,0,
     +          1,4,6,3,
     +          1,2,5,4,
     +          4,5,6,0,
     +          2,3,6,5/
C
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC = -1

      IF (NOCAL.LE.1) THEN
C---INITIALISATIONS
        EXIMAG = INT( NOTEL(1) / 100 ) + 1
        NINDI  = 2
        NMMAST = 24*NBREMO*NDSM * EXIMAG
        LSURF  = 12*NBREMO*NDSM * EXIMAG
        RETURN
      END IF

      NMMAST = 24 * NBREMO * NDSM * EXIMAG
      NNO    = NOEUDS * EXIMAG 
C
C  CALCUL DU DETERMINANT AUX 6 POINTS D INTEGRATION NUMERIQUE
C
      IF (INDICM.LE.0) THEN
        IND1 = 2
        IND2 = 1
        IND3 = 3
        IND4 = 1
        IND5 = 4
        IND6 = 1
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
C
        IND5 = 5
        IND6 = 2
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
C
        IND5 = 6
        IND6 = 3
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
C
        IND1 = 5
        IND2 = 4
        IND3 = 6
        IND4 = 4
        IND5 = 4
        IND6 = 1
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
C
        IND5 = 5
        IND6 = 2
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
C
        IND5 = 6
        IND6 = 3
        CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
C
        INDICM = 1
      END IF
C  
C  CONTRIBUTION DES FACES
C
      CALL AZEROD(NDSM,NNO,4,BE)

C-- BOUCLE SUR LES 5 FACES
      NBFACE = 5
      NC     = 0
C NDDL = NOMBRE DE DDL PAR NOEUDS
      NDDL   = 4
C NMAXFA = NOMBRE MAX DE NOEUDS PAR FACE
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

            DO 30 N = 1,NDSM
               DO 20 K = 1,EXIMAG
                  DO 15 III = 1,3
                     DO 10 II = 1,NBNF(IFACE)
                       NINC = (NUNF(II,IFACE)-1) * NDDL + III + 
     +                         NOEUDS * NDDL * (K-1) 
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

