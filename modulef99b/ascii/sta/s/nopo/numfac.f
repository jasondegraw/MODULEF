      SUBROUTINE NUMFAC(ISET,ISEQ,NOP5,NCGE,NFACE,NPTR,NFALOC,NOET,
     +                  NOEQ)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  NUMEROTER LES NOEUDS AJOUTES SUR LES FACES
C  ---
C  IN :
C  --
C  ISET(Q) : NOMBRE DE NOEUDS A RAJOUTER PAR FACE TRI(QUADR)ANGULAIRE
C  NOP5    : TABLEAU NOP5 ( ADRESSE : DECALAGE DEJA EFFECTUE )
C  NCGE    : CODE DE L' ELEMENT
C  NFACE   : TABLEAU DES FACES
C  NPTR    : TABLEAU POINTEUR
C  NFALOC  : NOEUDS DES FACES DE L' ELEMENT EN COURS DE TRAITEMENT
C  NOET(Q) : NUMERO DISPONIBLE POUR LA PREMIERE FACE TRI(QUADR)ANGULAIRE
C  OUT :                               --------
C  ---
C  NOP5    : REMPLI
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  JUIN 1983
C  ...................................................................
      DIMENSION NOP5(*),NFACE(*),NPTR(*),NFALOC(*)
C
      NFA  = NBFACE(NCGE)
      K5   = 0
C
C    BOUCLE SUR LE NOMBRE DE FACES DE L' ELEMENT
C    -------------------------------------------
      DO 9 J=1,NFA
         IPO1 = NFALOC(4*J - 3)
         IPO2 = NFALOC(4*J - 2)
         IPO3 = NFALOC(4*J - 1)
         IPO4 = NFALOC(4*J)
         CALL NOSFAC(NFACE,NPTR,IPO1,IPO2,IPO3,IPO4,NPOS,NUMERO)
         IF ( IPO4 .EQ. 0 ) THEN
         NBRE = ISET
         NOES = NOET
         NBSOM = 3
                            ELSE
         NBRE = ISEQ
         NOES = NOEQ
         NBSOM = 4
         END IF
         IF ( NBRE .NE. 1 ) GO TO 4
C
C       IL Y A 1 SEUL NOEUD A AJOUTER
C       -----------------------------
         K5 = K5 + 1
         NOP5(K5) = NOES + NUMERO
         GO TO 9
    4    CONTINUE
C
C       IL Y A NBRE NOEUDS A AJOUTER
C       ----------------------------
         INPO = IABS(NPOS)
         NPOS = NPOS / INPO
         DO 5 K=1,NBRE
C
C          SENS DE LA FACE ET POSITION DU PREMIER NOEUD ==> PERMUTATION
C          ------------------------------------------------------------
            KK  = ( INPO  - 1 ) * NBRE / NBSOM  + K
            IF ( KK .GT. NBRE ) KK = KK - NBRE
            INDIC = K5 + K
            IF ( NPOS .LE. 0 ) INDIC = K5 + NBRE - K + 1
            NOP5( INDIC ) =  NOES + ( NUMERO - 1 ) * NBRE + KK
    5    CONTINUE
         K5 = K5 + NBRE
    9 CONTINUE
      END
