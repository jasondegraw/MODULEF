      SUBROUTINE NUMLIG(NBRE,NOP5,NCGE,NARETE,NPTR,NARLOC,NOES)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  NUMEROTER LES NOEUDS AJOUTES SUR LES ARETES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBRE    : NOMBRE DE NOEUDS A RAJOUTER PAR ARETE
C  NOP5    : TABLEAU NOP5 ( ADRESSE : DECALAGE DEJA EFFECTUE )
C  NCGE    : CODE DE L' ELEMENT
C  NARETE  : TABLEAU DES ARETES
C  NPTR    : TABLEAU POINTEUR
C  NARLOC  : EXTREMITES DES ARETES DE L' ELEMENT EN COURS DE TRAITEMENT
C  NOES    : PREMIER NUMERO DISPONIBLE POUR LA PREMIERE ARETE
C  OUT :                                       --------
C  ---
C  NOP5    : REMPLI
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  JUIN 1983
C  ...................................................................
      DIMENSION NOP5(*),NARETE(*),NPTR(*),NARLOC(*)
C
      NAR = NBARET(NCGE)
C
C    BOUCLE SUR LE NOMBRE D' ARETES DE L' ELEMENT
C    --------------------------------------------
      DO 5 J=1,NAR
         IEX1 = NARLOC(2*J-1)
         IEX2 = NARLOC(2*J)
         CALL NOSNAR(NARETE,NPTR,IEX1,IEX2,NUMERO)
         NSIGN = 1
         IF ( NUMERO .LT. 0 ) NSIGN = 2
         NUMERO = IABS(NUMERO)
C
C       IL Y A NBRE NOEUDS A AJOUTER
C       ----------------------------
         DO 4 K=1,NBRE
            IF ( NSIGN .EQ. 1 ) THEN
C  -----     SENS DIRECT       -----
            KM = K + ( J - 1 ) * NBRE
                                ELSE
C  -----     SENS INDIRECT     -----
            KM =  J * NBRE - K + 1
            END IF
            NOP5(KM) =  NOES + ( NUMERO - 1 ) * NBRE + K
    4    CONTINUE
    5 CONTINUE
      END
