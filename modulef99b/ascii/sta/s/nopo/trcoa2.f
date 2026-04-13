      SUBROUTINE TRCOA2(NOP2,NOP5E,FA,NOP5S,LNOP5S)
C **********************************************************************
C
C  BUT:
C    ETABLIR LES INFORMATIONS DANS NOP5S RELATIVES A LA FACE (3D) OU A
C  L'ARETE (2D) DE NUMERO FA DE L'ELEMENT DECRIT DANS NOP5E.
C
C  ENTREE:
C    NOP2(1:*)  = TABLEAU NOP2 RELATIF A LA PARTIE DE LA S.D. DEJA
C                 CONSTRUITE.
C    NOP5E(1:*) = PARTIE RELATIVE A L'ELEMENT EN COURS DU TABLEAU NOP5
C                 DE LA S.D.E. NOPO.
C    FA         = NUMERO DE LA FACE (3D) OU DE L'ARETE (2D) A EXTRAIRE.
C
C  SORTIE:
C    NOP5S(1:*) = PARTIE DU TABLEAU NOP5 DE LA S.D.S. NOPO RELATIVE A
C                 L'ELEMENT CONSTITUE PAR LA FACE (3D) OU L'ARETE (2D)
C                 DE NUMERO FA DE L'ELEMENT DECRIT DANS NOP5E.
C    LNOP5S     = LONGUEUR DE CES INFORMATIONS.
C      LES INFORMATIONS DANS LE TABLEAU NOP2 SONT MISES A JOUR SAUF LES
C    NOMBRES DE NOEUDS, POINTS AINSI QUE LA PLUS GRANDE DIFFERENCE ENTRE
C    2 NOEUDS D'UN MEME ELEMENT.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER NOP2(*),NOP5E(*),FA
      INTEGER NOP5S(*),LNOP5S
C
      INTEGER IINFO,NBSOME,NBARET,NBFACE,TRCSOM,CODEFA,ARETFA
C
      INTEGER FRANC
      PARAMETER (FRANC=0)
      INTEGER SEGMEN
      PARAMETER (SEGMEN=2)
C
      INTEGER N1,NCGEE,NCGES,NPO,NNO,I,IAE,IAS,IAS1,MAXREF,REF,NMAE,IAE1
      INTEGER J,NDSDE,IMPRIM,FAS
C
      N1    = NOP2(16)
      NCGEE = NOP5E(1)
      IF ( NCGEE .GE. 3 .AND. NCGEE .LE. 4 ) THEN
C
C       TRIANGLE OU QUADRILATERE ==> SEGMENT.
C       ------------------------------------
        NCGES = SEGMEN
        NPO   = NBSOME(NCGES)
        NNO   = NPO + N1
C
C       RECUPERATION DES NOEUDS.
C       -----------------------
        DO 100 I = 1 , NPO
          NOP5S(I+4) = NOP5E ( TRCSOM(I,FA,NCGEE) + 4 )
  100   CONTINUE
        IF ( NOP2(4) .EQ. 0 ) THEN
C
C         NOEUDS ET POINTS NE COINCIDENT PAS PARTOUT.
C         ------------------------------------------
          IAE = 4 + NBSOME(NCGEE) + ( FA - 1 ) * N1
          IAS = 4 + NPO
          DO 200 I = 1 , N1
            NOP5S(IAS+I) = NOP5E(IAE+I)
  200     CONTINUE
C
C         RECUPERATION DES POINTS.
C         -----------------------
          IAE        = 5 + NOP5E(4)
          IAS        = 5 + NNO
          NOP5S(IAS) = NPO
          DO 300 I = 1 , NPO
            NOP5S(IAS+I) = NOP5E ( TRCSOM(I,FA,NCGEE) + IAE )
  300     CONTINUE
          IAS = IAS + NPO + 1
          IAE = IAE + NOP5E(IAE) + 1 + NBARET(NCGEE)
        ELSE
C
C         NOEUDS ET POINTS COINCIDENT PARTOUT.
C         -----------------------------------
          IAS = 5 + NNO
          IAE = 5 + NOP5E(4) + NBARET(NCGEE)
        END IF
C
C       RECUPERATION DES NUMEROS DE REFERENCE.
C       -------------------------------------
        IAS1   = IAS
        MAXREF = 0
        DO 400 I = 1 , NBSOME(NCGES)
          IAS1        = IAS1 + 1
          REF         = NOP5E ( IAE + TRCSOM(I,FA,NCGEE) )
          NOP5S(IAS1) = REF
          IF ( REF .GT. MAXREF ) THEN
            MAXREF = REF
          END IF
  400   CONTINUE
        IF ( MAXREF .GT. 0 ) THEN
          NOP5S(IAS) = 3
          NMAE       = IAS1 - IAS + 1
          LNOP5S     = IAS1
        ELSE
          NMAE   = 0
          LNOP5S = IAS - 1
        END IF
      ELSE IF (NCGEE .GE. 5 .AND. NCGEE .LE.7 ) THEN
C
C       TETRAEDRE, PENTAEDRE OU HEXAEDRE ==> TRIANGLE OU QUADRILATERE.
C       -------------------------------------------------------------
        NCGES = CODEFA(FA,NCGEE)
        NPO   = NBSOME(NCGES)
        NNO   = NPO + NBARET(NCGES)*N1 + NOP2(NCGES+14)
C
C       RECUPERATION DES NOEUDS SOMMETS.
C       -------------------------------
        DO 500 I = 1 , NPO
          NOP5S(I+4) = NOP5E ( TRCSOM(I,FA,NCGEE) + 4 )
  500   CONTINUE
        IF ( NOP2(4) .EQ. 0 ) THEN
C
C         NOEUDS ET POINTS NE COINCIDENT PAS PARTOUT
C         RECUPERATION DES NOEUDS INTERNES AUX ARETES.
C         -------------------------------------------
          IAE = 4 + NBSOME(NCGEE)
          IAS = 4 + NPO
          DO 600 I = 1 , NBARET(NCGES)
            REF = ARETFA(I,FA,NCGEE)
            IF ( REF .GT. 0 ) THEN
C
C             ARETE DANS LE SENS NORMAL.
C             -------------------------
              IAE1 = IAE + ( REF - 1 ) * N1
              DO 700 J = 1 , N1
                IAS        = IAS  + 1
                IAE1       = IAE1 + 1
                NOP5S(IAS) = NOP5E(IAE1)
  700         CONTINUE
            ELSE
C
C             ARETE DANS LE SENS INVERSE.
C             --------------------------
              IAE1 = IAE - REF * N1
              DO 800 J = 1 , N1
                IAS        = IAS  + 1
                NOP5S(IAS) = NOP5E(IAE1)
                IAE1       = IAE1 - 1
  800         CONTINUE
            END IF
  600     CONTINUE
C
C         NOEUDS INTERNES A LA FACE.
C         -------------------------
          IAE = IAE + NBARET(NCGEE) * N1
          DO 900 I = 1 , FA - 1
            IAE = IAE + NOP2 ( CODEFA(I,NCGEE) + 14 )
  900     CONTINUE
          DO 1000 I = 1 , NOP2(NCGES+14)
            NOP5S(IAS+I) = NOP5E(IAE+I)
 1000     CONTINUE
C
C         RECUPERATION DES POINTS.
C         -----------------------
          IAE        = 5 + NOP5E(4)
          IAS        = 5 + NNO
          NOP5S(IAS) = NPO
          DO 1100 I = 1 , NPO
            NOP5S(IAS+I) = NOP5E( TRCSOM(I,FA,NCGEE) + IAE )
 1100     CONTINUE
          IAS = IAS + NPO + 1
          IAE = IAE + NOP5E(IAE) + 1 + NBFACE(NCGEE)
        ELSE
C
C         NOEUDS ET POINTS COINCIDENT PARTOUT.
C         -----------------------------------
          IAS = 5 + NNO
          IAE = 5 + NOP5E(4) + NBFACE(NCGEE)
        END IF
C
C       RECUPERATION DES REFERENCES.
C       ---------------------------
        NOP5S(IAS) = 2
        IAS1       = IAS
        MAXREF     = 0
        DO 1200 I = 2 , 3
          IF ( I .EQ. 2 ) THEN
            FAS = NBARET(NCGES)
          ELSE
            FAS = NBSOME(NCGES)
          END IF
          DO 1300 J = 1 , FAS
            IF ( I .EQ. 2 ) THEN
              REF = IABS ( ARETFA(J,FA,NCGEE) )
            ELSE
              REF = TRCSOM(J,FA,NCGEE)
            END IF
            REF         = NOP5E(IAE+REF)
            IAS1        = IAS1 + 1
            NOP5S(IAS1) = REF
            IF ( REF .GT. MAXREF ) THEN
              MAXREF = REF
            END IF
 1300     CONTINUE
          IF ( MAXREF .EQ. 0 ) THEN
           NOP5S(IAS) = 3
           IAS1       = IAS
          END IF
          IF ( I .EQ. 2 ) THEN
            IAE = IAE + NBARET(NCGEE)
          ELSE
            IAE = IAE + NBSOME(NCGEE)
          END IF
 1200   CONTINUE
        IF ( MAXREF .GT. 0 ) THEN
          NMAE   = IAS1 - IAS + 1
          LNOP5S = IAS1
        ELSE
          NMAE = 0
          LNOP5S = IAS - 1
        END IF
      ELSE
C
C       ELEMENT NON PREVU.
C       -----------------
        IMPRIM = IINFO('IMPRIMANTE')
        IF ( IINFO('LANGUE') .EQ. FRANC ) THEN
          WRITE (IMPRIM,10001) NCGEE
        ELSE
          WRITE (IMPRIM,20001) NCGEE
        END IF
        CALL ARRET(88)
      END IF
C
C     FINITION DE NOP5.
C     MISE A JOUR DE NOP2.
C     -------------------
      NOP5S(1) = NCGES
      NOP5S(2) = NMAE
      NDSDE    = NOP5E(3)
      NOP5S(3) = NDSDE
      NOP5S(4) = NNO
      IF ( MAXREF .GT. NOP2(2) ) THEN
        NOP2(2) = MAXREF
      END IF
      IF ( NDSDE .GT. NOP2(3) ) THEN
        NOP2(3) = NDSDE
      END IF
      NOP2(5)       = NOP2(5) + 1
      NOP2(NCGES+5) = NOP2(NCGES+5) + 1
      IF ( NMAE .GT. 0 ) THEN
        NOP2(14) = NOP2(14) + 1
      END IF
      NOP2(26) = NOP2(26) + LNOP5S
C
      RETURN
C
10001 FORMAT (' ERREUR TRCOA2: ELEMENT DE CODE',I3,'  NON PREVU')
C
20001 FORMAT (' ERROR TRCOA2: ELEMENT CODE',I3,'  UNKNOWN')
      END
