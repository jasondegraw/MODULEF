      SUBROUTINE TRCOA3(NOEPOI,NMAX,NCOPNP,NE,NOP5,NBNOPO,TANOPO,DIFF)
C **********************************************************************
C
C  BUT:
C    ETABLIR UNE NUMEROTATION CONSECUTIVE DES NOEUDS OU POINTS DANS UNE
C  S.D. NOPO.
C
C  ENTREE:
C    NOEPOI    = 1 : TRAITEMENT DES NOEUDS.
C    ......    = 2 : .............. POINTS.
C    NMAX      = NOMBRE MAXI DE NOEUDS (NOEPOI=1) OU POINTS (NOEPOI=2)
C                AUTORISE (RISQUE DE DEPASSEMENT DANS LE SUPER TABLEAU).
C    NCOPNP    = 1 : NOEUDS ET POINTS COINCIDENT PARTOUT.
C    ......    = 0 : ................ NE COINCIDENT PAS PARTOUT.
C    NE        = NOMBRE D'ELEMENTS DANS LA S.D. NOPO.
C    NOP5(1:*) = TABLEAU NOP5 DE LA S.D. NOPO DANS LEQUEL LES NOEUDS
C                (NOEPOI=1) OU LES POINTS (NOEPOI=2) SONT NUMEROTES PAR
C                UN ENSEMBLE D'INDICES ENTIERS QUELCONQUE (LES NUMEROS
C                NE SONT PAS FORCEMENT CONSECUTIFS).
C
C  SORTIE:
C    NBNOPO    = NOMBRE DE NOEUDS (NOEPOI=1) OU DE POINTS (NOEPOI=2).
C    NOP5(1:*) = TABLEAU NOP5 DE LA S.D. NOPO DANS LEQUEL LES NOEUDS
C                (NOEPOI=1) OU LES POINTS (NOEPOI=2) SONT NUMEROTES DE 1
C                A NBNOPO SELON L'ORDRE DES ELEMENTS ET DES NOEUDS OU
C                POINTS DANS L'ELEMENT.
C    POUR I ENTRE 1 ET NBNOPO
C      TANOPO(I) = ANCIEN INDICE DU NOEUD (OU POINT) DONT LE NOUVEL
C                  INDICE EST I.
C    FIN POUR
C    DIFF = PLUS GRANDE DIFFERENCE + 1 ENTRE DEUX NOEUDS (OU POINTS)
C           D'UN MEME ELEMENT.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER NOEPOI,NMAX,NCOPNP,NE,NOP5(*)
      INTEGER NBNOPO,TANOPO(*),DIFF
C
      INTEGER IINFO
C
      INTEGER FRANC
      PARAMETER (FRANC=0)
      INTEGER POINTS
      PARAMETER (POINTS=2)
C
      INTEGER PLUSGR,NBNOE,DI,ELEM,IA5,PETIT,GRAND,IA,NOELOC,INOE,ANCIND
      INTEGER NOUIND,IMPRIM
      LOGICAL PONCOI,ABSENT
C
      PLUSGR = IINFO('GRAND')
      PONCOI = NOEPOI .EQ. POINTS .AND. NCOPNP .EQ. 0
      NBNOE  = 0
      DI     = 0
      IA5    = 2
C
C     BOUCLE SUR LES ELEMENTS.
C     -----------------------
      DO 100 ELEM = 1 , NE
        PETIT = PLUSGR
        GRAND = 1
        IA    = IA5 + 2
        IF ( PONCOI ) THEN
          IA = IA + NOP5(IA) + 1
        END IF
        NOELOC = NOP5(IA)
C
C       BOUCLE SUR LES NOEUDS OU POINTS DE L'ELEMENT.
C       --------------------------------------------
        DO 200 INOE = 1 , NOELOC
          IA     = IA + 1
          ANCIND = NOP5(IA)
          NOUIND = 0
          ABSENT = .TRUE.
C
  300     IF (.NOT.( NOUIND .LT. NBNOE .AND. ABSENT )) GO TO 301
            NOUIND = NOUIND + 1
            ABSENT = TANOPO(NOUIND) .NE. ANCIND
          GO TO 300
  301     CONTINUE
C
          IF (ABSENT ) THEN
C
C           NOUVEAU NOEUD OU POINT.
C           ----------------------
            NOUIND         = NOUIND + 1
            IF ( NOUIND .GT. NMAX ) THEN
              IMPRIM = IINFO('IMPRIMANTE')
              IF ( IINFO('LANGUE') .EQ. FRANC ) THEN
                WRITE (IMPRIM,10001)
              ELSE
                WRITE (IMPRIM,20001)
              END IF
              CALL ARRET(88)
            END IF
            NBNOE          = NOUIND
            TANOPO(NOUIND) = ANCIND
          END IF
          NOP5(IA) = NOUIND
C
C         RECHERCHE DES INDICES EXTREMES.
C         ------------------------------
          IF ( NOUIND .LT. PETIT ) THEN
            PETIT = NOUIND
          END IF
          IF ( NOUIND .GT. GRAND ) THEN
            GRAND = NOUIND
          END IF
  200   CONTINUE
C
        NOUIND = GRAND - PETIT
        IF ( NOUIND .GT. DI ) THEN
          DI = NOUIND
        END IF
        IF ( NCOPNP .EQ. 1 ) THEN
          IA5 = IA5 + NOP5(IA5) + NOP5(IA5+2) + 4
        ELSE
          IA  = IA5 + NOP5(IA5+2) + 3
          IA5 = IA5 + NOP5(IA5) + NOP5(IA5+2) + NOP5(IA) + 5
        END IF
  100 CONTINUE
C
      NBNOPO = NBNOE
      DIFF   = DI + 1
C
      RETURN
C
10001 FORMAT(' ERREUR TRCOA3: DEPASSEMENT DANS LE TABLEAU PRINCIPAL')
C
20001 FORMAT(' ERROR TRCOA3: SUPER TABLE TOO SMALL')
      END
