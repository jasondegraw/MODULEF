      SUBROUTINE COLRES(NP,ARETD,NA,NE,TABGRO,
     +                  NES,LARET,LPOIN,NFS,LFACE,LVOL)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : MAJORER LARET,LPOIN,LFACE
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  NP     : NOMBRE DE POINTS SOMMET D'ELEMENTS GROSSIERS
C         ARETD  : LES ARETES DONNEES
C         NA     : NOMBRE D'ARETES DONNEES
C         NE     : NOMBRE D'ELEMENTS DONNES
C         TABGRO : CES ELEMENTS
C     OUT :
C     --- NES   : NOMBRE D'ELEMENTS GROSSIERS A CREER
C         NEMAX : MAJORANT DU NOMBRE D'ELEMENTS FINAL
C         LARET : TAILLE MAXI D'UNE ARETE
C         LPOIN : MAJORANT DU NOMBRE DE POINTS
C         NFS   : NOMBRE DE FACES
C         LFACE : TAILLE MAXI D'UNE FACE
C         LVOL  : MAJORANT DU NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      INTEGER NCGE,DECOUP,DEKOUP
      INTEGER ARETD(5,NA),TABGRO(11,NE)
      INTEGER NBFAC(7)
C
      DATA NBFAC / 0, 1, 1, 1, 4, 5, 6 /
C
  100 FORMAT(' %% COLRES : L''ELEMENT GROSSIER NUMERO ',I6,' DE CODE ',
     +       I6,' N''EST PAS RECONNU')
  101 FORMAT(' ** COLRES : L''ELEMENT GROSSIER NUMERO ',I6,' DE CODE ',
     +       I6,' AVEC UNE DECOUPE DE CODE ',I6/
     +       ' SERA DECOUPE SELON LE CODE ',I6,' !!!! ')
C
      IMPRIM = IINFO('IMPRIMANTE')
C
      NES = NE
      NFS = 0
      DO 10 I=1,NE
         NCGE   = TABGRO(1,I)
         DECOUP = TABGRO(10,I)
         DEKOUP = DECOUP
         NFS    = NFS + NBFAC(NCGE)
         IF ( NCGE .NE. DECOUP) THEN
            IMPR = 0
            IF ( NCGE .EQ. 2 ) THEN
               DEKOUP = 2
               TABGRO(10,I) = DEKOUP
               IMPR = 1
            ELSE IF ( NCGE .EQ. 3 ) THEN
               DEKOUP = 3
               TABGRO(10,I) = DEKOUP
               IMPR = 1
            ELSE IF ( NCGE .EQ. 4 ) THEN
               IF ( DECOUP .NE. 3 ) THEN
                  NFS    = NFS + 1
                  DEKOUP = 3
                  TABGRO(10,I) = DEKOUP
                  IMPR = 1
               END IF
               NES = NES + 1
            ELSE IF ( NCGE .EQ. 5 ) THEN
               DEKOUP = 5
               TABGRO(10,I) = DEKOUP
               IMPR = 1
            ELSE IF ( NCGE .EQ. 6 ) THEN
               IF ( DECOUP .NE. 5 ) THEN
                  NFS = NFS + 5
                  DEKOUP = 5
                  TABGRO(10,I) = DEKOUP
                  IMPR = 1
               END IF
               NES = NES + 2
            ELSE IF ( NCGE .EQ. 7 ) THEN
               IF ( DECOUP .EQ. 5 ) THEN
                  NFS = NFS + 10
                  NES = NES + 4
               ELSE IF ( DECOUP .EQ. 6 ) THEN
                  NFS = NFS + 3
                  NES = NES + 1
               ELSE
                  DEKOUP = 7
                  TABGRO(10,I) = DEKOUP
                  IMPR = 1
               END IF
            ELSE
               WRITE (IMPRIM,100) I,NCGE
               CALL TILT
            END IF
            IF ( IMPR .EQ. 1 ) THEN
               WRITE (IMPRIM,101) I,NCGE,DECOUP,DEKOUP
            END IF
         END IF
   10 CONTINUE
C
      NPO = 0
      DO 20 I=1,NA
         NPAR = ARETD(4,I)
         NPO  = MAX(NPAR,NPO)
   20 CONTINUE
C
      LARET = NPO + 5
      LPOIN = NE*NPO*NPO*NPO + NFS*NPO*NPO + NA*NPO + NP
      LFACE = NPO*NPO + 7
      NBSUB  = NPO + 1
      LVOL   = NES * (NBSUB**3)
      END
