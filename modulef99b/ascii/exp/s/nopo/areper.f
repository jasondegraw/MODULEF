      SUBROUTINE AREPER(KAR,KA,IEL,NCGE,IS,NREF,SOMMET,MATINT,NPINT,
     +                  NB,ARETE,IMAX)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR ARETE A PARTIR D'UNE PERMUTATION DE MATINT
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --   IS   : LES SOMMETS DE L'ELEMENT IEL
C          SOMMET : LES SOMMETS DE L'ARETE KAR DE IEL
C          MATINT : LA LISTE DES NOEUDS INTERNE A L'ARETE KAR
C     OUT :
C     ---  KA   : L'ARETE DE L'ELEMENT IEL REMPLI ( ORDRE MODULEF )
C          NB   : NOMBRE DE POINTS HORS EXTREMITES PAR ARETE
C          ARETE : LA LISTE DES NOEUDS INTERNE DE CETTE ARETE
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .............................................................
      INTEGER SOMMET(*),IS(*),MATINT(*),NB(12,3),KA(*)
      INTEGER EGAL,IORD(2)
      INTEGER NARTRI(6),NARQUA(8),NARTET(12),NARPEN(18),NARHEX(24)
      INTEGER ARETE(IMAX,*)
C
      DATA NARTRI / 1,2, 2,3, 3,1/
      DATA NARQUA / 1,2, 2,3, 3,4, 4,1/
      DATA NARTET / 1,2, 2,3, 3,1, 1,4, 2,4, 3,4 /
      DATA NARPEN / 1,2, 2,3, 3,1, 1,4, 2,5, 3,6, 4,5, 5,6, 6,4/
      DATA NARHEX / 1,2, 2,3, 3,4, 4,1, 1,5, 2,6, 3,7, 4,8, 5,6, 6,7 ,
     +              7,8, 8,5 /
C
      NBAR = NBARET(NCGE)
C
      IF ( NCGE .EQ. 2 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU SEGMENT                ------
C        --------------------------------------------------------
         INDA = 0
C            K = 1
            ISOM1 = IS( 1 )
C            K = 2
            ISOM2 = IS( 2 )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = 1
                     GO TO 22
               END IF
            END IF
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   22    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 23 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   23          CONTINUE
            ELSE
               DO 24 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   24          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      ELSE IF ( NCGE .EQ. 3 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU TRIANGLE               ------
C        --------------------------------------------------------
         INDA = 0
         DO 31 I=1,NBAR
            K = 1
            ISOM1 = IS( NARTRI( 2*(I-1) + K ) )
            K = 2
            ISOM2 = IS( NARTRI( 2*(I-1) + K ) )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = I
                     GO TO 32
               END IF
            END IF
   31    CONTINUE
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   32    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 33 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   33          CONTINUE
            ELSE
               DO 34 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   34          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU QUADRANGLE             ------
C        --------------------------------------------------------
         INDA = 0
         DO 41 I=1,NBAR
            K = 1
            ISOM1 = IS( NARQUA( 2*(I-1) + K ) )
            K = 2
            ISOM2 = IS( NARQUA( 2*(I-1) + K ) )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = I
                     GO TO 42
               END IF
            END IF
   41    CONTINUE
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   42    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 43 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   43          CONTINUE
            ELSE
               DO 44 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   44          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      ELSE IF ( NCGE .EQ. 5 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU TETRAEDRE              ------
C        --------------------------------------------------------
         INDA = 0
         DO 51 I=1,NBAR
            K = 1
            ISOM1 = IS( NARTET( 2*(I-1) + K ) )
            K = 2
            ISOM2 = IS( NARTET( 2*(I-1) + K ) )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = I
                     GO TO 52
               END IF
            END IF
   51    CONTINUE
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   52    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 53 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   53          CONTINUE
            ELSE
               DO 54 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   54          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      ELSE IF ( NCGE .EQ. 6 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU PENTAEDRE              ------
C        --------------------------------------------------------
         INDA = 0
         DO 61 I=1,NBAR
            K = 1
            ISOM1 = IS( NARPEN( 2*(I-1) + K ) )
            K = 2
            ISOM2 = IS( NARPEN( 2*(I-1) + K ) )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = I
                     GO TO 62
               END IF
            END IF
   61    CONTINUE
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   62    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 63 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   63          CONTINUE
            ELSE
               DO 64 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   64          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      ELSE IF ( NCGE .EQ. 7 ) THEN
C        --------------------------------------------------------
C        ------              CAS DE L'HEXAEDRE             ------
C        --------------------------------------------------------
         INDA = 0
         DO 71 I=1,NBAR
            K = 1
            ISOM1 = IS( NARHEX( 2*(I-1) + K ) )
            K = 2
            ISOM2 = IS( NARHEX( 2*(I-1) + K ) )
C            EGAL = 0
            IF ( ISOM1 .LT. ISOM2 ) THEN
               INV = 0
               IORD(1) = ISOM1
               IORD(2) = ISOM2
            ELSE
               INV = 1
               IORD(1) = ISOM2
               IORD(2) = ISOM1
            END IF
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
C                     EGAL = 1
                     INDA = I
                     GO TO 72
               END IF
            END IF
   71    CONTINUE
         PRINT *,' %% AREPER : PAS D''ARETE RETROUVEE '
         CALL TILT
   72    CONTINUE
C        ---   L'ARETE SOMMET EST L'ARETE INDA DE IEL   ---
         IF ( KA(INDA) .EQ. 0 ) THEN
            KA(INDA) = 1
            ARETE(INDA,1) = NREF
            ARETE(INDA,2) = NPINT
            IF ( INV .EQ. 0 ) THEN
               DO 73 I=1,NPINT
                  ARETE(INDA,2+I) = MATINT(I)
   73          CONTINUE
            ELSE
               DO 74 I=1,NPINT
                  IV = NPINT - I + 1
                  ARETE(INDA,2+I) = MATINT(IV)
   74          CONTINUE
            END IF
            NB(INDA,1) = NPINT
            NB(INDA,2) = SOMMET(1)
            NB(INDA,3) = SOMMET(2)
         END IF
      END IF
      END
