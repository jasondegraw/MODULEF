      SUBROUTINE FACPER(KFA,KF,IEL,NCGE,IS,NB,NREF,SOMMET,
     +                  MATINT,FACE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR FACE A PARTIR D'UNE PERMUTATION DE MATINT
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --   IS   : LES SOMMETS DE L'ELEMENT IEL
C          NB   : LE NOMBRE DE POINTS SUR LES ARETES (HORS EXTREMITES)
C          SOMMET : LES SOMMETS DE LA FACE KFA DE IEL
C          MATINT : LA LISTE DES NOEUDS INTERNE A LA FACE KFA
C     OUT :
C     ---  KF   : LA FACE DE L'ELEMENT IEL REMPLI ( ORDRE MODULEF )
C          FACE : LA LISTE DES NOEUDS INTERNE DE CETTE FACE
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .............................................................
      INTEGER SOMMET(*),IS(*),MATINT(*),NB(12,3),NBB(12,3),KF(*)
      INTEGER EGAL,ISOM(4),IORD(4)
      INTEGER NFATET(12),NFAPEN(20),NFAHEX(24)
      INTEGER FACE(*)
C
      DATA NFATET / 1,3,2,   1,4,3,   1,2,4,   2,3,4 /
      DATA NFAPEN / 1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5 /
      DATA NFAHEX / 1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6,
     +              3,4,8,7 /
C
      NBFA = NBFACE(NCGE)
C
      IF ( NCGE .EQ. 2 ) THEN
      ELSE IF ( NCGE .EQ. 3 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU TRIANGLE               ------
C        --------------------------------------------------------
         INDF = 0
         NBFA = 1
         DO 31 I=1,NBFA
            ISOM(4) = 0
            DO 30 K=1,3
               ISOM(K) = IS( K )
   30       CONTINUE
C            EGAL = 0
            CALL TRI4(ISOM,IORD)
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
                  IF ( SOMMET(3) .EQ. IORD(3) ) THEN
                     IF ( SOMMET(4) .EQ. IORD(4) ) THEN
C                     EGAL = 1
                     INDF = I
                     GO TO 32
                  END IF
               END IF
            END IF
         END IF
   31    CONTINUE
         PRINT *,' %% FACPER : PAS DE FACE RETROUVEE '
         CALL TILT
   32    CONTINUE
C        ---   LA FACE SOMMET EST LA FACE INDF DE IEL   ---
         IF ( KF(INDF) .EQ. 0 ) THEN
            KF(INDF) = 1
            NB1      = NB(1,1)
            CALL FACTET(NBFA,MATINT,INDF,ISOM,NB1,FACE)
            INDIC = 1
            FACE(1*(INDIC-1) + INDF ) = NREF
         END IF
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU QUADRANGLE             ------
C        --------------------------------------------------------
         INDF = 0
         NBFA = 1
         DO 41 I=1,NBFA
            ISOM(4) = 0
            DO 40 K=1,4
               ISOM(K) = IS( K )
   40       CONTINUE
C            EGAL = 0
            CALL TRI4(ISOM,IORD)
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
                  IF ( SOMMET(3) .EQ. IORD(3) ) THEN
                     IF ( SOMMET(4) .EQ. IORD(4) ) THEN
C                     EGAL = 1
                     INDF = I
                     GO TO 42
                  END IF
               END IF
            END IF
         END IF
   41    CONTINUE
         PRINT *,' %% FACPER : PAS DE FACE RETROUVEE '
         CALL TILT
   42    CONTINUE
C        ---   LA FACE SOMMET EST LA FACE INDF DE IEL   ---
         IF ( KF(INDF) .EQ. 0 ) THEN
            KF(INDF) = 1
            IEX1 = MIN( ISOM(1),ISOM(2) )
            IEX2 = MAX( ISOM(1),ISOM(2) )
            DO 43 L=1,4
               ITE1 = NB(L,2)
               ITE2 = NB(L,3)
               IF ( IEX1 .EQ. ITE1 .AND. IEX2 .EQ. ITE2  ) THEN
                  NB1 = NB(L,1)
                  L1 = L + 1
                  IF ( L1 .EQ. 5 ) L1 = 1
                  NB2 = NB(L1,1)
                  GO TO 44
               END IF
   43       CONTINUE
   44       CONTINUE
            CALL FACHEX(NBFA,MATINT,INDF,ISOM,NB1,NB2,FACE)
            INDIC = 1
            FACE(1*(INDIC-1) + INDF ) = NREF
         END IF
      ELSE IF ( NCGE .EQ. 5 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU TETRAEDRE              ------
C        --------------------------------------------------------
         INDF = 0
         DO 51 I=1,NBFA
            ISOM(4) = 0
            DO 50 K=1,3
               ISOM(K) = IS( NFATET( 3*(I-1) + K ) )
   50       CONTINUE
C            EGAL = 0
            CALL TRI4(ISOM,IORD)
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
                  IF ( SOMMET(3) .EQ. IORD(3) ) THEN
                     IF ( SOMMET(4) .EQ. IORD(4) ) THEN
C                     EGAL = 1
                     INDF = I
                     GO TO 52
                  END IF
               END IF
            END IF
         END IF
   51    CONTINUE
         PRINT *,' %% FACPER : PAS DE FACE RETROUVEE '
         CALL TILT
   52    CONTINUE
C        ---   LA FACE SOMMET EST LA FACE INDF DE IEL   ---
         IF ( KF(INDF) .EQ. 0 ) THEN
            KF(INDF) = 1
            NB1      = NB(1,1)
            CALL FACTET(NBFA,MATINT,INDF,ISOM,NB1,FACE)
            INDIC = 1
            FACE(4*(INDIC-1) + INDF ) = NREF
         END IF
      ELSE IF ( NCGE .EQ. 6 ) THEN
C        --------------------------------------------------------
C        ------              CAS DU PENTAEDRE              ------
C        --------------------------------------------------------
         INDF = 0
         DO 61 I=1,NBFA
            DO 60 K=1,4
               INDIC   = NFAPEN( 4*(I-1) + K )
               IF ( INDIC .EQ. 0 ) THEN
                  ISOM(K) = 0
               ELSE
                  ISOM(K) = IS( INDIC )
               END IF
   60       CONTINUE
C            EGAL = 0
            CALL TRI4(ISOM,IORD)
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
                  IF ( SOMMET(3) .EQ. IORD(3) ) THEN
                     IF ( SOMMET(4) .EQ. IORD(4) ) THEN
C                     EGAL = 1
                     INDF = I
                     GO TO 62
                  END IF
               END IF
            END IF
         END IF
   61    CONTINUE
         PRINT *,' %% FACPER : PAS DE FACE RETROUVEE '
         CALL TILT
   62    CONTINUE
C        ---   LA FACE SOMMET EST LA FACE INDF DE IEL   ---
         IF ( KF(INDF) .EQ. 0 ) THEN
            KF(INDF) = 1
            IEX1 = MIN( ISOM(1),ISOM(2) )
            IEX2 = MAX( ISOM(1),ISOM(2) )
            DO 63 L=1,4
               ITE1 = NB(L,2)
               ITE2 = NB(L,3)
               IF ( IEX1 .EQ. ITE1 .AND. IEX2 .EQ. ITE2  ) THEN
                  NBB(1,1) = NB(L,1)
                  L1 = L + 1
                  IF ( INDF .EQ. 1 .OR. INDF .EQ. 4 ) THEN
                     IF ( L1 .EQ. 4 ) L1 = 1
                  ELSE
                     IF ( L1 .EQ. 5 ) L1 = 1
                  END IF
                  NBB(2,1) = NB(L1,1)
                  GO TO 64
               END IF
   63       CONTINUE
   64       CONTINUE
            CALL FACPEN(NBFA,MATINT,INDF,ISOM,NBB,FACE)
            INDIC = 1
            FACE(5*(INDIC-1) + INDF ) = NREF
         END IF
      ELSE IF ( NCGE .EQ. 7 ) THEN
C        --------------------------------------------------------
C        ------              CAS DE L'HEXAEDRE             ------
C        --------------------------------------------------------
         INDF = 0
         DO 71 I=1,NBFA
            DO 70 K=1,4
               INDIC   = NFAHEX( 4*(I-1) + K )
               ISOM(K) = IS( INDIC )
   70       CONTINUE
C            EGAL = 0
            CALL TRI4(ISOM,IORD)
C
            IF ( SOMMET(1) .EQ. IORD(1) ) THEN
               IF ( SOMMET(2) .EQ. IORD(2) ) THEN
                  IF ( SOMMET(3) .EQ. IORD(3) ) THEN
                     IF ( SOMMET(4) .EQ. IORD(4) ) THEN
C                     EGAL = 1
                     INDF = I
                     GO TO 72
                  END IF
               END IF
            END IF
         END IF
   71    CONTINUE
         PRINT *,' %% FACPER : PAS DE FACE RETROUVEE '
         CALL TILT
   72    CONTINUE
C        ---   LA FACE SOMMET EST LA FACE INDF DE IEL   ---
         IF ( KF(INDF) .EQ. 0 ) THEN
            KF(INDF) = 1
            IEX1 = MIN( ISOM(1),ISOM(2) )
            IEX2 = MAX( ISOM(1),ISOM(2) )
            DO 73 L=1,4
               ITE1 = NB(L,2)
               ITE2 = NB(L,3)
               IF ( IEX1 .EQ. ITE1 .AND. IEX2 .EQ. ITE2  ) THEN
                  NB1 = NB(L,1)
                  L1 = L + 1
                  IF ( L1 .EQ. 5 ) L1 = 1
                  NB2 = NB(L1,1)
                  GO TO 74
               END IF
   73       CONTINUE
   74       CONTINUE
            CALL FACHEX(NBFA,MATINT,INDF,ISOM,NB1,NB2,FACE)
            INDIC = 1
            FACE(6*(INDIC-1) + INDF ) = NREF
         END IF
      END IF
      END
