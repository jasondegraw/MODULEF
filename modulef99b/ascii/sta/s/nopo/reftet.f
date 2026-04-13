      SUBROUTINE REFTET(ELEM,IEL,PROV,REFPO,REFAR,REFFA)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : AFFECTER LES REFERENCES A ELEM ( CAS DU TETRAEDRE )
C     ---   POUR L'ELEMENT IEL
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER ELEM(36,*),PROV(4,2),REFPO(*),REFAR(*),REFFA(*)
      INTEGER SOMME,NUM(6),INDP(3),INDA(3),INDF(3),FTEM(3),IP(3)
      INTEGER NARTET(12),FACTET(12)
C
      DATA NARTET / 1,2, 2,3, 3,1, 1,4, 2,4, 3,4 /
      DATA FACTET / 1,3,2, 1,4,3, 1,2,4, 2,3,4   /
C
      INING = 0
C     ------   REFERENCE DES 4 SOMMETS   ------
      SOMME = 0
      DO 1 I=1,4
         NUM(I) = 0
         IP1  = PROV(I,1)
         ITEM = PROV(I,2)
         IF ( IP1 .EQ. 1 ) THEN
            NUM(I) = REFPO(ITEM)
         ELSE IF ( IP1 .EQ. 2 ) THEN
            NUM(I) = REFAR(ITEM)
         ELSE IF ( IP1 .EQ. 3 ) THEN
            NUM(I) = REFFA(ITEM)
         END IF
         SOMME  = SOMME + NUM(I)
    1 CONTINUE
      IF ( SOMME .NE. 0 ) THEN
         INING = 3
         DO 10 I=1,4
            ELEM(10+I,IEL) = NUM(I)
   10    CONTINUE
      END IF
C     ------   REFERENCE DES 6 ARETES   ------
      SOMME = 0
      DO 2 I=1,6
         NUM(I) = 0
         I1   = NARTET(2*(I-1) + 1 )
         I2   = NARTET(2*(I-1) + 2 )
         IP1   = PROV(I1,1)
         IP2   = PROV(I2,1)
         ITEM1 = PROV(I1,2)
         ITEM2 = PROV(I2,2)
         IF (       IP1 .EQ. 1 ) THEN
            IF (    IP2 .EQ. 1 ) THEN
C              +++   POINT POINT   +++
               ICODE = MIN(ITEM1,ITEM2) + 5 * MAX(ITEM1,ITEM2)
               IF ( ICODE .EQ. 11 ) NUM(I) = REFAR(1)
               IF ( ICODE .EQ. 17 ) NUM(I) = REFAR(2)
               IF ( ICODE .EQ. 16 ) NUM(I) = REFAR(3)
               IF ( ICODE .EQ. 21 ) NUM(I) = REFAR(4)
               IF ( ICODE .EQ. 22 ) NUM(I) = REFAR(5)
               IF ( ICODE .EQ. 23 ) NUM(I) = REFAR(6)
            ELSE IF ( IP2 .EQ. 2 ) THEN
C              +++   POINT ARETE   +++
               NUM(I) = REFAR(ITEM2)
            ELSE IF ( IP2 .EQ. 3 ) THEN
C              +++   POINT FACE    +++
               NUM(I) = REFFA(ITEM2)
            END IF
         ELSE IF (    IP1 .EQ. 2 ) THEN
            IF (      IP2 .EQ. 1 ) THEN
C              +++   ARETE POINT   +++
               NUM(I) = REFAR(ITEM1)
            ELSE IF ( IP2 .EQ. 2 ) THEN
C              +++   ARETE ARETE   +++
               IF ( ITEM1 .EQ. ITEM2 ) THEN
                  NUM(I) = REFAR(ITEM1)
               ELSE
                  JTEM1 = MIN(ITEM1,ITEM2)
                  JTEM2 = MAX(ITEM1,ITEM2)
                  IF (         JTEM1 .EQ. 1 ) THEN
                     IF (      JTEM2 .EQ. 2 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 3 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 4 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(3)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 2 ) THEN
                     IF (      JTEM2 .EQ. 3 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(4)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(4)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 3 ) THEN
                     IF (      JTEM2 .EQ. 4 ) THEN
                        NUM(I) = REFFA(2)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 4 ) THEN
                     IF (      JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 5 ) THEN
                     IF (      JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(4)
                     END IF
                  END IF
               END IF
            ELSE IF ( IP2 .EQ. 3 ) THEN
C              +++   ARETE FACE    +++
               NUM(I) = REFFA(ITEM2)
            END IF
         ELSE IF (    IP1 .EQ. 3 ) THEN
            IF (      IP2 .EQ. 1 ) THEN
C              +++   FACE POINT    +++
               NUM(I) = REFFA(ITEM1)
            ELSE IF ( IP2 .EQ. 2 ) THEN
C              +++   FACE ARETE    +++
               NUM(I) = REFFA(ITEM1)
            ELSE IF ( IP2 .EQ. 3 ) THEN
C              +++   FACE FACE     +++
               IF ( ITEM1 .EQ. ITEM2 ) THEN
                  NUM(I) = REFFA(ITEM1)
               ELSE
               END IF
            END IF
         END IF
         SOMME  = SOMME + NUM(I)
    2 CONTINUE
      IF ( SOMME .NE. 0 ) THEN
         INING = 2
         DO 20 I=1,6
            ELEM(18+I,IEL) = NUM(I)
   20    CONTINUE
      END IF
C     ------   REFERENCE DES 4 FACES   ------
      SOMME = 0
      DO 3 I=1,4
         NUM(I) = 0
         I1   = FACTET(3*(I-1) + 1 )
         I2   = FACTET(3*(I-1) + 2 )
         I3   = FACTET(3*(I-1) + 3 )
         IP(1)   = PROV(I1,1)
         IP(2)   = PROV(I2,1)
         IP(3)   = PROV(I3,1)
         FTEM(1) = PROV(I1,2)
         FTEM(2) = PROV(I2,2)
         FTEM(3) = PROV(I3,2)
C
         NBRP = 0
         NBRA = 0
         NBRF = 0
C
         DO 31 K=1,3
            IF ( IP(K) .EQ. 1 ) THEN
               NBRP = NBRP + 1
               INDP(NBRP) = K
            ELSE IF ( IP(K) .EQ. 2 ) THEN
               NBRA = NBRA + 1
               INDA(NBRA) = K
            ELSE IF ( IP(K) .EQ. 3 ) THEN
               NBRF = NBRF + 1
               INDF(NBRF) = K
            END IF
   31    CONTINUE
C           ---   ARBRE DES CAS REALISABLES   ---
         IF      ( NBRP .EQ. 1 ) THEN
              IF ( NBRA .EQ. 2 ) THEN
C                +++   POINT - ARETE - ARETE   +++
                  JTEM1 = MIN(FTEM(INDA(1)),FTEM(INDA(2)))
                  JTEM2 = MAX(FTEM(INDA(1)),FTEM(INDA(2)))
                  IF (      JTEM1 .EQ. 1 ) THEN
                     IF ( JTEM2 .EQ. 2  .OR. JTEM2 .EQ. 3 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 4  .OR. JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(3)
                     END IF
                  ELSE IF ( JTEM1 .EQ. 2 ) THEN
                     IF ( JTEM2 .EQ. 3 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 5  .OR. JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(4)
                     END IF
                  ELSE IF ( JTEM1 .EQ. 3 ) THEN
                     IF ( JTEM2 .EQ. 4  .OR. JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF ( JTEM1 .EQ. 4 ) THEN
                     IF ( JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF ( JTEM1 .EQ. 5 ) THEN
                     IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(4)
                     END IF
                  ELSE IF ( JTEM1 .EQ. 6 ) THEN
                  END IF
              END IF
         ELSE IF ( NBRP .EQ. 3 ) THEN
C                +++   POINT - POINT - POINT   +++
                 SOMME = FTEM(1) + FTEM(2) + FTEM(3)
                 IF ( SOMME .EQ. 6 ) NUM(I) = REFFA(1)
                 IF ( SOMME .EQ. 8 ) NUM(I) = REFFA(2)
                 IF ( SOMME .EQ. 7 ) NUM(I) = REFFA(3)
                 IF ( SOMME .EQ. 9 ) NUM(I) = REFFA(4)
         ELSE IF ( NBRA .EQ. 1 ) THEN
              IF ( NBRF .EQ. 2 ) THEN
C                +++   ARETE - FACE  - FACE    +++
                 IF ( FTEM(INDF(1)) .EQ. FTEM(INDF(2)) ) THEN
                    NUM(I) = REFFA( FTEM(INDF(1)))
                 END IF
              END IF
         ELSE IF ( NBRA .EQ. 2 ) THEN
              IF ( NBRF .EQ. 1 ) THEN
C                +++   ARETE - ARETE - FACE    +++
                 JTEM1 = FTEM(INDF(1))
                 JTEM2 = MIN(FTEM(INDA(1)),FTEM(INDA(2)))
                 JTEM3 = MAX(FTEM(INDA(1)),FTEM(INDA(2)))
                 IREF = 0
                 IF ( JTEM1 .EQ. 1 ) THEN
                    IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 2 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 1 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 3 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 2  .AND. JTEM3 .EQ. 3 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 2  .AND. JTEM3 .EQ. 2 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 3  .AND. JTEM3 .EQ. 3 ) THEN
                       IREF = 1
                    END IF
                 ELSE IF ( JTEM1 .EQ. 2 ) THEN
                    IF ( JTEM2 .EQ. 3  .AND. JTEM3 .EQ. 4 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 3  .AND. JTEM3 .EQ. 3 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 3  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 4  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 4  .AND. JTEM3 .EQ. 4 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 6  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    END IF
                 ELSE IF ( JTEM1 .EQ. 3 ) THEN
                    IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 4 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 1 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 1  .AND. JTEM3 .EQ. 5 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 4  .AND. JTEM3 .EQ. 5 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 4  .AND. JTEM3 .EQ. 4 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 5  .AND. JTEM3 .EQ. 5 ) THEN
                       IREF = 1
                    END IF
                 ELSE IF ( JTEM1 .EQ. 4 ) THEN
                    IF ( JTEM2 .EQ. 2  .AND. JTEM3 .EQ. 5 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 2  .AND. JTEM3 .EQ. 2 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 2  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 5  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 5  .AND. JTEM3 .EQ. 5 ) THEN
                       IREF = 1
                    ELSE IF ( JTEM2 .EQ. 6  .AND. JTEM3 .EQ. 6 ) THEN
                       IREF = 1
                    END IF
                 END IF
                 IF ( IREF .EQ. 1 ) THEN
                    NUM(I) = REFFA(FTEM(INDF(1)))
                 END IF
              END IF
         ELSE IF ( NBRA .EQ. 3 ) THEN
C                +++   ARETE - ARETE - ARETE   +++
                 JTEM1 = MIN(FTEM(1),FTEM(2),FTEM(3))
                 JTEM2 = FTEM(1)+FTEM(2)+FTEM(3)
                 IF (      JTEM2 .EQ. 6 ) THEN
                       NUM(I) = REFFA(1)
                 ELSE IF ( JTEM2 .EQ. 10 ) THEN
                       NUM(I) = REFFA(3)
                 ELSE IF ( JTEM2 .EQ. 13 ) THEN
                    IF (      JTEM1 .EQ. 3 ) THEN
                       NUM(I) = REFFA(2)
                    ELSE IF ( JTEM1 .EQ. 2 ) THEN
                       NUM(I) = REFFA(4)
                    END IF
                 END IF
         ELSE IF ( NBRF .EQ. 3 ) THEN
C                +++   FACE  - FACE  - FACE    +++
                 IF ( FTEM(1) .EQ. FTEM(2) .AND.
     +                FTEM(2) .EQ. FTEM(3) ) THEN
                    NUM(I) = REFFA(FTEM(INDF(1)))
                 END IF
         END IF
         SOMME  = SOMME + NUM(I)
    3 CONTINUE
      IF ( SOMME .NE. 0 ) THEN
         INING = 1
         DO 30 I=1,4
            ELEM(30+I,IEL) = NUM(I)
   30    CONTINUE
      END IF
      ELEM(10,IEL) = INING
      END
