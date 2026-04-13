      SUBROUTINE REFPEN(ELEM,IEL,PROV,REFPO,REFAR,REFFA)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : AFFECTER LES REFERENCES A ELEM ( CAS DU PENTAEDRE )
C     ---   POUR L'ELEMENT IEL
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER ELEM(36,*),PROV(6,2),REFPO(*),REFAR(*),REFFA(*)
      INTEGER SOMME,NUM(9),INDP(4),INDA(4),INDF(4),FTEM(4),IP(4)
      INTEGER NARPEN(18),FACPEN(20)
C
      DATA NARPEN / 1,2, 2,3, 3,1, 1,4, 2,5, 3,6, 4,5, 5,6, 6,4 /
      DATA FACPEN / 1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5 /
C
      INING = 0
C     ------   REFERENCE DES 6 SOMMETS   ------
      SOMME = 0
      DO 1 I=1,6
         NUM(I) = 0
         IP1   = PROV(I,1)
         ITEM  = PROV(I,2)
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
         DO 10 I=1,6
            ELEM(10+I,IEL) = NUM(I)
   10    CONTINUE
      END IF
C     ------   REFERENCE DES 9 ARETES   ------
      SOMME = 0
      DO 2 I=1,9
         NUM(I) = 0
         I1   = NARPEN(2*(I-1) + 1 )
         I2   = NARPEN(2*(I-1) + 2 )
         IP1   = PROV(I1,1)
         IP2   = PROV(I2,1)
         ITEM1 = PROV(I1,2)
         ITEM2 = PROV(I2,2)
         IF (       IP1 .EQ. 1 ) THEN
            IF (    IP2 .EQ. 1 ) THEN
C              +++   POINT POINT   +++
               ICODE = MIN(ITEM1,ITEM2) + 7 * MAX(ITEM1,ITEM2)
               IF ( ICODE .EQ. 15 ) NUM(I) = REFAR(1)
               IF ( ICODE .EQ. 23 ) NUM(I) = REFAR(2)
               IF ( ICODE .EQ. 22 ) NUM(I) = REFAR(3)
               IF ( ICODE .EQ. 29 ) NUM(I) = REFAR(4)
               IF ( ICODE .EQ. 37 ) NUM(I) = REFAR(5)
               IF ( ICODE .EQ. 45 ) NUM(I) = REFAR(6)
               IF ( ICODE .EQ. 39 ) NUM(I) = REFAR(7)
               IF ( ICODE .EQ. 47 ) NUM(I) = REFAR(8)
               IF ( ICODE .EQ. 46 ) NUM(I) = REFAR(9)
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
                     ELSE IF ( JTEM2 .EQ. 7 ) THEN
                        NUM(I) = REFFA(3)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 2 ) THEN
                     IF (      JTEM2 .EQ. 3 ) THEN
                        NUM(I) = REFFA(1)
                     ELSE IF ( JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(5)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(5)
                     ELSE IF ( JTEM2 .EQ. 8 ) THEN
                        NUM(I) = REFFA(5)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 3 ) THEN
                     IF (      JTEM2 .EQ. 4 ) THEN
                        NUM(I) = REFFA(2)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     ELSE IF ( JTEM2 .EQ. 9 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 4 ) THEN
                     IF (      JTEM2 .EQ. 5 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(2)
                     ELSE IF ( JTEM2 .EQ. 7 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 9 ) THEN
                        NUM(I) = REFFA(2)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 5 ) THEN
                     IF (      JTEM2 .EQ. 6 ) THEN
                        NUM(I) = REFFA(5)
                     ELSE IF ( JTEM2 .EQ. 7 ) THEN
                        NUM(I) = REFFA(3)
                     ELSE IF ( JTEM2 .EQ. 8 ) THEN
                        NUM(I) = REFFA(5)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 6 ) THEN
                     IF (      JTEM2 .EQ. 8 ) THEN
                        NUM(I) = REFFA(2)
                     ELSE IF ( JTEM2 .EQ. 9 ) THEN
                        NUM(I) = REFFA(5)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 7 ) THEN
                     IF (      JTEM2 .EQ. 8 ) THEN
                        NUM(I) = REFFA(4)
                     ELSE IF ( JTEM2 .EQ. 9 ) THEN
                        NUM(I) = REFFA(4)
                     END IF
                  ELSE IF (    JTEM1 .EQ. 8 ) THEN
                     IF (      JTEM2 .EQ. 9 ) THEN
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
         DO 20 I=1,9
            ELEM(18+I,IEL) = NUM(I)
   20    CONTINUE
      END IF
C     ------   REFERENCE DES 5 FACES   ------
      SOMME = 0
      DO 3 I=1,5
         NUM(I) = 0
         I1   = FACPEN(4*(I-1) + 1 )
         I2   = FACPEN(4*(I-1) + 2 )
         I3   = FACPEN(4*(I-1) + 3 )
         I4   = FACPEN(4*(I-1) + 4 )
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
         IF ( I .EQ. 1  .OR.  I .EQ. 4 ) THEN
C           ------   FACES TRIANGULAIRES     ------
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
   31       CONTINUE
C           ---   ARBRE DES CAS REALISABLES   ---
            IF      ( NBRP .EQ. 1 ) THEN
                 IF ( NBRA .EQ. 2 ) THEN
C                   +++   POINT - ARETE - ARETE   +++
                     JTEM1 = MIN(FTEM(INDA(1)),FTEM(INDA(2)))
                     JTEM2 = MAX(FTEM(INDA(1)),FTEM(INDA(2)))
                     IF (         JTEM1 .EQ. 1 ) THEN
                        IF (      JTEM2 .EQ. 2 ) THEN
                           NUM(I) = REFFA(1)
                        ELSE IF ( JTEM2 .EQ. 3 ) THEN
                           NUM(I) = REFFA(1)
                        END IF
                     ELSE IF (    JTEM1 .EQ. 2 ) THEN
                        IF (      JTEM2 .EQ. 3 ) THEN
                           NUM(I) = REFFA(1)
                        END IF
                     ELSE IF (    JTEM1 .EQ. 7 ) THEN
                        IF (      JTEM2 .EQ. 8 ) THEN
                           NUM(I) = REFFA(4)
                        ELSE IF ( JTEM2 .EQ. 9 ) THEN
                           NUM(I) = REFFA(4)
                        END IF
                     ELSE IF (    JTEM1 .EQ. 8 ) THEN
                        IF (      JTEM2 .EQ. 9 ) THEN
                           NUM(I) = REFFA(4)
                        END IF
                     END IF
                 END IF
            ELSE IF ( NBRP .EQ. 3 ) THEN
C                   +++   POINT - POINT - POINT   +++
                    SOMME = FTEM(1) + FTEM(2) + FTEM(3)
                    IF ( SOMME .EQ.  6 ) NUM(I) = REFFA(1)
                    IF ( SOMME .EQ. 15 ) NUM(I) = REFFA(4)
            ELSE IF ( NBRA .EQ. 1 ) THEN
                 IF ( NBRF .EQ. 2 ) THEN
C                   +++   ARETE - FACE  - FACE    +++
                    IF ( FTEM(INDF(1)) .EQ. FTEM(INDF(2)) ) THEN
                       NUM(I) = REFFA( FTEM(INDF(1)))
                    END IF
                 END IF
            ELSE IF ( NBRA .EQ. 2 ) THEN
                 IF ( NBRF .EQ. 1 ) THEN
C                   +++   ARETE - ARETE - FACE    +++
                    NUM(I) = REFFA(FTEM(INDF(1)))
                 END IF
            ELSE IF ( NBRA .EQ. 3 ) THEN
C                   +++   ARETE - ARETE - ARETE   +++
                    SOMME = FTEM(1) + FTEM(2) + FTEM(3)
                    IF ( SOMME .EQ.  6 ) NUM(I) = REFFA(1)
                    IF ( SOMME .EQ.  24) NUM(I) = REFFA(4)
            ELSE IF ( NBRF .EQ. 3 ) THEN
C                   +++   FACE  - FACE  - FACE    +++
                    IF ( FTEM(1) .EQ. FTEM(2) .AND.
     +                   FTEM(2) .EQ. FTEM(3) ) THEN
                       NUM(I) = REFFA(FTEM(INDF(1)))
                    END IF
            END IF
         ELSE
C           ------   FACES QUADRANGULAIRES   ------
            IP(4)   = PROV(I4,1)
            FTEM(4) = PROV(I4,2)
            DO 32 K=1,4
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
   32       CONTINUE
C           ---   ARBRE DES CAS REALISABLES   ---
            IF (      NBRP .EQ. 1 ) THEN
               IF (   NBRA .EQ. 2   .AND.  NBRF .EQ. 1 ) THEN
C                 +++   POINT - ARETE - ARETE - FACE   +++
                  NUM(I) = REFFA(FTEM(INDF(1)))
               END IF
            ELSE IF ( NBRP .EQ. 2 ) THEN
               IF (   NBRA  .EQ. 2 ) THEN
C                 +++   POINT - POINT - ARETE - ARETE  +++
                  SOMME =      MIN(FTEM(INDA(1)),FTEM(INDA(2))) +
     +                    10 * MAX(FTEM(INDA(1)),FTEM(INDA(2)))
                  IF ( SOMME .EQ. 64 ) NUM(I) = REFFA(2)
                  IF ( SOMME .EQ. 93 ) NUM(I) = REFFA(2)
                  IF ( SOMME .EQ. 71 ) NUM(I) = REFFA(3)
                  IF ( SOMME .EQ. 54 ) NUM(I) = REFFA(3)
                  IF ( SOMME .EQ. 82 ) NUM(I) = REFFA(5)
                  IF ( SOMME .EQ. 65 ) NUM(I) = REFFA(5)
               END IF
            ELSE IF ( NBRP .EQ. 4 ) THEN
C                 +++   POINT - POINT - POINT - POINT  +++
                  SOMME = FTEM(1) + FTEM(2) + FTEM(3) + FTEM(4)
                  IF ( SOMME .EQ.  14) NUM(I) = REFFA(2)
                  IF ( SOMME .EQ.  12) NUM(I) = REFFA(3)
                  IF ( SOMME .EQ.  16) NUM(I) = REFFA(5)
            ELSE IF ( NBRA .EQ. 2 ) THEN
              IF (    NBRF .EQ. 2 ) THEN
C                 +++   ARETE - ARETE - FACE  - FACE   +++
                  IF ( FTEM(INDF(1)) .EQ. FTEM(INDF(2)) ) THEN
                     NUM(I) = REFFA( FTEM(INDF(1)) )
                  END IF
              END IF
            ELSE IF ( NBRA .EQ. 4 ) THEN
C                 +++   ARETE - ARETE - ARETE - ARETE  +++
                        IMIN = MIN(FTEM(1),FTEM(2),FTEM(3),FTEM(4))
                        IMAX = MAX(FTEM(1),FTEM(2),FTEM(3),FTEM(4))
                        IF (      IMIN .EQ. 1 ) THEN
                           IF ( IMAX .EQ. 7 ) NUM(I) = REFFA(3)
                        ELSE IF ( IMIN .EQ. 2 ) THEN
                           IF ( IMAX .EQ. 8 ) NUM(I) = REFFA(5)
                        ELSE IF ( IMIN .EQ. 3 ) THEN
                           IF ( IMAX .EQ. 9 ) NUM(I) = REFFA(2)
                        ELSE IF ( IMIN .EQ. 4 ) THEN
                           IF ( IMAX .EQ. 5 ) NUM(I) = REFFA(3)
                           IF ( IMAX .EQ. 6 ) NUM(I) = REFFA(2)
                        ELSE IF ( IMIN .EQ. 5 ) THEN
                           IF ( IMAX .EQ. 6 ) NUM(I) = REFFA(5)
                        END IF
            ELSE IF ( NBRF .EQ. 4 ) THEN
C                 +++   FACE  - FACE  - FACE  - FACE   +++
                        IF ( FTEM(1) .EQ. FTEM(2) .AND.
     +                       FTEM(2) .EQ. FTEM(3) .AND.
     +                       FTEM(3) .EQ. FTEM(4) ) THEN
                           NUM(I) = REFFA(FTEM(1))
                        END IF
            END IF
         END IF
         SOMME  = SOMME + NUM(I)
    3 CONTINUE
      IF ( SOMME .NE. 0 ) THEN
         INING = 1
         DO 30 I=1,5
            ELEM(30+I,IEL) = NUM(I)
   30    CONTINUE
      END IF
      ELEM(10,IEL) = INING
      END
