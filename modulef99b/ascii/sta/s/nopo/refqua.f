      SUBROUTINE REFQUA(ELEM,IEL,PROV,REFPO,REFAR,REFFA)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : AFFECTER LES REFERENCES A ELEM ( CAS DU QUADRANGLE )
C     ---   POUR L'ELEMENT IEL
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER ELEM(36,*),PROV(4,2),REFPO(*),REFAR(*),REFFA(*)
      INTEGER SOMME,NUM(4)
      INTEGER NARQUA(8)
C
      DATA NARQUA / 1,2, 2,3, 3,4, 4,1 /
C
      INING = 0
C     ------   REFERENCE DES 4 SOMMETS   ------
      SOMME = 0
      DO 1 I=1,4
         NUM(I) = 0
         IP   = PROV(I,1)
         ITEM = PROV(I,2)
         IF ( IP .EQ. 1 ) THEN
            NUM(I) = REFPO(ITEM)
         ELSE IF ( IP .EQ. 2 ) THEN
            NUM(I) = REFAR(ITEM)
         ELSE IF ( IP .EQ. 3 ) THEN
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
C     ------   REFERENCE DES 4 ARETES   ------
      SOMME = 0
      DO 2 I=1,4
         NUM(I) = 0
         I1   = NARQUA(2*(I-1) + 1 )
         I2   = NARQUA(2*(I-1) + 2 )
         IP1   = PROV(I1,1)
         IP2   = PROV(I2,1)
         ITEM1 = PROV(I1,2)
         ITEM2 = PROV(I2,2)
         IF (       IP1 .EQ. 1 ) THEN
            IF (    IP2 .EQ. 1 ) THEN
C              +++   POINT POINT   +++
               ICODE = MIN(ITEM1,ITEM2) + 5 * MAX(ITEM1,ITEM2)
               IF ( ICODE .EQ. 12 ) NUM(I) = REFAR(1)
               IF ( ICODE .EQ. 17 ) NUM(I) = REFAR(2)
               IF ( ICODE .EQ. 23 ) NUM(I) = REFAR(3)
               IF ( ICODE .EQ. 21 ) NUM(I) = REFAR(4)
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
                  NUM(I) = REFFA(1)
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
         DO 20 I=1,4
            ELEM(18+I,IEL) = NUM(I)
   20    CONTINUE
      END IF
      ELEM(10,IEL) = INING
      END
