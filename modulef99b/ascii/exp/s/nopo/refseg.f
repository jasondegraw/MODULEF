      SUBROUTINE REFSEG(ELEM,IEL,PROV,REFPO,REFAR)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : AFFECTER LES REFERENCES A ELEM ( CAS DU SEGMENT )
C     ---   POUR L'ELEMENT IEL
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER ELEM(36,*),PROV(2,2),REFPO(*),REFAR(*)
      INTEGER SOMME,NUM(2)
C
C
      INING = 0
C     ------   REFERENCE DES 2 SOMMETS   ------
      SOMME = 0
      DO 1 I=1,2
         NUM(I) = 0
         IP   = PROV(I,1)
         ITEM = PROV(I,2)
         IF ( IP .EQ. 1 ) THEN
            NUM(I) = REFPO(ITEM)
         ELSE IF ( IP .EQ. 2 ) THEN
            NUM(I) = REFAR(ITEM)
         END IF
         SOMME  = SOMME + NUM(I)
    1 CONTINUE
      IF ( SOMME .NE. 0 ) THEN
         INING = 3
         DO 10 I=1,2
            ELEM(10+I,IEL) = NUM(I)
   10    CONTINUE
      END IF
      ELEM(10,IEL) = INING
      END
