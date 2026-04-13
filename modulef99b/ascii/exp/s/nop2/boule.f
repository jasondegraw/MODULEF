      SUBROUTINE BOULE(NE,DEPART,IAS,VOIS,SIMP,IER)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CHERCHER UN ELEMENT DE DEPART
C     ---
C     OUT : IER = 1 RIEN NE MARCHE, 0 OK
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE INRIA  1991
C     ...............................................................
      INTEGER SIMP(3,*),VOIS(3,*),DEPART,IAS
C
      IER = 1
      IF ( DEPART .NE. 0 ) THEN
         DO  1 I=1,3
            IF ( SIMP(I,DEPART) .EQ. IAS ) THEN
               IER = 0
               RETURN
            END IF
    1    CONTINUE
      END IF
      DO 3 I=1,NE
         DO 2 J=1,3
            IF ( SIMP(J,I) .EQ. IAS ) THEN
               DEPART = I
               IER = 0
               RETURN
            END IF
    2     CONTINUE
    3 CONTINUE
      CALL ARRET(2)
      END
