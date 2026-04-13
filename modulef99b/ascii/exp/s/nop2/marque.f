      SUBROUTINE MARQUE(NE,NP,SIMP,ELEM,COOR,ANGL)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : MARQUER LE SD ( GRAPHIQUE )
C   ---
C   INPUT  : NE,NP,SIMP,ELEM,COOR,ANGL
C   OUTPUT : LE NUMERO DE SOUS-DOMAINE DES ELEMENTS AYANT UN ANGLE
C            OBTU EST MIS A -10 (EN UTILISANT TRNOXX, ON POURRA VOIR
C            CES ELEMENTS)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.L. GEORGE INRIA 1991
C   .................................................................
      INTEGER  ELEM(7,NE),SIMP(3,NE)
      REAL COOR(2,*),ANGL(3,NE),PI,PISUR2
C
      LOGICAL IN
      PI     = 3.141593
      PISUR2 = PI/2.
      IMPRE = IINFO('BAVARD')
C
      DO 10 I=1,NE
         IF ( SIMP(1,I) .LE. 0 ) GO TO 10
         CALL KALANG(COOR,SIMP(1,I),ANGL(1,I))
         IOBT = 0
         DO 1 J=1,3
            IF ( ANGL(J,I) .GE. PISUR2 ) IOBT = 1
    1    CONTINUE
         IF ( IOBT .EQ. 1 ) ELEM(1,I) = -10
   10 CONTINUE
      IF ( IMPRE .LT. 1 .AND. IMPRE .GE. 0 ) RETURN
      IN = .FALSE.
      CALL CALANG(NE,NP,COOR,SIMP,ANGL,IN,NBOBTU)
      END
