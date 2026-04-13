      SUBROUTINE AIGINT(NPINIT,NPMAX,NE,IFRO,SIMP,ELEM,VOIS,INTERN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  VOIR SI LES POINTS SONT INTERNES  (TABLEAU INTERN)
C  ---      TROUVER UN ELEMENT CONTENANT LES POINTS (TABLEAU IFRO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,*),ELEM(7,*),VOIS(3,*),IFRO(*)
      LOGICAL INTERN(NPMAX)
      INTEGER P
      INTEGER LISTE(100),SUIV(3),AVAN(3)
      DATA SUIV / 2,3,1 /
      DATA AVAN / 3,1,2 /
C
      LONMAX = 100
      DO 1 I=1,NPMAX
         INTERN(I) = .TRUE.
         IFRO(I)   = 0
    1 CONTINUE
C
      DO 3 I=1,NE
         P = SIMP(1,I)
         IF ( P .LE. 0 ) GO TO 3
         DO 2 J=1,3
            P = SIMP(J,I)
            IFRO(P) = I
    2    CONTINUE
    3 CONTINUE
C
      DO 6 I=1,NPINIT
         IF ( .NOT. INTERN(I) ) GO TO 6
         IEL      = IFRO(I)
         LISTE(1) = IEL 
         IPOS = 0
         DO 7 J=1,3 
            IF ( SIMP(J,IEL) .EQ. I ) THEN
               IPOS = J
            END IF
   7     CONTINUE
         IF ( IPOS .NE. 0 ) THEN
            IF ( ELEM(IPOS+4,IEL) .NE. 0 ) THEN 
               INTERN(I) = .FALSE.
               GO TO 6
            END IF
         END IF
         NDSDE    = ELEM(1,IEL)
         CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
         DO 5 J=1,LONG
            JEL = LISTE(J)
            NDSDE1 = ELEM(1,JEL)
            IF ( NDSDE .NE. NDSDE1 ) THEN
               INTERN(I) = .FALSE.
               GO TO 6
            END IF
            IPOS = 0
            DO 4 K=1,3
               IF ( I .EQ. SIMP(K,JEL) ) THEN
                  IPOS = K
               END IF
    4       CONTINUE
            IF ( VOIS(SUIV(IPOS),JEL) .EQ. 0  .OR.
     +           VOIS(AVAN(IPOS),JEL) .EQ. 0 ) THEN
               INTERN(I) = .FALSE.
               GO TO 6
            END IF
    5   CONTINUE
    6 CONTINUE
      END
