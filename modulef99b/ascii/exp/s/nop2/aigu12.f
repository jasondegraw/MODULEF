      SUBROUTINE AIGU12(NE,NEMAX,NP,NPMAX,NTRI,NBOBTU,COOR,INTERN,SIMP,
     +                  ELEM,VOIS,ANGL,IFRO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  ALGORITHME DE AIGUNO : PARTIE POINTS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,NEMAX),ELEM(7,NEMAX),VOIS(3,NEMAX),IFRO(NPMAX+1)
      REAL ANGL(3,NEMAX),COOR(2,NPMAX)
      REAL PI,PISUR2
      REAL ALPHA(6)
      INTEGER LISTE(100)
      INTEGER TOUR,IAVANC
      LOGICAL IN,INTERN(NPMAX),OBTU
C
      PI     = 3.141593
      PISUR2 = PI/2.
      TOUR   = 0
      LONMAX = 100
C
      IF ( NBOBTU .EQ. 0 ) RETURN
    2 CONTINUE
      TOUR   = TOUR + 1
      IAVANC = 0
C     -------------------------------------------------------------
C     ----------           POLYGONE PAR POINTS           ----------
C     -------------------------------------------------------------
      DO 3 I=1,NP
         IEL = IFRO(I)
         IF ( IEL .EQ. 0 ) GO TO 3
         IF ( .NOT. INTERN(I) )  GO TO 3
C        ---   LE POINT I EST INTERNE   ---
    5    CONTINUE
         LISTE(1) = IEL
         CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
         OBTU   = .FALSE.
         DO 6 J=1,LONG
            JEL = LISTE(J)
            DO 7 K=1,3
               ANG = ANGL(K,JEL)
               IF ( ANG .GE. PISUR2 ) THEN
                  OBTU = .TRUE.
               END IF
    7       CONTINUE
    6    CONTINUE
         IF(OBTU)THEN
          IF ( LONG .EQ. 3 ) THEN
            CALL AIGDET(NE,NP,LISTE,I,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IFRO,IRET,NEMAX)
            IF ( IRET .EQ. 1 ) THEN
               IAVANC = IAVANC + 1
            END IF
          ELSE IF ( LONG .EQ. 4 ) THEN
            CALL AIGQUA(NE,NP,LISTE,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IFRO,IRET,NEMAX)
            IF ( IRET .EQ. 1 ) THEN
               IAVANC = IAVANC + 1
            END IF
          ELSE IF ( LONG .GT . 4 ) THEN
            IOPT = -1
            CALL AIGMOV(NE,NP,LISTE,LONG,I,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IOPT,IRET,NEMAX)
            IF ( IRET .EQ. 1 ) THEN
               IAVANC = IAVANC + 1
            END IF
          END IF
         END IF
    3 CONTINUE
C
      IF ( TOUR .LE. 2  .AND. IAVANC .NE. 0 ) GO TO  2
      END
