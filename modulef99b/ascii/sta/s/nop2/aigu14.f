      SUBROUTINE AIGU14(NE,NEMAX,NP,NPMAX,NTRI,NBOBTU,COOR,INTERN,SIMP,
     +                  ELEM,VOIS,ANGL,IFRO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  ALGORITHME DE AIGUNO : PARTIE POINTS
C  ---      BOUGER SUR ARETE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,NEMAX),ELEM(7,NEMAX),VOIS(3,NEMAX),IFRO(NPMAX+1)
      REAL ANGL(3,NEMAX),COOR(2,NPMAX)
      REAL PI,PISUR2
      REAL ALPHA(6)
      INTEGER LISTE(100),LISTE2(100)
      INTEGER TOUR
      LOGICAL IN,INTERN(*),OBTU
      INTEGER SUIV(3),AVAN(3)
      DATA SUIV / 2,3,1 /
      DATA AVAN / 3,1,2 /
C
      PI     = 3.141593
      PISUR2 = PI/2.
      TOUR   = 0
      LONMAX = 100
C
      IF ( NBOBTU .EQ. 0 ) RETURN
    1 CONTINUE
      TOUR   = TOUR + 1
      IAVANC = 0
C     -------------------------------------------------------------
C     ----------           POLYGONE PAR POINTS           ----------
C     -------------------------------------------------------------
      DO 15 I=1,NP
         IEL = IFRO(I)
         IF ( IEL .EQ. 0 ) GO TO 15
         LISTE(1) = IEL
         CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
         OBTU   = .FALSE.
         NBOBT  = 0
         NBINI  = 0
         IPOS   = 0
         BETINI = 0.
         DO 3 J=1,LONG
            JEL = LISTE(J)
            DO 2 K=1,3
               ANG = ANGL(K,JEL)
               IF ( ANG .GE. PISUR2 ) THEN
                  BETINI = MAX(BETINI,ANG)
                  OBTU = .TRUE.
                  NBOBT = JEL
                  NBINI = NBINI + 1
                  IPOS  = K
               END IF
    2       CONTINUE
    3    CONTINUE
         IF ( .NOT. OBTU ) GO TO 15
C        --- LE POINT VOYANT I EST A BOUGER SUR UNE ARETE DE JEL ---
           JEL  = NBOBT
           JPOS = SUIV(IPOS)
           IP = SIMP(JPOS,JEL)
           IF ( .NOT. INTERN(IP) ) THEN
              JPOS = AVAN(IPOS)
              IP = SIMP(JPOS,JEL)
              IF ( .NOT. INTERN(IP) ) GO TO 15
           END IF
C          ---   ON PEUT BOUGER IP   ---
           IF ( JPOS .EQ. AVAN(IPOS) ) THEN
              I1 =  SIMP(SUIV(IPOS),JEL)
              I2 =  SIMP(JPOS,JEL)
           ELSE
              I1 =  SIMP(AVAN(IPOS),JEL)
              I2 =  SIMP(JPOS,JEL)
           END IF
           DIFF1 = COOR(1,I1) - COOR(1,I2)
           DIFF2 = COOR(2,I1) - COOR(2,I2)
           C1 = COOR(1,IP)
           C2 = COOR(2,IP)
           COOR(1,IP) = COOR(1,IP) + DIFF1 / 20.
           COOR(2,IP) = COOR(2,IP) + DIFF2 / 20.
           CM1 = COOR(1,IP)
           CM2 = COOR(2,IP)
C
           NBFIN = 0
           BETA = 0.
           DO 5 J=1,LONG
              IEL = LISTE(J)
              CALL KALANG(COOR,SIMP(1,IEL),ALPHA)
              DO 4 K=1,3
                 BETA = MAX(BETA,ALPHA(K))
                 IF ( ALPHA(K) .GE. PISUR2 ) THEN
                    NBFIN = NBFIN + 1
                 END IF
    4         CONTINUE
    5      CONTINUE
C          ---   BILAN    ---
           IEL = IFRO(IP)
           LISTE2(1) = IEL
           CALL TASPOI(SIMP,NE,VOIS,IP,LISTE2,LONG2,LONMAX)
           DO 8 J=1,LONG2
              JEL = LISTE2(J)
              DO 6 K=1,LONG
                 IF ( JEL  .EQ. LISTE(K) ) THEN
                    LISTE2(J) = 0
                    GO TO 8
                 END IF
    6         CONTINUE
              DO 7 K=1,3
                 IF ( ANGL(K,JEL) .GE. PISUR2 ) THEN
                    BETINI = MAX(BETINI,ANGL(K,JEL))
                    NBINI = NBINI + 1
                 END IF
    7         CONTINUE
    8      CONTINUE
           COOR(1,IP) = CM1
           COOR(2,IP) = CM2
           DO 10 J=1,LONG2
              JEL = LISTE2(J)
              IF ( JEL .EQ. 0 ) GO TO 10
              CALL KALANG(COOR,SIMP(1,JEL),ALPHA(4))
              DO 9 K=1,3
                 IF ( ALPHA(3+K) .GE. PISUR2 ) THEN
                    BETA = MAX(BETA,ALPHA(3+K))
                    NBFIN = NBFIN + 1
                 END IF
    9         CONTINUE
   10      CONTINUE
           IF ( NBINI .GT.  NBFIN ) THEN
              COOR(1,IP) = CM1
              COOR(2,IP) = CM2
              IAVANC = 1
              GO TO 11
           ELSE
              COOR(1,IP) = C1
              COOR(2,IP) = C2
           END IF
           IF ( NBINI .EQ. NBFIN  .AND. BETINI .GT.  BETA ) THEN
              COOR(1,IP) = CM1
              COOR(2,IP) = CM2
              IAVANC = 1
              GO TO 11
           END IF
           GO TO 15

   11      CONTINUE
           DO 12 K=1,LONG
              JEL = LISTE(K)
              CALL KALANG(COOR,SIMP(1,JEL),ANGL(1,JEL))
   12      CONTINUE
           DO 14 K=1,LONG2
              JEL = LISTE2(K)
              IF ( JEL .EQ. 0 ) GO TO 13
              CALL KALANG(COOR,SIMP(1,JEL),ANGL(1,JEL))
   13         CONTINUE
   14      CONTINUE
C
   15 CONTINUE
C
      IF ( TOUR .LE. 2  .AND. IAVANC .NE. 0 ) GO TO  1
      END
