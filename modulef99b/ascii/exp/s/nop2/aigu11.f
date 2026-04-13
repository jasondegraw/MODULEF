      SUBROUTINE AIGU11(NE,NEMAX,NP,NPMAX,NTRI,NBOBTU,COOR,SIMP,
     +                  ELEM,VOIS,ANGL,IFRO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  ALGORITHME DE AIGUNO : PARTIE SWAPPING D'ARETES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,NEMAX),ELEM(7,NEMAX),VOIS(3,NEMAX),IFRO(NPMAX+1)
      REAL ANGL(3,NEMAX),COOR(2,NPMAX)
      REAL PI,PISUR2,BETINI,BETA,BETA1,BETA2
      REAL ALPHA(6)
      INTEGER TOUR,ISWAP,IPOS,JPOS,IS1,IS2,IS3
      LOGICAL IN
C
      PI     = 3.141593
      PISUR2 = PI/2.
      TOUR = 0
C
      IF ( NBOBTU .EQ. 0 ) RETURN
    2 CONTINUE
      TOUR  = TOUR + 1
      ISWAP = 0
C     -------------------------------------------------------------
C     ----------           SWAPPING DES ARETES           ----------
C     -------------------------------------------------------------
      DO 3 I=1,NE  
         IF ( SIMP(1,I) .GT. 0 ) THEN
         IPOS = 0
         DO 40 J=1,3
            ALPHA(J) = ANGL(J,I)
            IF ( ALPHA(J) .GE. PISUR2 ) THEN
               IPOS = J
            END IF
   40    CONTINUE
         IF ( IPOS .EQ. 0 ) GO TO 3
C        ---  LE VOISIN PAR L'ARETE IPOS (TRAITEMENT PAR ARETE) ---
         IV = VOIS(IPOS,I)
         IF ( IV .EQ. 0 ) GO TO 3
         NSD1 = ELEM(1,I)
         NSD2 = ELEM(1,IV)
         IF ( NSD1 .NE. NSD2 ) GO TO 3
         JPOS = 0
         DO 4 J=1,3
            ALPHA(J+3) = ANGL(J,IV)
            IF ( VOIS(J,IV)  .EQ. I ) THEN
               JPOS = J
            END IF
    4    CONTINUE 
         IF ( JPOS .EQ. 0 ) GO TO  3
         BETINI = 0.
         DO 5 J=1,6
            BETINI = MAX(BETINI,ALPHA(J))
    5    CONTINUE
C        ---   EVALUER LES NOUVEAUX ANGLES : SI OK TENTER LE SWAP ---
         IF ( IPOS .EQ. 1 ) THEN
            IF ( JPOS .EQ. 1 ) THEN
               BETA1 = ALPHA(2) + ALPHA(6)
               BETA2 = ALPHA(3) + ALPHA(5)
            ELSE IF ( JPOS .EQ. 2 ) THEN
               BETA1 = ALPHA(2) + ALPHA(4)
               BETA2 = ALPHA(3) + ALPHA(6)
            ELSE IF ( JPOS .EQ. 3 ) THEN
               BETA1 = ALPHA(2) + ALPHA(5)
               BETA2 = ALPHA(3) + ALPHA(4)
            END IF
         ELSE IF ( IPOS .EQ. 2 ) THEN
            IF ( JPOS .EQ. 1 ) THEN
               BETA1 = ALPHA(3) + ALPHA(6)
               BETA2 = ALPHA(1) + ALPHA(5)
            ELSE IF ( JPOS .EQ. 2 ) THEN
               BETA1 = ALPHA(3) + ALPHA(4)
               BETA2 = ALPHA(1) + ALPHA(6)
            ELSE IF ( JPOS .EQ. 3 ) THEN
               BETA1 = ALPHA(3) + ALPHA(5)
               BETA2 = ALPHA(1) + ALPHA(4)
            END IF
         ELSE IF ( IPOS .EQ. 3 ) THEN
            IF ( JPOS .EQ. 1 ) THEN
               BETA1 = ALPHA(1) + ALPHA(6)
               BETA2 = ALPHA(2) + ALPHA(5)
            ELSE IF ( JPOS .EQ. 2 ) THEN
               BETA1 = ALPHA(1) + ALPHA(4)
               BETA2 = ALPHA(2) + ALPHA(6)
            ELSE IF ( JPOS .EQ. 3 ) THEN
               BETA1 = ALPHA(1) + ALPHA(5)
               BETA2 = ALPHA(2) + ALPHA(4)
            END IF
         END IF
         BETA = MAX(BETA1,BETA2)
         IF ( BETA .LT. BETINI ) THEN
            IS1 = SIMP(1,I)
            IS2 = SIMP(2,I)
            IS3 = SIMP(3,I)
            CALL TRISUR(COOR(1,IS1),COOR(1,IS2),COOR(1,IS3),VOL)
            EPS = VOL / 10.
            CALL AIGSWA(NE,NP,I,IV,SIMP,ELEM,VOIS,COOR,ANGL,EPS,
     +                  IFRO,IRET,NEMAX)
            IF ( IRET .EQ. 1 ) THEN
               ISWAP = ISWAP + 1
            END IF
         END IF  
         END IF
    3 CONTINUE
      IF ( TOUR .LE. 2  .AND. ISWAP .NE. 0 ) GO TO  2
      END
