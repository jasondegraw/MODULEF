      SUBROUTINE AIGU13(KOPT,NE,NEMAX,NP,NPMAX,NTRI,NBOBTU,COOR,
     +                  SIMP,ELEM,VOIS,ANGL,IFRO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  ALGORITHME DE AIGUNO : PARTIE INSERTION D'UN POINT
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,NEMAX),ELEM(7,NEMAX),VOIS(3,NEMAX),IFRO(NPMAX+1)
      REAL ANGL(3,NEMAX),COOR(2,NPMAX)
      REAL PI,PISUR2
      REAL ALPHA(6),ANG(15)
      INTEGER TOUR,SUIV(3),AVAN(3),LISTE(100)
      LOGICAL IN
      INTEGER IS(6,3),NREF(6,3),KOPT,NUM(4)
      INTEGER  PERM1(3),PERM2(3)
      DATA SUIV / 2,3,1 /
      DATA AVAN / 3,1,2 /
C
      PI     = 3.141593
      PISUR2 = PI/2.
      TOUR = 0
C
      IF ( NBOBTU .EQ. 0 ) RETURN
      IF ( KOPT .EQ. 0 ) THEN
         PERM1(1) = 1
         PERM1(2) = 2
         PERM1(3) = 3
         PERM2(1) = SUIV(1)
         PERM2(2) = SUIV(2)
         PERM2(3) = SUIV(3)
      ELSE IF ( KOPT .EQ. 1 ) THEN
         PERM1(1) = SUIV(1)
         PERM1(2) = SUIV(2)
         PERM1(3) = SUIV(3)
         PERM2(1) = SUIV(1)
         PERM2(2) = SUIV(2)
         PERM2(3) = SUIV(3)
      ELSE IF ( KOPT .EQ. 2 ) THEN
         PERM1(1) = AVAN(1)
         PERM1(2) = AVAN(2)
         PERM1(3) = AVAN(3)
         PERM2(1) = AVAN(1)
         PERM2(2) = AVAN(2)
         PERM2(3) = AVAN(3)
      END IF
    1 CONTINUE
      TOUR  = TOUR + 1
      IAVANC = 0
C     -------------------------------------------------------------
C     ----------           INSERTION D'UN POINT          ----------
C     -------------------------------------------------------------
      NEN = NE
      DO 34 I=1,NE
         IPOS = 0
         DO 2 J=1,3
            ALPHA(J) = ANGL(J,I)
            IF ( ALPHA(J) .GE. PISUR2 ) THEN
               IPOS = J
            END IF
    2    CONTINUE
         IF ( IPOS .EQ. 0 ) GO TO 34
C        ---  LE VOISIN PAR L'ARETE IPOS  ---
         IV = VOIS(IPOS,I)
         IF ( IV .EQ. 0 ) GO TO 34
         NSD1 = ELEM(1,I)
         NSD2 = ELEM(1,IV)
         IF ( NSD1 .NE. NSD2 ) GO TO 34
         JPOS = 0
         KPOS = 0
         BETA = 0.
         DO 3 J=1,3
            ALPHA(J+3) = ANGL(J,IV)
            BETA = MAX(BETA,ALPHA(J+3))
            IF ( BETA .EQ. ALPHA(J+3) ) THEN
               KPOS = J
            END IF
            IF ( VOIS(J,IV)  .EQ. I ) THEN
               JPOS = J
            END IF
    3    CONTINUE
         IF ( JPOS .EQ. 0  .OR. KPOS .EQ. 0 ) GO TO 34
C        ---   LE TROISIEME ELEMENT    ---
         KPOS = PERM1(KPOS)
         IC = 1
    4    CONTINUE
         KV = VOIS(KPOS,IV) 
         IF(KV.GT.0.AND. ELEM(1,KV) .NE. NSD1 )THEN
            KPOS = PERM2(KPOS)
            IC = IC + 1
            IF ( IC .EQ. 4 ) THEN
               GO TO 34
            END IF
            GO TO 4
         ENDIF
         IF ( KV .EQ. 0  .OR. KV .EQ. I)THEN
            KPOS = PERM2(KPOS)
            IC = IC + 1
            IF ( IC .EQ. 4 ) THEN
               GO TO 34
            END IF
            GO TO 4
         END IF
C        ---   ELEMENT 1 : I
C              ELEMENT 2 : IV VU VIA IPOS DE I, VOYANT I VIA JPOS
C              ELEMENT 3 : KV VU VIA KPOS DE IV
         KPOS = 0
         LPOS = 0
         DO 5 J=1,3
            IF ( VOIS(J,IV) .EQ. KV ) THEN
               KPOS = J
            END IF
            IF ( VOIS(J,KV) .EQ. IV ) THEN
               LPOS = J
            END IF
    5    CONTINUE
         IF ( KPOS .EQ. 0 .OR. LPOS .EQ. 0 ) GO TO 34
C        ---   ENUMERATION DES SOMMETS ET VOISINAGES INTERNES:
         DO 6 J=1,3
            IS(J,1)   =  SIMP(J,I)
            IS(J,2)   =  SIMP(J,IV)
            IS(J,3)   =  SIMP(J,KV)
            IS(J+3,1) =  VOIS(J,I)
            IS(J+3,2) =  VOIS(J,IV)
            IS(J+3,3) =  VOIS(J,KV)
            NREF(J,1)   =  ELEM(1+J,I)
            NREF(J,2)   =  ELEM(1+J,IV)
            NREF(J,3)   =  ELEM(1+J,KV)
            NREF(J+3,1) =  ELEM(4+J,I)
            NREF(J+3,2) =  ELEM(4+J,IV)
            NREF(J+3,3) =  ELEM(4+J,KV)
    6    CONTINUE
         NBINIT = 0
C         CALL KALANG(COOR,IS(1,1),ANG(1))
C         CALL KALANG(COOR,IS(1,2),ANG(4))
C         CALL KALANG(COOR,IS(1,3),ANG(7))
C         DO 7 K=1,9
          DO 7 K=1,3
            ANG(1) = ANGL(K,I)
            IF ( ANG(1) .GE. PISUR2 ) NBINIT = NBINIT + 1
            ANG(1) = ANGL(K,IV)
            IF ( ANG(1) .GE. PISUR2 ) NBINIT = NBINIT + 1
            ANG(1) = ANGL(K,KV)
            IF ( ANG(1) .GE. PISUR2 ) NBINIT = NBINIT + 1
    7    CONTINUE
         IF ( NBINIT .EQ. 0 ) GO TO 34
         IOPT = NBINIT
         NP = NP + 1
         LISTE(1) = I
         LISTE(2) = IV
         LISTE(3) = KV
         LISTE(4) = NEN + 1
         LISTE(5) = NEN + 2
         ELEM(1,LISTE(4)) = ELEM(1,I)
         ELEM(1,LISTE(5)) = ELEM(1,I)
C        --------------------------------------------------
C        ---          IL Y A 2 CAS SEULEMENT            ---
C        --------------------------------------------------
         IF ( IS(SUIV(IPOS),1) .EQ. IS(KPOS,2) ) THEN
C        ---   CREATION DU POINT :
         NUM(1) = IS(SUIV(IPOS),1)
         NUM(2) = IS(AVAN(IPOS),1)
         NUM(3) = IS(JPOS,2)
         NUM(4) = IS(SUIV(JPOS),2)
         DO 8 J=1,2
            COOR(J,NP) =  0.
    8    CONTINUE
         DO 9 K=1,4
            DO 9 J=1,2
               COOR(J,NP) =  COOR(J,NP) + COOR(J,NUM(K))
    9    CONTINUE
         DO 10 J=1,2
            COOR(J,NP) =  0.25 * COOR(J,NP)
   10    CONTINUE
         IEL = LISTE(1)
         SIMP(1,IEL) =  IS(IPOS,1)
         SIMP(2,IEL) =  IS(SUIV(IPOS),1)
         SIMP(3,IEL) =  NP
C         CALL KALANG(COOR,SIMP(1,IEL),ANG(1))
         IEL = LISTE(2)
         SIMP(1,IEL) =  IS(AVAN(JPOS),2)
         SIMP(2,IEL) =  IS(JPOS,2)
         SIMP(3,IEL) =  NP
C         CALL KALANG(COOR,SIMP(1,IEL),ANG(4))
         IEL = LISTE(3)
         SIMP(1,IEL) =  IS(AVAN(LPOS),3)
         SIMP(2,IEL) =  IS(LPOS,3)
         SIMP(3,IEL) =  NP
C         CALL KALANG(COOR,SIMP(1,IEL),ANG(7))
         IEL = LISTE(4)
         SIMP(1,IEL) =  IS(LPOS,3)
         SIMP(2,IEL) =  IS(SUIV(LPOS),3)
         SIMP(3,IEL) =  NP
C         CALL KALANG(COOR,SIMP(1,IEL),ANG(10))
         IEL = LISTE(5)
         SIMP(1,IEL) =  IS(AVAN(IPOS),1)
         SIMP(2,IEL) =  IS(IPOS,1)
         SIMP(3,IEL) =  NP
C         CALL KALANG(COOR,SIMP(1,IEL),ANG(13))
C
         LONG = 5
         CALL AIGMOV(NE,NP,LISTE,LONG,NP,SIMP,ELEM,VOIS,COOR,ANGL,
     +                     IOPT,IRET,NEMAX)
C
         IF ( IRET .EQ. 0 ) THEN
            NP = NP - 1
            DO  11 J=1,3
                SIMP(J,I)   = IS(J,1)
                SIMP(J,IV)  = IS(J,2)
                SIMP(J,KV)  = IS(J,3)
   11       CONTINUE
            CALL KALANG(COOR,SIMP(1,I),ANGL(1,I))
            CALL KALANG(COOR,SIMP(1,IV),ANGL(1,IV))
            CALL KALANG(COOR,SIMP(1,KV),ANGL(1,KV))
            GO TO 34
         END IF
         DO 13 K=1,5
            IEL = LISTE(K)
            DO 12 J=1,3
               IP = SIMP(J,IEL)
               IFRO(IP) = IEL
   12       CONTINUE
   13    CONTINUE
         IEL = LISTE(1)
         VOIS(1,IEL) = LISTE(2)
         VOIS(2,IEL) = LISTE(5)
         IEL = LISTE(2)
         VOIS(1,IEL) = LISTE(3)
         VOIS(2,IEL) = LISTE(1)
         IEL = LISTE(3)
         VOIS(1,IEL) = LISTE(4)
         VOIS(2,IEL) = LISTE(2)
         IEL = LISTE(4)
         VOIS(1,IEL) = LISTE(5)
         VOIS(2,IEL) = LISTE(3)
         IEL = LISTE(5)
         VOIS(1,IEL) = LISTE(1)
         VOIS(2,IEL) = LISTE(4)
C        ---   LES VOISINAGES EXTERNES:
         IEL = IS(AVAN(IPOS)+3,1)
         VOIS(3,LISTE(1)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 14 J=1,3
               IF ( VOIS(J,IEL) .EQ. I ) VOIS(J,IEL) = LISTE(1)
   14       CONTINUE
         END IF
         IEL = IS(SUIV(JPOS)+3,2)
         VOIS(3,LISTE(2)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 15 J=1,3
               IF ( VOIS(J,IEL) .EQ. IV ) VOIS(J,IEL) = LISTE(2)
   15       CONTINUE
         END IF
         IEL = IS(SUIV(LPOS)+3,3)
         VOIS(3,LISTE(3)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 16 J=1,3
               IF ( VOIS(J,IEL) .EQ. KV ) VOIS(J,IEL) = LISTE(3)
   16       CONTINUE
         END IF
         IEL = IS(AVAN(LPOS)+3,3)
         VOIS(3,LISTE(4)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 17 J=1,3
               IF ( VOIS(J,IEL) .EQ. KV ) VOIS(J,IEL) = LISTE(4)
   17       CONTINUE
         END IF
         IEL = IS(SUIV(IPOS)+3,1)
         VOIS(3,LISTE(5)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 18 J=1,3
               IF ( VOIS(J,IEL) .EQ. I ) VOIS(J,IEL) = LISTE(5)
   18       CONTINUE
         END IF
C        ---   LES REFERENCES :
         DO 19 K=1,5
            DO 19 J=1,7
               ELEM(J,LISTE(K)) = 0
   19    CONTINUE
         DO 20 K=1,5
            IEL = LISTE(K)
            ELEM(1,IEL) = NSD1
C           ---   ARETES :
            ELEM(2,IEL) = 0
            ELEM(3,IEL) = 0
C           ---   POINTS :
            ELEM(7,IEL) = 0
   20    CONTINUE
         IEL = LISTE(1)
         ELEM(4,IEL) = NREF(AVAN(IPOS),1)
         ELEM(5,IEL) = NREF(3+IPOS,1)
         ELEM(6,IEL) = NREF(3+SUIV(IPOS),1)
         IEL = LISTE(2)
         ELEM(4,IEL) = NREF(SUIV(JPOS),2)
         ELEM(5,IEL) = NREF(3+AVAN(JPOS),2)
         ELEM(6,IEL) = NREF(3+JPOS,2)
         IEL = LISTE(3)
         ELEM(4,IEL) = NREF(SUIV(LPOS),3)
         ELEM(5,IEL) = NREF(3+AVAN(LPOS),3)
         ELEM(6,IEL) = NREF(3+LPOS,3)
         IEL = LISTE(4)
         ELEM(4,IEL) = NREF(AVAN(LPOS),3)
         ELEM(5,IEL) = NREF(3+LPOS,3)
         ELEM(6,IEL) = NREF(3+SUIV(LPOS),3)
         IEL = LISTE(5)
         ELEM(4,IEL) = NREF(SUIV(IPOS),1)
         ELEM(5,IEL) = NREF(3+AVAN(IPOS),1)
         ELEM(6,IEL) = NREF(3+IPOS,1)
         ELSE
C        -----------------------------------------------
C        ---             DEUXIEME CAS                ---
C        -----------------------------------------------
C        ---   CREATION DU POINT :
         NUM(1) = IS(SUIV(IPOS),1)
         NUM(2) = IS(AVAN(IPOS),1)
         NUM(3) = IS(JPOS,2)
         NUM(4) = IS(AVAN(JPOS),2)
         DO 21 J=1,2
            COOR(J,NP) =  0.
   21    CONTINUE
         DO 22 K=1,4
            DO 22 J=1,2
               COOR(J,NP) =  COOR(J,NP) + COOR(J,NUM(K))
   22    CONTINUE
         DO 23 J=1,2
            COOR(J,NP) =  0.25 * COOR(J,NP)
   23    CONTINUE
         IEL = LISTE(1)
         SIMP(1,IEL) =  IS(IPOS,1)
         SIMP(2,IEL) =  IS(SUIV(IPOS),1)
         SIMP(3,IEL) =  NP
         CALL KALANG(COOR,SIMP(1,IEL),ANG(1))
         IEL = LISTE(2)
         SIMP(1,IEL) =  IS(AVAN(LPOS),3)
         SIMP(2,IEL) =  IS(LPOS,3)
         SIMP(3,IEL) =  NP
         CALL KALANG(COOR,SIMP(1,IEL),ANG(4))
         IEL = LISTE(3)
         SIMP(1,IEL) =  IS(LPOS,3)
         SIMP(2,IEL) =  IS(SUIV(LPOS),3)
         SIMP(3,IEL) =  NP
         CALL KALANG(COOR,SIMP(1,IEL),ANG(7))
         IEL = LISTE(4)
         SIMP(1,IEL) =  IS(JPOS,2)
         SIMP(2,IEL) =  IS(SUIV(JPOS),2)
         SIMP(3,IEL) =  NP
         CALL KALANG(COOR,SIMP(1,IEL),ANG(10))
         IEL = LISTE(5)
         SIMP(1,IEL) =  IS(AVAN(IPOS),1)
         SIMP(2,IEL) =  IS(IPOS,1)
         SIMP(3,IEL) =  NP
         CALL KALANG(COOR,SIMP(1,IEL),ANG(13))
C
         LONG = 5
         CALL AIGMOV(NE,NP,LISTE,LONG,NP,SIMP,ELEM,VOIS,COOR,ANGL,
     +                     IOPT,IRET,NEMAX)
C
         IF ( IRET .EQ. 0 ) THEN
            NP = NP - 1
            DO  24 J=1,3
                SIMP(J,I)   = IS(J,1)
                SIMP(J,IV)  = IS(J,2)
                SIMP(J,KV)  = IS(J,3)
   24       CONTINUE
            CALL KALANG(COOR,SIMP(1,I),ANGL(1,I))
            CALL KALANG(COOR,SIMP(1,IV),ANGL(1,IV))
            CALL KALANG(COOR,SIMP(1,KV),ANGL(1,KV))
            GO TO 34
         END IF
         DO 26 K=1,5
            IEL = LISTE(K)
            DO 25 J=1,3
               IP = SIMP(J,IEL)
               IFRO(IP) = IEL
   25       CONTINUE
   26    CONTINUE
         IEL = LISTE(1)
         VOIS(1,IEL) = LISTE(2)
         VOIS(2,IEL) = LISTE(5)
         IEL = LISTE(2)
         VOIS(1,IEL) = LISTE(3)
         VOIS(2,IEL) = LISTE(1)
         IEL = LISTE(3)
         VOIS(1,IEL) = LISTE(4)
         VOIS(2,IEL) = LISTE(2)
         IEL = LISTE(4)
         VOIS(1,IEL) = LISTE(5)
         VOIS(2,IEL) = LISTE(3)
         IEL = LISTE(5)
         VOIS(1,IEL) = LISTE(1)
         VOIS(2,IEL) = LISTE(4)
C        ---   LES VOISINAGES EXTERNES:
         IEL = IS(AVAN(IPOS)+3,1)
         VOIS(3,LISTE(1)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 27 J=1,3
               IF ( VOIS(J,IEL) .EQ. I ) VOIS(J,IEL) = LISTE(1)
   27       CONTINUE
         END IF
         IEL = IS(SUIV(LPOS)+3,3)
         VOIS(3,LISTE(2)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 28 J=1,3
               IF ( VOIS(J,IEL) .EQ. KV ) VOIS(J,IEL) = LISTE(2)
   28       CONTINUE
         END IF
         IEL = IS(AVAN(LPOS)+3,3)
         VOIS(3,LISTE(3)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 29 J=1,3
               IF ( VOIS(J,IEL) .EQ. KV ) VOIS(J,IEL) = LISTE(3)
   29       CONTINUE
         END IF
         IEL = IS(AVAN(JPOS)+3,2)
         VOIS(3,LISTE(4)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 30 J=1,3
               IF ( VOIS(J,IEL) .EQ. KV ) VOIS(J,IEL) = LISTE(4)
   30       CONTINUE
         END IF
         IEL = IS(SUIV(IPOS)+3,1)
         VOIS(3,LISTE(5)) = IEL
         IF ( IEL .NE. 0 ) THEN
            DO 31 J=1,3
               IF ( VOIS(J,IEL) .EQ. I ) VOIS(J,IEL) = LISTE(5)
   31       CONTINUE
         END IF
C        ---   LES REFERENCES :
         DO 32 K=1,5
            DO 32 J=1,7
               ELEM(J,LISTE(K)) = 0
   32    CONTINUE
         DO 33 K=1,5
            IEL = LISTE(K)
            ELEM(1,IEL) = NSD1
C           ---   ARETES :
            ELEM(2,IEL) = 0
            ELEM(3,IEL) = 0
C           ---   POINTS :
            ELEM(7,IEL) = 0
   33    CONTINUE
         IEL = LISTE(1)
         ELEM(4,IEL) = NREF(AVAN(IPOS),1)
         ELEM(5,IEL) = NREF(3+IPOS,1)
         ELEM(6,IEL) = NREF(3+SUIV(IPOS),1)
         IEL = LISTE(2)
         ELEM(4,IEL) = NREF(SUIV(LPOS),3)
         ELEM(5,IEL) = NREF(3+AVAN(LPOS),3)
         ELEM(6,IEL) = NREF(3+LPOS,3)
         IEL = LISTE(3)
         ELEM(4,IEL) = NREF(AVAN(LPOS),3)
         ELEM(5,IEL) = NREF(3+LPOS,3)
         ELEM(6,IEL) = NREF(3+SUIV(LPOS),3)
         IEL = LISTE(4)
         ELEM(4,IEL) = NREF(AVAN(JPOS),2)
         ELEM(5,IEL) = NREF(3+JPOS,2)
         ELEM(6,IEL) = NREF(3+SUIV(JPOS),2)
         IEL = LISTE(5)
         ELEM(4,IEL) = NREF(SUIV(IPOS),1)
         ELEM(5,IEL) = NREF(3+AVAN(IPOS),1)
         ELEM(6,IEL) = NREF(3+IPOS,1)
         END IF
C
         NEN = NEN + 2
   34 CONTINUE
      NE = NEN
C
      IF ( TOUR .LE. 2  .AND. IAVANC .NE. 0 ) GO TO  1
      END
