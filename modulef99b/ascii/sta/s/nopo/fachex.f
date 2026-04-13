      SUBROUTINE FACHEX(IMAX,MATINT,INDF,ISOM,NB1,NB2,FACE)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR FACE PAR PERMUTATION DE MATINT
C     ---   ( CAS DE L'HEXAEDRE )
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     ................................................................
      INTEGER MATINT(*),ISOM(*),FACE(*)
      INTEGER PREV,NEXT
C     ---   TROUVER LE CAS DE PERMUTATION   ---
      ICAS = 0
      IPOS = 0
      NEXT = 0
      PREV = 0
      IPET = ISOM(1)
      DO 1 I=1,4
         IF ( ISOM(I) .LE. IPET ) THEN
            IPET = ISOM(I)
            IPOS = I
            NEXT = I + 1
            PREV = I - 1
         END IF
    1 CONTINUE
      IF ( NEXT .EQ. 5 ) NEXT = 1
      IF ( PREV .EQ. 0 ) PREV = 4
      IF ( ISOM(NEXT) .LT. ISOM(PREV) ) THEN
         JPOS = 1
      ELSE
         JPOS = - 1
      END IF
C     ---   IPOS EST LA POSITION DU PLUS PETIT            ---
C     ---   JPOS EST CELLE DU POINT LE PLUS PETIT SUIVANT ---
      IF ( JPOS .EQ. 1 ) THEN
         IF ( IPOS .EQ. 1 ) THEN
            ICAS =  1
         ELSE IF ( IPOS .EQ. 2 ) THEN
            ICAS =  3
         ELSE IF ( IPOS .EQ. 3 ) THEN
            ICAS =  5
         ELSE IF ( IPOS .EQ. 4 ) THEN
            ICAS =  7
         END IF
      ELSE IF ( JPOS .EQ. - 1 ) THEN
         IF ( IPOS .EQ. 1 ) THEN
            ICAS =  2
         ELSE IF ( IPOS .EQ. 2 ) THEN
            ICAS =  4
         ELSE IF ( IPOS .EQ. 3 ) THEN
            ICAS =  6
         ELSE IF ( IPOS .EQ. 4 ) THEN
            ICAS =  8
         END IF
      END IF
C     -----------------------------------------------------------------
C      1 : IDENTITE
C      2 : TRANSPOSITION
C      3 : TRANSPOSITION INVERSEE TYPE 1
C      4 : INVERSION
C      5 : INVERSION LIGNE INVERSEE
C      6 : TRANSPOSITION INVERSEE TYPE 2
C      7 : TRANSPOSITION INVERSEE TYPE 3
C      8 : INVERSION LIGNE
C     -----------------------------------------------------------------
      LONG = NB1 * NB2
      IF ( ICAS .EQ. 1 ) THEN
         DO 10 K=1,LONG
CC               FACE( IMAX*(K-1+1) + INDF ) = MATINT(K)
               FACE( IMAX*K + INDF ) = MATINT(K)
   10    CONTINUE
      ELSE IF ( ICAS .EQ. 2 ) THEN
         K  = 1
         DO 2 I=1,NB2
            KK = I
            DO 21 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK + NB2
   21       CONTINUE
    2    CONTINUE
      ELSE IF ( ICAS .EQ. 3 ) THEN
         K   = 1
         KK0 = LONG - NB2 + 1
         DO 3 I=1,NB2
            KK = KK0
            DO 31 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - NB2
   31       CONTINUE
            KK0 = KK0 + 1
    3    CONTINUE
      ELSE IF ( ICAS .EQ. 4 ) THEN
         K  = 1
         DO 4 I=1,NB2
            KK = I * NB1
            DO 41 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - 1
   41       CONTINUE
    4    CONTINUE
      ELSE IF ( ICAS .EQ. 5 ) THEN
         K  = 1
         KK = LONG
         DO 5 I=1,NB2
            DO 51 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - 1
   51       CONTINUE
    5    CONTINUE
      ELSE IF ( ICAS .EQ. 6 ) THEN
         K   = 1
         DO 6 I=1,NB2
            KK = LONG - I + 1
            DO 61 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - NB2
   61       CONTINUE
    6    CONTINUE
      ELSE IF ( ICAS .EQ. 7 ) THEN
         K   = 1
         DO 7 I=1,NB2
            KK = NB2 - I + 1
            DO 71 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK + NB2
   71       CONTINUE
    7    CONTINUE
      ELSE IF ( ICAS .EQ. 8 ) THEN
         K   = 1
         DO 8 I=1,NB2
            KK = LONG - I * NB1 + 1
            DO 81 J=1,NB1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK + 1
   81       CONTINUE
    8    CONTINUE
      END IF
      END
