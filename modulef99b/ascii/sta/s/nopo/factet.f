      SUBROUTINE FACTET(IMAX,MATINT,INDF,ISOM,NB,FACE)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR FACE PAR PERMUTATION DE MATINT
C     ---   ( CAS DU TETRAEDRE )
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     ................................................................
      INTEGER MATINT(*),ISOM(*),FACE(*)
C
      NB1 = NB
C     ---   TROUVER LE CAS DE PERMUTATION   ---
      ICAS = 0
      IF ( ISOM(1) .LT. ISOM(2)  .AND. ISOM(2) .LT. ISOM(3) ) THEN
         ICAS = 1
      ELSE IF ( ISOM(1) .LT. ISOM(3)  .AND. ISOM(3) .LT. ISOM(2) ) THEN
         ICAS = 2
      ELSE IF ( ISOM(2) .LT. ISOM(1)  .AND. ISOM(1) .LT. ISOM(3) ) THEN
         ICAS = 3
      ELSE IF ( ISOM(3) .LT. ISOM(1)  .AND. ISOM(1) .LT. ISOM(2) ) THEN
         ICAS = 4
      ELSE IF ( ISOM(2) .LT. ISOM(3)  .AND. ISOM(3) .LT. ISOM(1) ) THEN
         ICAS = 5
      ELSE IF ( ISOM(3) .LT. ISOM(2)  .AND. ISOM(2) .LT. ISOM(1) ) THEN
         ICAS = 6
      END IF
C     -----------------------------------------------------------------
C      1 : IDENTITE
C      2 : TRANSPOSITION
C      3 : INVERSION LIGNE
C      4 : TRANSPOSITION + INVERSION COLONNE
C      5 : DIAGONALE MONTANTE
C      6 : DIAGONALE DESCENDANTE
C     -----------------------------------------------------------------
      LONG = NB1 * ( NB1 - 1 ) / 2
      NB1  = NB1 - 1
      IF ( ICAS .EQ. 1 ) THEN
         DO 1 K=1,LONG
CC               FACE( IMAX*(K-1+1) + INDF ) = MATINT(K)
               FACE( IMAX*K + INDF ) = MATINT(K)
    1    CONTINUE
      ELSE IF ( ICAS .EQ. 2 ) THEN
         K = 1
         DO 2 I=1,NB1
            KK = I
            DO 2 J=1,NB1-I+1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK + NB1 - J + 1
    2    CONTINUE
      ELSE IF ( ICAS .EQ. 3 ) THEN
         K   = 1
         NB2 = 0
         DO 30 I=1,NB1
            KK  = NB1 + NB2
            DO 3 J=1,NB1-I+1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - 1
    3       CONTINUE
            NB2 = NB2 + NB1 - I
   30    CONTINUE
      ELSE IF ( ICAS .EQ. 4 ) THEN
         K   = 1
         NB2 = 0
         DO 40 I=1,NB1
            KK = NB1 - NB2
            DO 4 J=1,NB1-I+1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK + NB1 - J
    4       CONTINUE
            NB2 = NB2 + 1
   40    CONTINUE
      ELSE IF ( ICAS .EQ. 5 ) THEN
         K   = 1
         NB2 = 0
         DO 50 I=1,NB1
            KK = LONG - NB2
            DO 5 J=1,NB1-I+1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - ( I + J )
    5       CONTINUE
            NB2 = NB2 + I
   50    CONTINUE
      ELSE IF ( ICAS .EQ. 6 ) THEN
         K   = 1
         NB2 = 0
         DO 60 I=1,NB1
            KK = LONG - NB2
            DO 6 J=1,NB1-I+1
               FACE( IMAX*K + INDF ) = MATINT(KK)
               K  = K + 1
               KK = KK - J - I + 1
    6       CONTINUE
            NB2 = NB2 + I + 1
   60    CONTINUE
      END IF
      END
