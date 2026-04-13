      SUBROUTINE FACPEN(IMAX,MATINT,INDF,ISOM,NB,FACE)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR FACE PAR PERMUTATION DE MATINT
C     ---   ( CAS DU PENTAEDRE )
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     ................................................................
      INTEGER MATINT(*),NB(12,3),ISOM(*),FACE(*)
C
      IF ( INDF .EQ. 1  ) THEN
         NB1 = NB(1,1)
         CALL FACTET(IMAX,MATINT,INDF,ISOM,NB1,FACE)
      ELSE IF ( INDF .EQ. 2 ) THEN
         NB1 = NB(1,1)
         NB2 = NB(2,1)
         CALL FACHEX(IMAX,MATINT,INDF,ISOM,NB1,NB2,FACE)
      ELSE IF ( INDF .EQ. 3 ) THEN
         NB1 = NB(1,1)
         NB2 = NB(2,1)
         CALL FACHEX(IMAX,MATINT,INDF,ISOM,NB1,NB2,FACE)
      ELSE IF ( INDF .EQ. 4) THEN
         NB1 = NB(1,1)
         CALL FACTET(IMAX,MATINT,INDF,ISOM,NB1,FACE)
      ELSE IF ( INDF .EQ. 5 ) THEN
         NB1 = NB(1,1)
         NB2 = NB(2,1)
         CALL FACHEX(IMAX,MATINT,INDF,ISOM,NB1,NB2,FACE)
      END IF
      END
