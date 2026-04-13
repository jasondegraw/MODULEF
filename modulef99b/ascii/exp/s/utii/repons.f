      SUBROUTINE REPONS(IIN,IOUT,ISORT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  OUI OU NON ? THAT IS THE QUESTION
C   ---
C  ....................................................................
      LOGICAL IOUT,ISORT
      CHARACTER*4 IIN
  100 FORMAT(' %% ERREUR REPONS : REPONSE NON CONFORME : ',A)
  200 FORMAT(' %% ERROR REPONS : NOT AVAILABLE ANSWER : ',A)
C
      ILANG = IINFO('LANGUE')
      CALL CORREC(IIN)
      IF (IIN .EQ. 'O   ' .OR. IIN .EQ. 'OUI ' .OR. IIN .EQ. '1   ' .OR.
     +  IIN .EQ. 'YES ' .OR. IIN .EQ. 'Y   ' .OR. IIN .EQ. 'SI  ') THEN
         IOUT = .TRUE.
         ISORT = .FALSE.
      ELSE IF (IIN .EQ. 'N   ' .OR. IIN .EQ. '0   ' .OR.
     +         IIN .EQ. 'NO  ' .OR. IIN .EQ. 'NON ') THEN
         IOUT = .FALSE.
         ISORT = .FALSE.
      ELSE
         ISORT = .TRUE.
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IINFO('IMPRIMANTE'),200) IIN
         ELSE
            WRITE (IINFO('IMPRIMANTE'),100) IIN
         END IF
      END IF
      END
