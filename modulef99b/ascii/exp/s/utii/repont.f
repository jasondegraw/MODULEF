      SUBROUTINE REPONT(ILANG,IOUT,IIN)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  OUI OU NON ? THAT IS THE QUESTION
C   ---
C  ....................................................................
      LOGICAL IOUT
      CHARACTER*30 IIN,TEXTE*41
      CHARACTER*4 OUI
C
      IMPRIM = IINFO('I')
    1 WRITE (TEXTE,400) IIN
      WRITE (IMPRIM,99) TEXTE
      CALL LIBMAJ(OUI)
      IF (OUI .EQ. 'O   ' .OR. OUI .EQ. 'OUI ' .OR. OUI .EQ. '1   ' .OR.
     +  OUI .EQ. 'YES ' .OR. OUI .EQ. 'Y   ' .OR. OUI .EQ. 'SI  ') THEN
         IOUT = .TRUE.
      ELSE IF (OUI .EQ. 'N   ' .OR. OUI .EQ. '0   ' .OR.
     +         OUI .EQ. 'NO  ' .OR. OUI .EQ. 'NON ') THEN
         IOUT = .FALSE.
      ELSE
         WRITE (IINFO('IMPRIMANTE'),100) OUI
         GO TO 1
      END IF
C
C  99 FORMAT(A41)                                                       #GB
C 100 FORMAT(' %% ERROR REPONT : NOT AVAILABLE ANSWER : ',A)            #GB
C 400 FORMAT(A30,' (YES-NO) ?')                                         #GB
C
   99 FORMAT(A41)                                                       #F
  100 FORMAT(' %% ERREUR REPONT : REPONSE NON CONFORME : ',A)           #F
  400 FORMAT(A30,'(OUI-NON) ?')                                         #F
C
      END
