      SUBROUTINE TYPCLA(NTT,NM1,NM2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ECRIRE EN CLAIR EN 2 MOTS ( NM1,NM2 ) LE TYPE
C ---   D'UNE VARIABLE OU D'UN TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 MNEMO(18)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA MNEMO /'QUEL','CONQ',
     +            'ENTI','ER  ','REEL','1MOT','LOGI','QUE ','CARA',
     +            'CTER','REEL','2MOT','COMP','LEXE','COMP','LEX2',
     +            '????','????'/
 1000 FORMAT (' %% ERREUR TYPCLA : TYPE ',I20,' INCONNU ',/)
C
      IMNEMO = 2 * NTT + 1
      IF ( IMNEMO .LT. 0  ) IMNEMO = 17
      IF ( IMNEMO .GT. 17 ) IMNEMO = 17
      IF ( IMNEMO .EQ. 17 ) WRITE (IMPRIM,1000) NTT
      NM1 = ICHAR4(MNEMO(IMNEMO))
      NM2 = ICHAR4(MNEMO(IMNEMO+1))
      END
