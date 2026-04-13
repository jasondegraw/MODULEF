      SUBROUTINE PROPC(CLAIR,CLAIR1,PRNM,LPRNM,EXNM,LEXNM,PREX,LPR,LEX)
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
      IMPLICIT INTEGER (A-Z)
      INTEGER PRNM(LPRNM),EXNM(LEXNM),PREX(*)
      CHARACTER*(*) CLAIR,CLAIR1
      CHARACTER RELAT*1
C
  100 WRITE (*,1000) CLAIR,CLAIR1
      READ (*,'(A1)') RELAT
      IF (RELAT .EQ. '>') THEN
         CALL PROPC1(CLAIR,PRNM,LPRNM,EXNM,LEXNM,PREX,LPR,LEX)
         GOTO 100
      ELSE IF (RELAT .EQ. '<') THEN
         CALL PROPC2(CLAIR,PRNM,LPRNM,EXNM,LEXNM,PREX,LPR,LEX)
         GOTO 100
      ELSE IF (RELAT .EQ. ' ') THEN
         RETURN
      ELSE
         WRITE (*,2000) RELAT
         GOTO 100
      END IF
C
C1000 FORMAT (/' CHOOSE THE RELATIONSHIP :'/                            #GB
C    +   '    >          ',A12,'S USED BY THE PROCEDURE'/               #GB
C    +   '    <          PROCEDURES USING THE ',A12/                    #GB
C    +   '    (RETURN)   QUIT')                                         #GB
C2000 FORMAT(' RELATIONSHIP UNKNOWN : ',A)                              #GB
C
 1000 FORMAT (/' CHOISISSEZ LA RELATION :'/                             #F
     +   '    >          ',A,'S UTILISES PAR LA PROCEDURE'/             #F
     +   '    <          PROCEDURES UTILISANT ',A/                      #F
     +   '    (RETURN)   QUITTER')                                      #F
 2000 FORMAT(' RELATION INCONNUE : ',A)                                 #F
C
      END
