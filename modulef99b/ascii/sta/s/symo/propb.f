      SUBROUTINE PROPB(PRNM,LPRNM,BINM,LBINM,PRBI,LPRBI)
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
      IMPLICIT INTEGER (A-Z)
      INTEGER PRNM(LPRNM),BINM(LBINM),PRBI(LPRBI)
      CHARACTER*1 RELAT
C
      ILANG  = IINFO('LANGUE')
  100 WRITE (*,1000)
      READ (*,'(A1)') RELAT
C
C RELATION >
      IF (RELAT .EQ. '>') THEN
  200    CALL PROREC('PROCEDURE',PRNM,LPRNM,IPR,-1)
         IF (IPR.EQ.0) GOTO 100
         IF (IPR.LT.0) GOTO 250
         WRITE (*,2000)
         IBINM = 2 * PRBI(IPR) - 2
         WRITE (*,'(1X,2A4)') (BINM(IBINM+I),I=1,2)
         GOTO 200
C
  250    DO 290 IPR = 1,LPRNM/2
         CALL PROIMN(2,PRNM(2*IPR-1))
         CALL PROIMN(2,BINM(2*PRBI(IPR)-1))
  290    CONTINUE
         CALL PROIMN(5,PRNM)
         GOTO 100
C
C RELATION <
      ELSE IF (RELAT .EQ. '<') THEN
  300    IF (ILANG .EQ. 1) THEN
            CALL PROREC('LIBRARY',BINM,LBINM,IBI,-1)
         ELSE
            CALL PROREC('BIBLIOTHEQUE',BINM,LBINM,IBI,-1)
         END IF
         IF (IBI.EQ.0) GOTO 100
         IF (IBI.LT.0) GOTO 350
         WRITE (*,3000)
         DO 310 IPRBI = 1,LPRBI
            IF (PRBI(IPRBI) .NE. IBI) GOTO 310
            CALL PROIMN(2,PRNM(2*IPRBI-1))
  310    CONTINUE
         CALL PROIMN(5,PRNM)
         GOTO 300
C
  350    DO 390 IBI = 1,LBINM/2
         WRITE (*,*)  ' '
         CALL PROIMN(2,BINM(2*IBI-1))
         CALL PROIMN(3,BINM)
         DO 360 IPRBI = 1,LPRBI
            IF (PRBI(IPRBI) .NE. IBI) GOTO 360
            CALL PROIMN(2,PRNM(2*IPRBI-1))
  360    CONTINUE
         CALL PROIMN(5,PRNM)
  390    CONTINUE
         GOTO 100
C
      ELSE IF (RELAT .EQ. ' ') THEN
         RETURN
C
      ELSE
         WRITE (*,5000) RELAT
         GOTO 100
      END IF
C
C1000 FORMAT (/' CHOOSE THE RELATIONSHIP :'/                            #GB
C    +   '    >          PROCEDURE    > LIBRARY'/                       #GB
C    +   '    <          LIBRARY      < PROCEDURES'/                    #GB
C    +   '    (RETURN)   QUIT')                                         #GB
C2000 FORMAT(' > LIBRARY' )                                             #GB
C3000 FORMAT(' < PROCEDURES' )                                          #GB
C5000 FORMAT(' RELATIONSHIP UNKNOWN : ',A)                              #GB
C
 1000 FORMAT (/' CHOISISSEZ LA RELATION :'/                             #F
     +   '    >          PROCEDURE    > BIBLIOTHEQUE'/                  #F
     +   '    <          BIBLIOTHEQUE < PROCEDURES'/                    #F
     +   '    (RETURN)   QUITTER')                                      #F
 2000 FORMAT(' > BIBLIOTHEQUE' )                                        #F
 3000 FORMAT(' < PROCEDURES' )                                          #F
 5000 FORMAT(' RELATION INCONNUE : ',A)                                 #F
C
      END
