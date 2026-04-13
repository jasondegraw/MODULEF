      SUBROUTINE SECANT(M,XX,YY,X1,Y1,F1,X0,Y0,F0,A2A1,I,IC,IE,
     +   FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PROJECTION PAR LA METHODE DE LA SECANTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :  VOIR PROLIG OU PROJEC
C  --
C  ...................................................................
      INTEGER M(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
  100 FORMAT(' %% ERREUR SECANT : LA PROJECTION SUR LA FRONTIERE',I4,
     +       ' DU COTE',I4,' DE L''ELEMENT',I4/
     +       ' NECESSITE PLUS DE',I6,'ITERATIONS : REVOIR LES DONNEES')
  200 FORMAT(' %% ERREUR SECANT : LA PROJECTION SUR LA FRONTIERE',I4,
     +       ' DU POINT',I4,' DE LA LIGNE',I4/
     +       ' NECESSITE PLUS DE',I6,'ITERATIONS : REVOIR LES DONNEES')
      IMPRIM = IINFO('I')
      ITER=0
      X=X1
      Y=Y1
      F=F1
      FFF=AMAX1(ABS(F0),ABS(F1))
C
   10 XX=(X+X0)/2.
      YY=(Y+Y0)/2.
      IF (FONINT) THEN
         FF=FFRON1(M,I,XX,YY)
      ELSE
         FF=FFRONT(I,XX,YY)
      END IF
      IF(FF) 2,1,2
    2 IF(FF*F0) 3,4,5
    4 XX=X0
      YY=Y0
      GOTO 1
    3 X=XX
      Y=YY
      F=FF
      GOTO 6
    5 IF(FF*F) 7,8,1
    8 XX=X
      YY=Y
      GOTO 1
    7 X0=XX
      Y0=YY
      F0=FF
    6 PP0=(X-X0)**2+(Y-Y0)**2
      IF(PP0/A2A1.LT.1.E-9 .AND. ABS(FF).LT.1.E-05*FFF) GOTO 1
      ITER=ITER+1
      IF(ITER-1000) 10,11,11
   11 CONTINUE
      IF ( IE .GE. 0 ) THEN
        WRITE (IMPRIM,100) I,IC,IE,ITER
      ELSE
        WRITE (IMPRIM,200) I,IC,ABS(IE),ITER
      END IF
      STOP
    1 RETURN
      END
