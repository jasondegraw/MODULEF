      SUBROUTINE PROJEC(M,X,Y,X1,Y1,X2,Y2,X3,Y3,I,IC,IE,FONINT,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LA PROJECTION DU POINT 3 SUR LA FRONTIERE I
C  ---   PERPENDICULAIREMENT AU COTE IC D EXTREMITES 1 ET 2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  X1,...Y3 : COORDONNEES DES POINTS 1 2 3
C  I,IC,IE  : NUMERO DE LA FRONTIERE COURBE , DU COTE , DE L ELEMENT
C           :           ( SI IE < 0 )       , DU POINT , DE LA LIGNE
C  OUT :
C  ---
C  X,Y : COORDONNEES DE LA PROJECTION
C  ...................................................................
      INTEGER M(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
  100 FORMAT(' %% ERREUR PROJEC : LA PROJECTION SUR LA FRONTIERE',I4,
     +       ' DU COTE',I4,' DE L''ELEMENT',I4,' EST IMPOSSIBLE '/
     +       ' LA DISTANCE  COTE - FRONTIERE EST TROP GRANDE '/
     +       '  **  REVOIR LES DONNEES ')
  200 FORMAT(' %% ERREUR PROJEC : LA PROJECTION SUR LA FRONTIERE',I4,
     +       ' DU POINT',I4,' DE LA LIGNE',I4,' EST IMPOSSIBLE '/
     +       ' LA DISTANCE  POINT - FRONTIERE EST TROP GRANDE '/
     +       '  **  REVOIR LES DONNEES ')
      IMPRIM = IINFO('I')
      ITEST = 0
      X21   = X2 - X1
      Y21   = Y2 - Y1
      A2A1  = X21*X21 + Y21*Y21
      X0    = X3 + Y21/2.
      Y0    = Y3 - X21/2.
      XX1   = X3 - Y21/2.
      YY1   = Y3 + X21/2.
      X     = X3
      Y     = Y3
      IF (FONINT) THEN
         F0  = FFRON1(M,I,X0,Y0)
         F1  = FFRON1(M,I,XX1,YY1)
         F   = FFRON1(M,I,X,Y)
      ELSE
         F0  = FFRONT(I,X0,Y0)
         F1  = FFRONT(I,XX1,YY1)
         F   = FFRONT(I,X,Y)
      END IF
      IF ( F .EQ. 0 ) RETURN
      IF ( F*F0 ) 6,4,5
    4 X   = X0
      Y   = Y0
      RETURN
    6 ITEST = 1
      CALL SECANT(M,XX,YY,X,Y,F,X0,Y0,F0,A2A1,I,IC,IE,FONINT,FFRONT)
    5 IF ( F*F1 ) 8,9,10
    9 X = XX1
      Y = YY1
      RETURN
    8 CALL SECANT(M,XXX,YYY,X,Y,F,XX1,YY1,F1,A2A1,I,IC,IE,FONINT,FFRONT)
      IF ( ITEST ) 12,12,7
    7 A3P  = (XX-X3)*(XX-X3)   + (YY-Y3)*(YY-Y3)
      A3P1 = (XXX-X3)*(XXX-X3) + (YYY-Y3)*(YYY-Y3)
      IF ( A3P - A3P1 ) 11,11,12
   11 X  = XX
      Y  = YY
      RETURN
   12 X  = XXX
      Y  = YYY
      RETURN
   10 IF ( ITEST .GT. 0 ) GO TO 11
      IF ( IE .GT. 0 ) THEN
         WRITE (IMPRIM,100) I,IC,IE
      ELSE
         WRITE (IMPRIM,200) I,IC,ABS(IE)
      END IF
      STOP
      END
