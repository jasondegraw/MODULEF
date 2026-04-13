      SUBROUTINE PROJE2(M,X,Y,X1,Y1,X2,Y2,X3,Y3,I,FFRONT,IAA,FONINT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. PROJE2
C                        -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PROJECTION SUR UNE FRONTIERE COURBE
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C X1,Y1,X2,Y2 : COORDONNEES DES EXTREMITES DU SEGMENT
C X3,Y3       : COORDONNEES DU POINT A PROJETER
C I           : NUMERO DE FRONTIERE A PROJETER
C FFRONT      : NOM DE LA FONCTION FFRONT
C IAA         : NUMERO DE L'ARETE ( SERT UNIQUEMENT POUR L'IMPRESSION
C               DU MESSAGE D'ERREUR )
C
C PARAMETRES DE SORTIE :
C ----------------------
C X,Y         : COORDONNEES DE LA PROJECTION DE X3,Y3
C               PERPENDICULAIREMENT A X1,Y1 X2,Y2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*)
      LOGICAL FONINT
      EXTERNAL FFRONT
 1000 FORMAT(' %% ERREUR PROJE2 : LA PROJECTION SUR LA FRONTIERE ',I3,
     +       ' ISSUE DE L''ARETE ',I6,/,'    NE PEUT ',
     +       'ETRE EFFECTUEE, LA DISTANCE ENTRE LE COTE ET ',
     +       'LA FRONTIERE EST',/,'    LARGEMENT SUPERIEURE A LA ',
     +       'DEMI-LONGUEUR DU COTE')
 1001 FORMAT(' %% WARNING PROJE2 : LA DISTANCE ENTRE LE COTE ET ',
     +       'LA FRONTIERE EST SUPERIEURE A LA ',
     +       'DEMI-LONGUEUR DU COTE')
      IMPRIM = IINFO('I')
      ISTOP = 0
      X21   = X2-X1
      Y21   = Y2-Y1
      XPAS  = X21 / 2.
      YPAS  = Y21 / 2.
      A2A10 = SQRT(X21*X21+Y21*Y21)
      A2A11 = 0.
    2 CONTINUE
      ISTOP = ISTOP + 1
      A2A11 = A2A11 + A2A10
      A2A1  = A2A11 * A2A11
      ITEST = 0
      X0    = X3 + ISTOP*YPAS
      Y0    = Y3 - ISTOP*XPAS
      XX1   = X3 - ISTOP*YPAS
      YY1   = Y3 + ISTOP*XPAS
      X     = X3
      Y     = Y3
      IF (FONINT) THEN
         F0    = FFRON1(M,I,X0,Y0)
         F1    = FFRON1(M,I,XX1,YY1)
         F     = FFRON1(M,I,X,Y)
      ELSE
         F0    = FFRONT(I,X0,Y0)
         F1    = FFRONT(I,XX1,YY1)
         F     = FFRONT(I,X,Y)
      END IF
      IF (F .EQ. 0) RETURN
      IF (F*F0) 6,4,5
    4 CONTINUE
      X = X0
      Y = Y0
      RETURN
    6 CONTINUE
      ITEST = 1
      CALL SECANT(M,XX,YY,X,Y,F,X0,Y0,F0,A2A1,I,IC,IE,FONINT,FFRONT)
    5 CONTINUE
      IF (F*F1) 8,9,10
    9 CONTINUE
      X = XX1
      Y = YY1
      RETURN
    8 CONTINUE
      CALL SECANT(M,XXX,YYY,X,Y,F,XX1,YY1,F1,A2A1,I,IC,IE,FONINT,FFRONT)
      IF (ITEST) 12,12,7
    7 CONTINUE
      A3P  = (XX-X3)**2+(YY-Y3)**2
      A3P1 = (XXX-X3)**2+(YYY-Y3)**2
      IF (A3P-A3P1) 11,11,12
   11 CONTINUE
      X = XX
      Y = YY
      RETURN
   12 CONTINUE
      X = XXX
      Y = YYY
      RETURN
   10 CONTINUE
      IF (ITEST .LE. 0) THEN
         IF (ISTOP .EQ. 1) WRITE(IMPRIM,1001)
         IF (ISTOP .LE. 5) GO TO 2
         WRITE (IMPRIM,1000) I,IAA
         STOP
                        ELSE
         GO TO 11
      END IF
      END
