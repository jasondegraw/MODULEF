      SUBROUTINE COUPTR(X0,Y0,XF,YF,SOL,COOR,DIFX,DIFY,DET,
     +                  XS1,XS2,FS1,FS2,FREJET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : COUPE D UNE FONCTION SUR UN TRIANGLE
C  ---
C  EN ENTREE :
C  ---------
C  X0,Y0,XF,YF : EXTREMITES DE LA COUPE
C  SOL         : LES 3 VALEURS DE LA FONCTION
C  COOR        : LES COORDONNEES DES 3 SOMMETS
C  DIFX,DIFY,DET : DIFFERENCES EN X ,EN Y ET DETERMINANT
C  EN SORTIE :
C  ---------
C  XS1,XS2     : ABCISSES DE SORTIE
C  FS1,FS2     : VALEURS DE SORTIE CORRESPONDANTES
C  FREJET      : ELEMENT COUPE OU NON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE ( MARROCCO )  INRIA 83
C  ...................................................................
C
      LOGICAL FREJET
      DIMENSION SOL(*),COOR(2,*)
  100 FORMAT(2X,'(X1,Y1) = ',2G11.4,2X,'FS1 = ',G10.3,5X,
     +          '(X2,Y2) = ',2G11.4,2X,'FS2 = ',G10.3/2X,
     +          'POINTS 1 ET 2 ',2G10.3)
C
      FREJET = .FALSE.
      A1  = DIFY * COOR(1,1) - DIFX * COOR(2,1) - DET
      A2  = DIFY * COOR(1,2) - DIFX * COOR(2,2) - DET
      A3  = DIFY * COOR(1,3) - DIFX * COOR(2,3) - DET
      AB1 = ABS(A1)
      AB2 = ABS(A2)
      AB3 = ABS(A3)
      IF ( AB1+AB2 ) 1,1,2
    1 X1  = COOR(1,1)
      Y1  = COOR(2,1)
      FS1 = SOL(1)
      X2  = COOR(1,2)
      Y2  = COOR(2,2)
      FS2 = SOL(2)
      IF ( A3 .LT. 0 .) GO TO 28
      GO TO 19
    2 IF ( AB1+AB3 ) 3,3,4
    3 X1  = COOR(1,1)
      Y1  = COOR(2,1)
      FS1 = SOL(1)
      X2  = COOR(1,3)
      Y2  = COOR(2,3)
      FS2 = SOL(3)
      IF ( A2 .LT. 0. ) GO TO 28
      GO TO 19
    4 IF ( AB2+AB3 ) 5,5,6
    5 X1  = COOR(1,2)
      Y1  = COOR(2,2)
      FS1 = SOL(2)
      X2  = COOR(1,3)
      Y2  = COOR(2,3)
      FS2 = SOL(3)
      IF ( A1 .LT. 0. ) GO TO 28
      GO TO 19
    6 CONTINUE
      IF ( A1 ) 9,7,9
    7 X1  = COOR(1,1)
      Y1  = COOR(2,1)
      FS1 = SOL(1)
      IF ( A2*A3 ) 8,28,28
    8 A4  = AB2 + AB3
      X2  = ( AB3*COOR(1,2) + AB2*COOR(1,3) ) / A4
      Y2  = ( AB3*COOR(2,2) + AB2*COOR(2,3) ) / A4
      FS2 = ( AB3*SOL(2) + AB2*SOL(3) ) / A4
      GO TO 19
    9 IF ( A2 ) 12,10,12
   10 X1  = COOR(1,2)
      Y1  = COOR(2,2)
      FS1 = SOL(2)
      IF ( A1*A3 ) 11,28,28
   11 A4  = AB1 + AB3
      X2  = ( AB3*COOR(1,1) + AB1*COOR(1,3) ) / A4
      Y2  = ( AB3*COOR(2,1) + AB1*COOR(2,3) ) / A4
      FS2 = ( AB3*SOL(1) + AB1*SOL(3) ) / A4
      GO TO 19
   12 IF ( A3 ) 15,13,15
   13 X1  = COOR(1,3)
      Y1  = COOR(2,3)
      FS1 = SOL(3)
      IF ( A1*A2 ) 14,28,28
   14 A4  = AB1 + AB2
      X2  = ( AB2*COOR(1,1) + AB1*COOR(1,2) ) / A4
      Y2  = ( AB2*COOR(2,1) + AB1*COOR(2,2) ) / A4
      FS2 = ( AB2*SOL(1) + AB1*SOL(2) ) / A4
      GO TO 19
   15 CONTINUE
      IF ( A1*A2 ) 16,28,17
   16 A4  = AB1 + AB2
      X1  = ( AB2*COOR(1,1) + AB1*COOR(1,2) ) / A4
      Y1  = ( AB2*COOR(2,1) + AB1*COOR(2,2) ) / A4
      FS1 = ( AB2*SOL(1) + AB1*SOL(2) ) / A4
      IF ( A1*A3 ) 11,28,8
   17 IF ( A1*A3 ) 18,28,28
   18 A4  = AB1 + AB3
      X1  = ( AB3*COOR(1,1) + AB1*COOR(1,3) ) / A4
      Y1  = ( AB3*COOR(2,1) + AB1*COOR(2,3) ) / A4
      FS1 = ( AB3*SOL(1) + AB1*SOL(3) ) / A4
      IF ( A2*A3 ) 8,28,14
   19 CONTINUE
      XS1 = (X1-X0)*DIFX + (Y1-Y0)*DIFY
      XS2 = (X2-X0)*DIFX + (Y2-Y0)*DIFY
      P3  = (X1-XF)*DIFX + (Y1-YF)*DIFY
      P4  = (X2-XF)*DIFX + (Y2-YF)*DIFY
      IF ( (XS1 .LT. 0.)  .AND.  (XS2 .LT. 0.) ) GO TO 28
      IF ( (P3 .GT. 0.)  .AND.  (P4 .GT. 0.) ) GO TO 28
      FREJET = .TRUE.
C      PRODUIT SCALAIRE XOX1 . XOX2
      XS1 = SQRT( (X1-X0)*(X1-X0) + (Y1-Y0)*(Y1-Y0) )
      XS2 = SQRT( (X2-X0)*(X2-X0) + (Y2-Y0)*(Y2-Y0) )
      XL2 = SQRT( (X2-X0)*(X2-X0) + (Y2-Y0)*(Y2-Y0) )
      XL1 = SQRT( (X1-X0)*(X1-X0) + (Y1-Y0)*(Y1-Y0) )
      A4  = XL1 + XL2
      PRO0 = (X1-X0)*(X2-X0) +(Y1-Y0)*(Y2-Y0)
      IF (PRO0 .LT. 0) THEN
C       UN DES POINTS N'EST PAS DANS LA COUPE INITIALISATION DU
C       PROCESSSUS :PRODUIT  SCALAIRE DES POINTS AVEC (XF,YF)
        PRO1 = (X1-X0)*(XF-X0) + (Y1-Y0)*(YF-Y0)
        IF (PRO1 .LT. 0) THEN
           XS1 = 0.
           FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
        ELSE
           XS2 = 0.
           FS2 = ( FS1*XL2 + FS2*XL1 ) / A4
        ENDIF
      ELSE IF (PRO0 .EQ. 0) THEN
C
C     UN DES POINTS EST EGAL A (X0,Y0)
           PRO1 = (X1-X0)*(XF-X0) + (Y1-Y0)*(YF-Y0)
           IF (PRO1 .LT. 0) THEN
              XS1 = 0.
              FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
           ENDIF
           PRO2 = (X2-X0)*(XF-X0) + (Y2-Y0)*(YF-Y0)
           IF (PRO2 .LT. 0)  THEN
              XS2 = 0.
              FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
           ENDIF
      ENDIF
      PROF = (X1-XF)*(X2-XF) +(Y1-YF)*(Y2-YF)
      DIST =  SQRT((X0-XF)**2+(Y0-YF)**2)
      IF (PROF .LT. 0) THEN
C       UN DES POINTS N'EST PAS DANS LA COUPE TERMINAISON DU
C       PROCESSSUS :PRODUIT  SCALAIRE DES POINTS AVEC (X0,Y0)
        PRO1 = (X1-XF)*(X0-XF) + (Y1-YF)*(Y0-YF)
        IF (PRO1 .LT. 0) THEN
           XS1 = DIST
           FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
        ELSE
           XS2 = DIST
           FS2 = ( FS1*XL2 + FS2*XL1 ) / A4
        ENDIF
      ELSE IF (PROF .EQ. 0) THEN
C
C     UN DES POINTS EST EGAL A (XF,YF)
           PRO1 = (X1-XF)*(X0-XF) + (Y1-YF)*(Y0-YF)
           IF (PRO1 .LT. 0) THEN
              XS1 = DIST
              FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
           ENDIF
           PRO2 = (X2-XF)*(X0-XF) + (Y2-YF)*(Y0-YF)
           IF (PRO2 .LT. 0)  THEN
              XS2 = DIST
              FS1 = ( FS1*XL2 + FS2*XL1 ) / A4
           ENDIF
      ENDIF
   28 CONTINUE
      END
