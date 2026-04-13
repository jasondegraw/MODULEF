      SUBROUTINE ANGLE1(SI,SJ,TI,TJ,ANG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCULER L'ANGLE ENTRE LE VECTEUR (I,X) ET LE VECTEUR (J,Y)
C  ---    I = COORD. SI,TI       J = COORD SJ,TJ
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PI = 3.1415926
      X = SJ - SI
      Y = TJ - TI
      IF ( X ) 10,5,10
    5 TETA = PI / 2.
      IF (Y .LT. 0. ) TETA = 3. * PI / 2.
      ANG = TETA
      RETURN
   10 TETA = ATAN( Y / X )
      IF ( X    .LT. 0. )  TETA = TETA + PI
      IF ( TETA .LT. 0. ) TETA = TETA + 2. * PI
      ANG = TETA
      END
