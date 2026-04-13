      SUBROUTINE ANGLE2(ANGI,SI,SJ,SK,TI,TJ,TK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER L'ANGLE ENTRE LE VECTEUR (I,J) ET LE VECTEUR (I,K)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PI = 3.1415926
      CALL ANGLE1(SI,SJ,TI,TJ,TETA1)
      CALL ANGLE1(SI,SK,TI,TK,TETA2)
      IF ( TETA1 .GT. TETA2 ) GO TO 1
      ANGI = 2.*PI - TETA2 + TETA1
      RETURN
    1 ANGI = TETA1 - TETA2
      END
