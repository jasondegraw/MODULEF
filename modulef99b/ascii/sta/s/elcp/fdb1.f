      FUNCTION FDB1(I,L,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : TO EVALUATE THE VALUES OF THE BASIS FUNCTIONS IN THE
C            INTEGRATING POINTS (FOR THE CLOUGH-TOCHER ELEMENT)
C  USAGE : FUNCTION FDB1(I,L,X,Y)
C  INPUT PARAMETERS : I - INDEX OF BASIS FUNCTIONS
C                     L- INDEX OF INTEGRATING POINTS
C                     X,Y - COORDINATES OF INTEGRATING POINTS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DOUBLE PRECISION A11,A12,A13,A21,A22,A23,DETER
      DOUBLE PRECISION SLN
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,SLN(30,12)
     +,N(286)
      IF(L.LE.7) GO TO 1
      IF(L.LE.14) GO TO 2
      FDB1=SLN(21,I)+SLN(22,I)*X+SLN(23,I)*Y+SLN(24,I)*X*X+SLN(25,I)*X*Y
     ++SLN(26,I)*Y*Y+SLN(27,I)*X*X*X+SLN(28,I)*Y*Y*Y+SLN(29,I)*X*X*Y+SLN
     +(30,I)*X*Y*Y
      GO TO 3
    1 FDB1=SLN( 1,I)+SLN( 2,I)*X+SLN( 3,I)*Y+SLN( 4,I)*X*X+SLN( 5,I)*X*Y
     ++SLN( 6,I)*Y*Y+SLN( 7,I)*X*X*X+SLN( 8,I)*Y*Y*Y+SLN( 9,I)*X*X*Y+SLN
     +(10,I)*X*Y*Y
      GO TO 3
    2 FDB1=SLN(11,I)+SLN(12,I)*X+SLN(13,I)*Y+SLN(14,I)*X*X+SLN(15,I)*X*Y
     ++SLN(16,I)*Y*Y+SLN(17,I)*X*X*X+SLN(18,I)*Y*Y*Y+SLN(19,I)*X*X*Y+SLN
     +(20,I)*X*Y*Y
    3 CONTINUE
      END
