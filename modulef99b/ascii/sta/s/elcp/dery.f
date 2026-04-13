      FUNCTION DERY(X,Y,J,I,DY)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : UTILITY SUBPROGRAM WHICH EVALUATES THE FIRST ORDER
C            Y-DERIVATIVES OF J-TH BASIS FUNCTION IN THE MIDDLE POINT
C            OF THE I-TH SUB-TRIANGLE OF THE REFERENCE ELEMENT
C            (FOR THE CLOUGH-TOCHER ELEMENT)
C  INPUT PARAMETERS
C    X , Y - COORDINATES OF MIDDLE POINTS  OF THE SUB-ELEMENT
C    J , I - INTEGER PARAMETERS REFERRING TO THE BASIS FUNCTIONS
C    DY    - COEFFICIENTS OF THE FIRST DERIVATIVES RESPECT TO Y
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DIMENSION  DY(18, *)
      DERY=DY(I+1,J)+DY(I+2,J)*X+DY(I+3,J)*Y+DY(I+4,J)*X*X+
     +DY(I+5,J)*X*Y+DY(I+6,J)*Y*Y
      END
