      FUNCTION DERX(X,Y,J,I,DX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : UTILITY SUBPROGRAM WHICH EVALUATES THE FIRST ORDER
C            X-DERIVATIVES OF J-TH BASIS FUNCTION IN THE MIDDLE POINT
C            OF THE I-TH SUB-TRIANGLE OF THE REFERENCE ELEMENT
C           (FOR THE CLOUGH-TOCHER ELEMENT)
C  INPUT PARAMETERS
C    X , Y - COORDINATES OF MIDDLE POINTS  OF THE SUB-ELEMENT
C    J , I - INTEGER PARAMETERS REFERRING TO THE BASIS FUNCTIONS
C    DX    - COEFFICIENTS OF THE FIRST DERIVATIVES RESPECT TO X
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DIMENSION  DX(18, *)
      DERX=DX(I+1,J)+DX(I+2,J)*X+DX(I+3,J)*Y+DX(I+4,J)*X*X+
     +DX(I+5,J)*X*Y+DX(I+6,J)*Y*Y
      END
