      SUBROUTINE PUNT(PL,ALFA,XL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : TO COMPUTE USING A GAUSSIAN QUADRATURE FORMULA , ON EACH
C            SUB-TRIANGLE OF REFERENCE ELEMENT THE X AND Y COORDINATES
C            OF INTEGRATING POINTS (FOR THE CLOUGH-TOCHER ELEMENT)
C  INPUT PARAMETERS
C        PL        - ARRAY TRANSFORMING A GAUSSIAN QUADRATURE FORMULA
C                    IN A CONVENIENT FORMULA ON EACH SUB-TRIANGLE
C        ALFA      - MATRIX CONTAINING THE BARYCENTRIC COORDINATES OF
C                    INTEGRATING POINTS
C        XL        - MATRIX CONTAINING THE X AND Y COORDINATES OF
C                    INTEGRATING POINTS ON EACH SUB-TRIANGLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DIMENSION R(2),PL(3,*),ALFA(7,*),XL(7,*)
      DIMENSION PLJ(2,2)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(//,2X,'IL DETERMINANTE RISULTA NULLO')
      DO 1 L=1,7
      DO 3 J=1,2
      R(J)=ALFA(L,J)-PL(J,3)
    3 CONTINUE
      DET=(PL(1,1)*PL(2,2))-(PL(1,2)*PL(2,1))
      IF(DET)2,6,2
    6 CONTINUE
      WRITE (IMPRIM,100)
      STOP
    2 CONTINUE
      PLJ(1,1)=PL(2,2)/DET
      PLJ(2,2)=PL(1,1)/DET
      PLJ(2,1)=-PL(2,1)/DET
      PLJ(1,2)=-PL(1,2)/DET
      DO 5 I=1,2
      SUM=0
      DO 4 J=1,2
      SUM=SUM+PLJ(I,J)*R(J)
    4 CONTINUE
      XL(L,I)=SUM
    5 CONTINUE
    1 CONTINUE
      END
