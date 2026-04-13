      REAL FUNCTION VSQ2R3 (Q,X,Y,Z)
C     VALEUR DU POLYNOME Q AU POINT  (X,Y,Z)
C     CETTE FONCTION NE CALCULE QUE LA VALEUR D UN POLYNOME DE
C     QPRIM2 DECLARE COMME UN POLYNOME DE Q2
      REAL Q(3,3,3) ,X,Y,Z
      VSQ2R3=    Q(1,1,1)+(Q(2,1,1)+Q(3,1,1)*X)*X
     +        +Y*(Q(1,2,1)+(Q(2,2,1)+Q(3,2,1)*X)*X
     +        +Y*(Q(1,3,1)+(Q(2,3,1)+Q(3,3,1)*X)*X))
     +        +Z*(Q(1,1,2)+(Q(2,1,2)+Q(3,1,2)*X)*X
     +        +Y*(Q(1,2,2)+(Q(2,2,2)+Q(3,2,2)*X)*X
     +        +Y*(Q(1,3,2)+(Q(2,3,2)+Q(3,3,2)*X)*X))
     +        +Z*(Q(1,1,3)+(Q(2,1,3)+Q(3,1,3)*X)*X
     +        +Y*(Q(1,2,3)+(Q(2,2,3)+Q(3,2,3)*X)*X
     +        +Y*(Q(1,3,3)+(Q(2,3,3)+Q(3,3,3)*X)*X))))
      END
