      REAL FUNCTION VSQ1R3 (P,X,Y,Z)
      REAL P(2,2,2),X,Y,Z
      VSQ1R3=P(1,1,1)+P(2,1,1)*X+Y*(P(1,2,1)+P(2,2,1)*X)
     +    +Z*(P(1,1,2)+P(2,1,2)*X+Y*(P(1,2,2)+P(2,2,2)*X))
      END
