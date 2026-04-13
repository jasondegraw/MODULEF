      REAL FUNCTION VSQ1R2 (P,X,Y)
      REAL   P(2,2),X,Y
      VSQ1R2=P(1,1)+P(2,1)*X+Y*(P(1,2)+P(2,2)*X)
      END
