      SUBROUTINE VPD1(P,X,VPA)
      DOUBLE PRECISION P(4),X,VPA
      VPA=P(1)+X*(P(2)+X*(P(3)+X*P(4)))
      END
