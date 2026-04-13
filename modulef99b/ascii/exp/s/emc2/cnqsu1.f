      subroutine cnqsu1 (c,a,l1,l2)
      double precision c(6),a,l1(0:2),l2(0:2)
 
      c(1)=c(1)+a*(l1(1)*l2(1))
      c(2)=c(2)+a*(l1(2)*l2(2))
      c(3)=c(3)+a*(l1(0)*l2(0))
      c(4)=c(4)+a*(l1(1)*l2(2) + l1(2)*l2(1))
      c(5)=c(5)+a*(l1(1)*l2(0) + l1(0)*l2(1))
      c(6)=c(6)+a*(l1(2)*l2(0) + l1(0)*l2(2))
      end
