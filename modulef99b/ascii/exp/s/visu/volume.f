      real  function volume(p1,p2,p3,p4)
c     renvoie le volume du tetraedre defini par les 4 sommets
      real p1(3),p2(3),p3(3),p4(3)
c-----------------------------------------------------------------------
      integer k
      double precision abn(3),acn(3),adn(3)

      do k=1,3
         abn(k) = p2(k) - p1(k)
         acn(k) = p3(k) - p1(k)
         adn(k) = p4(k) - p1(k)
      enddo
      volume =(  abn(1) * ( acn(2)*adn(3) - acn(3)*adn(2) )
     +         + abn(2) * ( acn(3)*adn(1) - acn(1)*adn(3) )
     +         + abn(3) * ( acn(1)*adn(2) - acn(2)*adn(1) ) )/6.d00
      end
