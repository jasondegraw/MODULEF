      real function volume4(point4,pt,nbs)
      integer point4(4),nbs
      real pt(3,nbs)
c     renvoie le volume du tetraedre defini par les 4 sommets point4
c-----------------------------------------------------------------------
      integer i,ia,ib,ic,id
      double precision abn(3),acn(3),adn(3)

      ia=point4(1) 
      ib=point4(2) 
      ic=point4(3) 
      id=point4(4) 
      
      do i=1,3
         abn(i) = dble(pt(i,ib)) - pt(i,ia)
         acn(i) = dble(pt(i,ic)) - pt(i,ia)
         adn(i) = dble(pt(i,id)) - pt(i,ia)
      enddo
      volume4 =(  abn(1) * ( acn(2)*adn(3) - acn(3)*adn(2) )
     +          + abn(2) * ( acn(3)*adn(1) - acn(1)*adn(3) )
     +          + abn(3) * ( acn(1)*adn(2) - acn(2)*adn(1) ) )/6.d0
      end
