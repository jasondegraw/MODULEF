      subroutine gen_ref(ordre,pto1,dim,nbs,nbe
     +   ,refs,refe,solut)
      integer ordre,dim,nbs,nbe,pto1
      integer refs(nbs),refe(nbe)
      real solut(nbe)
      include 'td2d.ins'
c=====================================================================
      integer i
      
      if(ordre.eq.0)then  ! ref sommets
        do i=1,nbs
          solut(i)=0.
        enddo
        do i=1,nbs
          solut(i)=refs(i)
        enddo
        extrem(1,1,pto1)=infini
        extrem(2,1,pto1)=-infini
        do i=1,nbs   ! pour chaque element 
          extrem(1,1,pto1)=min(extrem(1,1,pto1),solut(i))
          extrem(2,1,pto1)=max(extrem(2,1,pto1),solut(i))
        enddo
      elseif(ordre.eq.1)then  ! ref elements
        do i=1,nbe
          solut(i)=0.
        enddo
        do i=1,nbe
          solut(i)=refe(i)
        enddo
        extrem(1,1,pto1)=infini
        extrem(2,1,pto1)=-infini
        do i=1,nbe   ! pour chaque element 
          extrem(1,1,pto1)=min(extrem(1,1,pto1),solut(i))
          extrem(2,1,pto1)=max(extrem(2,1,pto1),solut(i))
        enddo
      endif
      end
