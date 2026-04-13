      subroutine gen_q(pto1,dim,nbs,nbe,coord,som,typ,solut)
      integer dim,nbs,nbe,pto1
      integer som(4,nbe),typ(nbe)
      real coord(dim,nbs),solut(nbe)
      include 'td2d.ins'
      external qualite_tri,qualite_tet
      real qualite_tri,qualite_tet
c=====================================================================
      integer i
      
      do i=1,nbe
        solut(i)=0.
      enddo
      do i=1,nbe
        if(typ(i).eq.tetraedre)then
          solut(i)=qualite_tet(som(1,i),coord,nbs)
        elseif(typ(i).eq.triangle)then
          solut(i)=qualite_tri(som(1,i),coord,nbs,dim)
        elseif(typ(i).eq.segment)then
          solut(i)=1.
        endif
      enddo
      extrem(1,1,pto1)=infini
      extrem(2,1,pto1)=-infini
      do i=1,nbe   ! pour chaque element 
        extrem(1,1,pto1)=min(extrem(1,1,pto1),solut(i))
        extrem(2,1,pto1)=max(extrem(2,1,pto1),solut(i))
      enddo
      end
