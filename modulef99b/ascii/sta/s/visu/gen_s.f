      subroutine gen_s(nbs,nbe,pto,pttopo,ptso
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num
     + ,typ0,som0,voi0,flg0,orig0,nume0,refe0,reff0
     + ,coord0,refs0,num0
     + ,solut,nbso
     + ,count,dim,nbcsolu ,cofsol,echsol
     + )
      integer nbs,nbe,nbso,pto,dim,nbcsolu,pttopo,ptso
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
      real coord(3,nbs)
      integer typ0(nbe),som0(4,nbe),voi0(4,nbe),flg0(nbe)
     +      ,orig0(nbe),nume0(nbe),refe0(nbe)
     +      ,reff0(2,nbe),refs0(nbs),num0(nbs)
      real coord0(dim,nbs)
      real solut(nbcsolu,nbso),cofsol
      integer count(nbs),echsol
       include 'td2d.ins'
c=====================================================================
      integer i,k
       
c      print*,' GEN_S  cofsol=',cofsol,' echsol=',echsol
      do i=1,nbe
        typ(i)=typ0(i)
        flg(i)=flg0(i)
        orig(i)=orig0(i)
        nume(i)=nume0(i)
        refe(i)=refe0(i)
        do k=1,2
          reff(k,i)=reff0(k,i)
        enddo
        do k=1,dim+1
          som(k,i)=som0(k,i)
          voi(k,i)=voi0(k,i)
        enddo
      enddo
      do i=1,nbs
        refs(i)=refs0(i)
        num(i)=num0(i)
      enddo
      do k=1,3
        extrem(1,k,pto)= infini
        extrem(2,k,pto)=-infini
      enddo
      if(nbso.eq.nbs)then ! solution au sommets 
        do i=1,nbs
          if(dim.eq.2)then
            coord(1,i)=coord0(1,i)
            coord(2,i)=coord0(2,i)
            coord(3,i)=solut(1,i)*cofsol*(10.**echsol)
          elseif(dim.eq.3)then
            coord(1,i)=coord0(1,i)+solut(1,i)*cofsol*(10.**echsol)
            coord(2,i)=coord0(2,i)+solut(2,i)*cofsol*(10.**echsol)
            coord(3,i)=coord0(3,i)+solut(3,i)*cofsol*(10.**echsol)
          endif
          do k=1,3
            extrem(1,k,pto)=min(extrem(1,k,pto),coord(k,i))
            extrem(2,k,pto)=max(extrem(2,k,pto),coord(k,i))
          enddo
        enddo
      else  ! solution au elementss 
        do i=1,nbs
          count(i)=0
          do k=1,dim
            if(dim.eq.2)then
              coord(k,i)=coord0(k,i)
              coord(3,i)=0.
            else
              coord(k,i)=coord0(k,i)+solut(k,i)*cofsol*(10.**echsol)
            endif
            extrem(1,k,pto)=min(extrem(1,k,pto),coord(k,i))
            extrem(2,k,pto)=max(extrem(2,k,pto),coord(k,i))
          enddo
        enddo
        if(dim.eq.2)then
          do i=1,nbe
            do k=1,3
              coord(3,som(k,i))=coord(3,som(k,i))
     +                          +solut(1,i)*cofsol*(10.**echsol)  ! le z est la solution 
              count(som(k,i))=count(som(k,i))+1
            enddo
          enddo
          do i=1,nbs
            if(count(i).gt.0)then
              coord(3,i)=coord(3,i)/count(i)
            endif
            extrem(1,3,pto)=min(extrem(1,3,pto),coord(3,i))
            extrem(2,3,pto)=max(extrem(2,3,pto),coord(3,i))
          enddo
        endif
      endif
      end
