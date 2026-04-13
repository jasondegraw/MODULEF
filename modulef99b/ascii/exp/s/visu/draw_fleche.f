      subroutine draw_fleche(typvct,cofv,pp0,solut,nbcsol,outfil
     +     ,cfac,ccont)
      integer typvct,nbcsol,outfil,cfac,ccont
      real cofv,pp0(3),solut(nbcsol)
      include'td2d_params.ins'
c================================================================================
       integer i,k,typ
       character*1 num(3),car
       real ext(3)
       data num/'1','2','3'/

      if(typvct.eq.normale)then
         car='*'
         typ=1
      elseif(typvct.eq.conique)then
         car='o'
         typ=2
      elseif(typvct.eq.prismatique)then
         car='x'
         typ=3
      else
         car='.'
         typ=4
      endif
      call drw3tx(0.2,0.,0)
      if(nbcsol.eq.3)then
        do k=1,3
          ext(k)=solut(k)*cofv
        enddo
        call flec3(pp0(1),pp0(2),pp0(3),ext(1),ext(2),ext(3),typ
     +              ,cfac,ccont)
c        call mov3to(pp0(1),pp0(2),pp0(3))
c        call lin3to(pp0(1)+ext(1)
c     +             ,pp0(2)+ext(2)
c     +             ,pp0(3)+ext(3))
c        call txt3d(car,1,pp0(1)+ext(1)
c     +                  ,pp0(2)+ext(2)
c     +                  ,pp0(3)+ext(3))

      elseif(nbcsol.eq.9)then
        do i=1,3
          do k=1,3
            ext(k)=solut(3*(i-1)+k)*cofv
          enddo
          call flec3(pp0(1),pp0(2),pp0(3),ext(1),ext(2),ext(3),typ
     +               ,cfac,ccont)
c          call mov3to(pp0(1),pp0(2),pp0(3))
c          call lin3to(pp0(1)+ext(1)
c     +               ,pp0(2)+ext(2)
c     +               ,pp0(3)+ext(3))
c          call txt3d(num(i),1,pp0(1)+ext(1)
c     +                       ,pp0(2)+ext(2)
c     +                       ,pp0(3)+ext(3))
        enddo            
      else
c        call instxt(outfil,'DRAW_FLECHE:')
c        call afftxt(outfil)
c        print*,'DRAW_FLECHE:taille de la solution non traitee',nbcsol
      endif
      end

