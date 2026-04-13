      subroutine convtv(solut,dim,nbs,vect,val,isi)
      integer dim,nbs,isi
      real solut(dim,dim,nbs),vect(dim,nbs),val(nbs)

      real xv1,yv1,mv,mx,valp(3),vctp(3,3),t(6)
      double precision valpd(3),vctpd(3,3),td(6)
      real vp(2)
      integer i,j,k,l,ires,rec(3)

      do i=1,nbs
        if(dim.eq.2)then
          t(1)=solut(1,1,i)
          t(2)=solut(2,1,i)
          t(3)=solut(2,2,i)
          t(4)=solut(1,2,i)
          call vpm2dr(t,vp(1),vp(2),xv1,yv1,ires)
          if(ires.ne.0)goto 1
          if(abs(vp(1)).ge.abs(vp(2)))then   !  xv1,yv1 associe a valp(1)
            valp(1)=vp(1)
            vctp(1,1)=xv1
            vctp(2,1)=yv1
            valp(2)=vp(2)
            vctp(1,2)=-yv1
            vctp(2,2)= xv1
          else                       ! xv1,yv1 associe a valp(2)
            valp(1)=vp(2)
            vctp(1,1)=xv1
            vctp(2,1)=yv1
            valp(2)=vp(1)
            vctp(1,2)=-yv1
            vctp(2,2)= xv1
          endif
        else
          l=7
          do j=3,1,-1
            do k=j,1,-1
              l=l-1
              td(l)=solut(k,j,i)
            enddo
          enddo
          call vam3dd(td,valpd,ires)
          if(ires.ne.0)goto 1
          call vpm3dd(td,valpd,vctpd,ires)
          if(ires.ne.0)goto 1
          do j=1,3
            valp(j)=valpd(j)
            do k=1,3
              vctp(k,j)=vctpd(k,j)
            enddo
          enddo
        endif
c       ordonne les valeurs propres        
        do j=1,dim
          rec(j)=j
        enddo
        call heap(valp,rec,dim)
        val(i)=valp(isi)
        do j=1,dim
          vect(j,i)=vctp(j,rec(isi))
        enddo
        mv=vect(1,1)**2
        mx=abs(valp(1))
        do j=2,dim
          mv=mv+vect(j,i)**2
          mx=max(mx,abs(valp(j)))
        enddo
        mv=sqrt(mv)
        do j=1,dim
          vect(j,i)=mx*vect(j,i)/mv
        enddo
1       continue
      enddo
      end
