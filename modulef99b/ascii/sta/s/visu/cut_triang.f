      subroutine cut_triang(i,nbsom,ptso,puis,p,bary,coord
     + ,solut1,solut2,solut3,nbs
     + ,typag,nbcsol,nbsol,xcoord,xsolut1,xsolut2,xsolut3,xnbs
     +    ,dim,nbso)
      integer i,nbsom,ptso(3),dim,p(dim),typag(3),nbs,nbcsol(3)
      integer xnbs,nbsol(3),nbso
      real puis(dim),bary(dim),coord(dim,nbs)
      real solut1(1,*),solut2(3,*),solut3(9,*)
      real xcoord(dim,4),xsolut1(4),xsolut2(3,4),xsolut3(9,4)
c     out:
c      xcoord,xsolut1,xsolut2,xsolut3,xnbs,bary
       include 'td2d.ins'
c ======================================================================
      integer j,k,l,next3(3)
      real pp
      data next3/2,3,1/

      xnbs=0
      do k=1,dim
        bary(k)=0.
      enddo
      do j=1,nbsom
        if(puis(j).lt.0.)then
          xnbs=xnbs+1 !  nombre de sommets  
          do k=1,dim
            xcoord(k,xnbs)=coord(k,p(j))
          enddo
          do k=1,dim
            bary(k)=bary(k)+xcoord(k,xnbs)
          enddo
          do nbso=1,3
          if(typag(nbso).eq.solu_som)then    ! solution aux sommets
            do l=1,nbcsol(nbso)
              if(nbso.eq.1)then
                xsolut1(xnbs)=solut1(l,p(j))
              elseif(nbso.eq.2)then
                xsolut2(l,xnbs)=solut2(l,p(j))
              elseif(nbso.eq.3)then
                xsolut3(l,xnbs)=solut3(l,p(j))
              endif
            enddo
          elseif(typag(nbso).eq.solu_elm)then ! solution aux elements
            do l=1,nbcsol(nbso)
              if(nbso.eq.1)then
                xsolut1(1)=solut1(l,i)
              elseif(nbso.eq.2)then
                xsolut2(l,1)=solut2(l,i)
              elseif(nbso.eq.3)then
                xsolut3(l,1)=solut3(l,i)
              endif
            enddo
          endif
          enddo
        endif
        if(puis(j)*puis(next3(j)).lt.0.)then 
          pp=abs(puis(j))+abs(puis(next3(j)))
          xnbs=xnbs+1
          do k=1,dim
            xcoord(k,xnbs)=(1./pp)*
     +            ( abs(puis(next3(j)))*coord(k,p(j))
     +             +abs(puis(j))*coord(k,p(next3(j))) )
          enddo
          do k=1,dim
            bary(k)=bary(k)+xcoord(k,xnbs)  
          enddo
          do nbso=1,3
          if(ptso(nbso).gt.0)then
            if(typag(nbso).eq.solu_som)then    ! solution aux sommets
              do l=1,nbcsol(nbso)
                if(nbso.eq.1)then
                  xsolut1(xnbs)=(1./pp)*
     +                ( abs(puis(next3(j)))*solut1(l,p(j))
     +                 +abs(puis(j))*solut1(l,p(next3(j))) )
                elseif(nbso.eq.2)then
                  xsolut2(l,xnbs)=(1./pp)*
     +                ( abs(puis(next3(j)))*solut2(l,p(j))
     +                 +abs(puis(j))*solut2(l,p(next3(j))) )
                elseif(nbso.eq.3)then
                  xsolut3(l,xnbs)=(1./pp)*
     +                ( abs(puis(next3(j)))*solut3(l,p(j))
     +                 +abs(puis(j))*solut3(l,p(next3(j))) )
                endif
              enddo
            elseif(typag(nbso).eq.solu_elm)then ! solution aux elements
              do l=1,nbcsol(nbso)
                if(nbso.eq.1)then
                  xsolut1(1)=solut1(l,i)
                elseif(nbso.eq.2)then
                  xsolut2(l,1)=solut2(l,i)
                elseif(nbso.eq.3)then
                  xsolut3(l,1)=solut3(l,i)
                endif
              enddo
            endif
          endif
          enddo
        endif
      enddo
      if(xnbs.gt.0)then
        do k=1,dim
          bary(k)=bary(k)/xnbs
        enddo
      endif
c      print*,'cut_triang: xnbs=',xnbs
c      do j=1,xnbs
c        print*,'   xsolut1=', xsolut1(j)
c        print*,'   xsolut2=',(xsolut2(k,j),k=1,nbcsol(nbso))
c        print*,'   xsolut3=',(xsolut3(k,j),k=1,nbcsol(nbso))
c      enddo
      end
