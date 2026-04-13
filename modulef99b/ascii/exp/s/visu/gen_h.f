      subroutine gen_h(pto1,dim,nbs,nbe,coord,som,typ,solut,count)
      integer dim,nbs,nbe,pto1
      integer som(4,nbe),typ(nbe),count(nbs)
      real coord(dim,nbs),solut(nbs)
      include 'td2d.ins'
      include 'bds.ins'
c=====================================================================
      integer i,k,l,i1,i2
      real dd
      integer adhmin,adhmax
      integer nusa3(2,6) ! numero des 2 sommets de l'arete d'un tetraedre
      integer next3(3),next2(2)
      data next3/2,3,1/
      data next2/2,1/
      data nusa3/1,2, 1,3, 1,4, 2,3, 2,4, 3,4/
      
c      print*,'nbs=',nbs,' nbe=',nbe
      call aldyalc(m,nbs,adhmin,'hmin work')
        if(adhmin.le.0)then
          return
        endif
      call aldyalc(m,nbs,adhmax,'hmax work')
        if(adhmax.le.0)then
          call aldydl(m,adhmin) 
          return
        endif


      do i=1,nbs
        xm(adhmin+i-1)=infini
        xm(adhmax+i-1)=-infini
        count(i)=0
CC        solut(i)=0.
      enddo
      do i=1,nbe
        if(typ(i).eq.tetraedre)then
          do l=1,6   ! pour chaque arete 
            i1=som(nusa3(1,l),i)
            i2=som(nusa3(2,l),i)
            dd=sqrt( (coord(1,i1)-coord(1,i2))**2
     +              +(coord(2,i1)-coord(2,i2))**2
     +              +(coord(3,i1)-coord(3,i2))**2  )
            xm(adhmin+i1-1)=min(xm(adhmin+i1-1),dd)
            xm(adhmax+i1-1)=max(xm(adhmax+i1-1),dd)
            xm(adhmin+i2-1)=min(xm(adhmin+i2-1),dd)
            xm(adhmax+i2-1)=max(xm(adhmax+i2-1),dd)
c           creation de la solution associee SOLH  ( le h local en chaque point 
CC            solut(i1)=solut(i1)+dd
            count(i1)=count(i1)+1
CC            solut(i2)=solut(i2)+dd
            count(i2)=count(i2)+1
          enddo
        else
          do l=1,typ(i)
            i1=som(l,i)
            if(typ(i).eq.triangle)then
              i2=som(next3(l),i)
            elseif(typ(i).eq.segment)then
              i2=som(next2(l),i)
            endif
            dd=0.
            do k=1,dim
              dd=dd+(coord(k,i1)-coord(k,i2))**2
            enddo
            dd=sqrt(dd)
            xm(adhmin+i1-1)=min(xm(adhmin+i1-1),dd)
            xm(adhmax+i1-1)=max(xm(adhmax+i1-1),dd)
            xm(adhmin+i2-1)=min(xm(adhmin+i2-1),dd)
            xm(adhmax+i2-1)=max(xm(adhmax+i2-1),dd)
c           creation de la solution associee SOLH  ( le h local en chaque point 
CC            solut(i1)=solut(i1)+dd
            count(i1)=count(i1)+1
CC            solut(i2)=solut(i2)+dd
            count(i2)=count(i2)+1
          enddo
        endif
      enddo
      extrem(1,1,pto1)=infini
      extrem(2,1,pto1)=-infini
      do i=1,nbs
        if(count(i).gt.0)then
CC          solut(i)=solut(i)/count(i)  ! moyenne arithmetique des valeurs
          solut(i)=sqrt(xm(adhmin+i-1)*xm(adhmax+i-1)) ! moyenne geometrique des valeurs extrema
        endif
        extrem(1,1,pto1)=min(extrem(1,1,pto1),solut(i))
        extrem(2,1,pto1)=max(extrem(2,1,pto1),solut(i))
      enddo
      call aldydl(m,adhmin) 
      call aldydl(m,adhmax) 
      end
