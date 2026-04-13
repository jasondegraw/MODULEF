      subroutine drwtens(p0,nue,nuf,ptf,dim
     +      ,coord,som,nbs,nbe
     +      ,solut2,nbcsol,nbsol
     +      ,solut2e,nbesol,typag)

      integer ptf,nue,nuf,nbs,nbe,dim,nbcsol,nbsol,nbesol,typag
      real p0(dim)
      real coord(dim,nbs),solut2(nbcsol,nbsol),solut2e(nbcsol,nbesol)
      integer som(4,nbe)
      include 'td2d.ins'
c ======================================================================
      integer k,ires,colfnd,coltxt
      integer pt1,pt2,pt3,pt4
      real t1(9),t2(9),t3(9),t4(9)
      real p1(3),p2(3),p3(3),p4(3)
      real t0(9),tt(4)
      real vp1,vp2,xv1,yv1
      double precision cb(4)
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      
      if(dim.eq.2)then 
        pt1=som(1,nue)
        pt2=som(2,nue)
        pt3=som(3,nue)
      else
        pt1=som(nusf(1,nuf),nue)
        pt2=som(nusf(2,nuf),nue)
        pt3=som(nusf(3,nuf),nue)
        pt4=som(nuf,nue)
      endif
      do k=1,dim
        p1(k)= coord(k,pt1)
        p2(k)= coord(k,pt2)
        p3(k)= coord(k,pt3)
        if(dim.eq.3)p4(k)= coord(k,pt4)
      enddo
      if(typag.eq.solu_som)then
        do k=1,nbcsol
          t1(k)=solut2(k,pt1)
          t2(k)=solut2(k,pt2)
          t3(k)=solut2(k,pt3)
          if(dim.eq.3)t4(k)=solut2(k,pt4)
        enddo
      else
        do k=1,nbcsol
          t1(k)=solut2e(k,nue)
          t2(k)=solut2e(k,nue)
          t3(k)=solut2e(k,nue)
          if(dim.eq.3)t4(k)=solut2e(k,nue)
        enddo
      endif
      if(dim.eq.2)then
c       coordonnees barycentrique de P0
        call cbary3(p1,p2,p3,p0,cb)
c       tenseur en p0
        do k=1,dim*dim
          t0(k)=t1(k)*cb(1)+t2(k)*cb(2)+t3(k)*cb(3)
        enddo
        tt(1)=t0(1)
        tt(2)=t0(2)
        tt(3)=t0(4)
        tt(4)=t0(2)
        call vpm2dr(tt,vp1,vp2,xv1,yv1,ires)
        if(ires.ne.0)return
        call tens2(p0,t0,ptf)
      else
c       coordonnees barycentrique de P0
        call cbary4(p1,p2,p3,p4,p0,cb)
c       tenseur en p0
        do k=1,dim*dim
          t0(k)=t1(k)*cb(1)+t2(k)*cb(2)+t3(k)*cb(3)+t4(k)*cb(4)
        enddo
        call colbut(ptecran,colfnd,coltxt)
        call tens3(p0,t0,ptf,colfac(ptf),coltrt(ptf))
      endif
      end
