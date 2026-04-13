      subroutine cut_tetra(ptf,ptoc,tet,som,coord,solut1,solut2,solut3
     +      ,nbs,nbe,nbcsol,nbsol
     +      ,typag,xcoord,xsolut1,xsolut2,xsolut3,xnbs,nbso,refe)
c     coupe le tetraedre tet par le plan de coupe et renvoie dans xcoors,xsolu*
c     l'intersection
      integer ptf,tet,nbs,nbe,nbcsol(3),nbsol(3),xnbs,typag(3)
      integer som(4,nbe),nbso,ptoc,refe(nbe)
      real coord(3,nbs),solut1(1,*),solut2(3,*),solut3(9,*)
      real xcoord(3,4),xsolut1(4),xsolut2(3,4),xsolut3(9,4)
      include 'td2d.ins'
      external puisse
      real puisse
c ======================================================================
      integer im,ip,i0,icp,j,k,l,ni,nj,ptso(3)
      integer km(4),kp(4),k0(4),ii41(4),ii42(4)
      real wl(4),ci,cj,puis(4)
      real eps,cor(3)
      data eps/1.e-5/
      data ii41,ii42/1,1,2,2,   1,2,2,1/
       
      do l=1,maxref
        if(filtref(l,ptf).eq.fin) return
        if(filtref(l,ptf).eq.tous)       goto 222
        if(filtref(l,ptf).eq.refe(tet) ) goto 222
      enddo 
      return
222   continue

      im=0
      ip=0                
      i0=0
      do j=1,4 ! pour les 4 sommets
        if(itrsdb(2,ptf).eq.deformee)then
          do k=1,dimfen(ptf)
            cor(k)=coord(k,som(j,tet))
     +            +solut2(k,som(j,tet))*cofdef(ptf)*(10.**echdef(ptf))
          enddo
          puis(j)=puisse(ptf,cor,nbs)
        else
          puis(j)=puisse(ptf,coord(1,som(j,tet)),nbs)
        endif
        if(puis(j).lt.eps)then
          im=im+1
          km(im)=j
        elseif(puis(j).gt.eps)then
          ip=ip+1
          kp(ip)=j
        else
          i0=i0+1
          k0(i0)=j
        endif
        wl(j)=abs(puis(j))
      enddo
      if(ip.eq.2.and.im.eq.2)then
        xnbs=4     ! l'intersection est un quadrangle 
        do icp=1,xnbs
          l=km(ii41(icp))
          j=kp(ii42(icp))
          ci=wl(j)/(wl(l)+wl(j))
          cj=wl(l)/(wl(l)+wl(j))
          ni=som(l,tet)
          nj=som(j,tet)
          do k=1,3     ! coordonnees des points d'intersection
            if(itrsdb(2,ptf).eq.deformee)then
              xcoord(k,icp)=(coord(k,ni)
     +                 +solut2(k,ni)*cofdef(ptf)*(10.**echdef(ptf)))*ci
     +                    +(coord(k,nj)
     +                 +solut2(k,nj)*cofdef(ptf)*(10.**echdef(ptf)))*cj
            else
              xcoord(k,icp)=coord(k,ni)*ci + coord(k,nj)*cj
            endif
          enddo
          do nbso=1,3
            ptso(nbso)=ptsolu(nbso,ptoc)
            if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)
     +      then
              if(typag(nbso).eq.solu_som)then
                do k=1,nbcsol(nbso)    ! solution aux points d'intersection
                  if(nbso.eq.1)then
                    xsolut1(icp)=solut1(k,ni)*ci+solut1(k,nj)*cj
                  elseif(nbso.eq.2)then
                    xsolut2(k,icp)=solut2(k,ni)*ci+solut2(k,nj)*cj
                  elseif(nbso.eq.3)then
                    xsolut3(k,icp)=solut3(k,ni)*ci+solut3(k,nj)*cj
                  endif
                enddo
              endif
            endif
          enddo
        enddo
        do nbso=1,3
          ptso(nbso)=ptsolu(nbso,ptoc)
          if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)
     +    then
            if(typag(nbso).eq.solu_elm)then
              do k=1,nbcsol(nbso)    ! solution aux points d'intersection
                if(nbso.eq.1)then
                  xsolut1(1)=solut1(k,tet)
                elseif(nbso.eq.2)then
                  xsolut2(k,1)=solut2(k,tet)
                elseif(nbso.eq.3)then
                  xsolut3(k,1)=solut3(k,tet)
                endif
              enddo
            endif
          endif
        enddo
      else
        xnbs=0
        if(ip.eq.1.and.im.eq.3)then
          l=kp(1)
        elseif(im.eq.1.and.ip.eq.3)then
          l=km(1)
        elseif(i0.eq.1)then
          if(im.ne.0.and.ip.ne.0)then
            l=km(1)
          else
            return
          endif
        elseif(i0.eq.2)then
          if(im.eq.1.and.ip.eq.1)then
            l=km(1)
          else
            return
          endif
        elseif(i0.eq.3)then
          if(ip.ne.0)then
            l=kp(1)
          else
            l=km(1)
          endif
        else
          return
        endif
        ni=som(l,tet)
        do j=1,4
          if(j.ne.l)then
            xnbs=xnbs+1
            nj=som(j,tet)
            ci=wl(j)/(wl(l)+wl(j))
            cj=wl(l)/(wl(l)+wl(j))
            do k=1,3     ! coordonnees des points d'intersection
              if(itrsdb(2,ptf).eq.deformee)then
                xcoord(k,xnbs)=(coord(k,ni)
     +                 +solut2(k,ni)*cofdef(ptf)*(10.**echdef(ptf)))*ci
     +                        +(coord(k,nj)
     +                 +solut2(k,nj)*cofdef(ptf)*(10.**echdef(ptf)))*cj
              else
                xcoord(k,xnbs)=coord(k,ni)*ci + coord(k,nj)*cj
              endif
            enddo
            do nbso=1,3
            ptso(nbso)=ptsolu(nbso,ptoc)
            if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)
     +      then
            if(typag(nbso).eq.solu_som)then
              do k=1,nbcsol(nbso)    ! solution aux points d'intersection
                if(nbso.eq.1)then
                  xsolut1(xnbs)=solut1(k,ni)*ci+solut1(k,nj)*cj
                elseif(nbso.eq.2)then
                  xsolut2(k,xnbs)=solut2(k,ni)*ci+solut2(k,nj)*cj
                elseif(nbso.eq.3)then
                  xsolut3(k,xnbs)=solut3(k,ni)*ci+solut3(k,nj)*cj
                endif
              enddo
            endif
            endif
            enddo
          endif
        enddo
        do nbso=1,3
        ptso(nbso)=ptsolu(nbso,ptoc)
        if(ptso(nbso).gt.0.and.itrsdb(nbso,ptf).ne.no_interprete)
     +  then
        if(typag(nbso).eq.solu_elm)then
          do k=1,nbcsol(nbso)    ! solution aux points d'intersection
            if(nbso.eq.1)then
              xsolut1(1)=solut1(k,tet)
            elseif(nbso.eq.2)then
              xsolut2(k,1)=solut2(k,tet)
            elseif(nbso.eq.3)then
              xsolut3(k,1)=solut3(k,tet)
            endif
          enddo
        endif
        endif
        enddo
      endif
      end
