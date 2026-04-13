      subroutine v_tetra(ptf,val,som,coord,solut,nbs
     +      ,xcoord,xnbs)
c     coupe le tetraedre som par l'iso de valeur val et renvoie dans xcoors
c     l'intersection
      integer ptf,nbs,xnbs
      integer som(4)
      real val,coord(3,nbs),xcoord(3,4),solut(4)
c ======================================================================
      integer im,ip,i0,icp,i,j,k,ni,nj
      integer km(4),kp(4),k0(4),ii41(4),ii42(4)
      real ci,cj,wl(4)
      data ii41/1,1,2,2/
      data ii42/1,2,2,1/
        
      im=0
      ip=0
      i0=0
      do j=1,4 ! pour les 4 sommets
        if(solut(j).le.val)then
          im=im+1
          km(im)=j
        elseif(solut(j).gt.val)then
          ip=ip+1
          kp(ip)=j
        elseif(solut(j).eq.val)then
          i0=i0+1
          k0(i0)=j
        endif
        wl(j)=abs(solut(j)-val)
      enddo
c      if(i0.gt.0)then
c        print*,'i0=',i0,' k0=',(k0(j),j=1,i0)
c      endif
      if(ip.eq.2.and.im.eq.2)then
        xnbs=4     ! l'intersection est un quadrangle 
        do icp=1,xnbs
          i=km(ii41(icp))
          j=kp(ii42(icp))
          ci=wl(j)/(wl(i)+wl(j))
          cj=wl(i)/(wl(i)+wl(j))
          ni=som(i)
          nj=som(j)
          do k=1,3     ! coordonnees des points d'intersection
            xcoord(k,icp)=coord(k,ni)*ci+coord(k,nj)*cj
          enddo
        enddo
      else
        xnbs=0
        if(ip.eq.1.and.im.eq.3)then
          i=kp(1)
        elseif(im.eq.1.and.ip.eq.3)then
          i=km(1)
        else
          return
        endif
        ni=som(i)
        do j=1,4
          if(j.ne.i)then
            xnbs=xnbs+1
            nj=som(j)
            ci=wl(j)/(wl(i)+wl(j))
            cj=wl(i)/(wl(i)+wl(j))
            do k=1,3     ! coordonnees des points d'intersection
              xcoord(k,xnbs)=coord(k,ni)*ci+coord(k,nj)*cj
            enddo
          endif
        enddo
      endif
      end
