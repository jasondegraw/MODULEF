      subroutine lec_msh2(nfic1,nfic2,is,if,nbs,nbe,na,nf,ns
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num,status)
      integer nfic1,nfic2,is,if,nbs,nbe,na,nf,ns
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
      integer status
      real coord(3,nbs)
       include 'td2d.ins'
c=====================================================================
      integer ff(128),indx,nbss
      integer rff,ra(128),raa(3)
      integer i,j,k
      character*256 buf
      integer nusa(2,3) ! numero des 2 sommets de l'arete
      data nusa/1,2 ,2,3 ,3,1/

c     NON TRAITES:  ORIG

      status=0
c     on lit les  coord
      do j=1,nbs-is
        read(nfic1,*,err=996,end=997)(coord(k,j),k=1,3),refs(j)
        num(j)=j    ! numero original du point
      enddo
      do j=nbs-is+1,nbs
        refs(j)=0
        num(j)=0    ! numero original du point
      enddo
      do j=1,nbe
        orig(j)=0
      enddo

c     on lit les som 
      i=0                 ! adresse des faces
      do indx=1,nbe-if    !lecture des faces 
        read(nfic2,*,err=993,end=992)nbss,(ff(k),k=1,abs(nbss))
     +                                ,rff,(ra(k),k=1,abs(nbss))
        nbss=abs(nbss)
        if(nbss.le.1)then 
          print*,'ERREUR  FACE',i,' NOMBRE DE SOMMETS=',NBSS,ff(1)
          close(nfic2)
          return
        elseif(nbss.eq.2)then
c          print*,'       lire_f: la face',indx,' a 2 sommet?'
          i=i+1
          som(1,i)=ff(1)
          som(2,i)=ff(2) 
          som(3,i)=ff(1) 
          typ(i)=segment
          refe(i)=rff
          call cd_reff(reff(1,i),ra)
          flg(i)=0
          call setbit(1,flg(i),oui)
          call setbit(2,flg(i),oui)
          call setbit(3,flg(i),non)
          nume(i)=indx   ! numero original de l'element 
        elseif(nbss.eq.3)then
          i=i+1
          do  k=1,3
            som(k,i)=ff(k) 
          enddo
          typ(i)=triangle
          refe(i)=rff
          flg(i)=0
          do k=1,3
            if(ra(k) .lt. 0)then ! si ref < 0 arete pas vue
              call setbit(k,flg(i),non)
              ra(k)=0 ! on remet la ref de l'arete a une valeur acceptable
            else
              call setbit(k,flg(i),oui)
            endif
          enddo
          call cd_reff(reff(1,i),ra)
          nume(i)=indx   ! numero original de l'element 
        elseif(nbss.eq.4)then ! on cree 2 som triangulaires
          i=i+1
          som(1,i)=ff(1)
          som(2,i)=ff(2)
          som(3,i)=ff(3)
          typ(i)=triangle
          refe(i)=rff
          flg(i)=0
          raa(1)=ra(1)
          raa(2)=ra(2)
          raa(3)=0
          if(raa(1) .lt.0 )then ! si ref < 0 arete pas vue
            call setbit(1,flg(i),non)
            raa(1)=0
          else
            call setbit(1,flg(i),oui)
          endif
          if(raa(2) .lt.0 )then ! si ref < 0 arete pas vue
            call setbit(2,flg(i),non)
            raa(2)=0
          else
            call setbit(2,flg(i),oui)
          endif
          call setbit(3,flg(i),non)
          call cd_reff(reff(1,i),raa)
          nume(i)=indx     ! numero original de l'element 
          i=i+1
          som(1,i)=ff(1)
          som(2,i)=ff(3) 
          som(3,i)=ff(4)
          typ(i)=triangle
          refe(i)=rff
          flg(i)=0
          raa(1)=0
          raa(2)=ra(3)
          raa(3)=ra(4)
          call setbit(1,flg(i),non)
          if(raa(2) .lt.0 )then ! si ref < 0 arete pas vue
            call setbit(2,flg(i),non)
            raa(2)=0
          else
            call setbit(2,flg(i),oui)
          endif
          if(raa(3) .lt.0 )then ! si ref < 0 arete pas vue
            call setbit(3,flg(i),non)
            raa(3)=0
          else
            call setbit(3,flg(i),oui)
          endif
          call cd_reff(reff(1,i),raa)
          nume(i)=indx      ! numero original de l'element 
        else  ! on etoile a partir du barycentre 
c        creer un point au milieu
         is=is-1
         do k=1,3
           coord(k,nbs-is)=0.
         enddo
         do j=1,nbss
           do k=1,3
             coord(k,nbs-is)=coord(k,nbs-is)+coord(k,ff(j))
           enddo
         enddo
         do k=1,3
           coord(k,nbs-is)=coord(k,nbs-is)/nbss
         enddo
c        relie ce point a touts les coord de la face
         raa(1)=0
         raa(3)=0
         do j=1,nbss
           i=i+1
           refe(i)=rff
           typ(i)=triangle
           som(1,i)=nbs-is
           som(2,i)=ff(j)
           if(j+1.gt.nbss)then
             som(3,i)=ff(1)
           else
             som(3,i)=ff(j+1)
           endif
           flg(i)=0
           call setbit(1,flg(i),non)
           raa(2)=ra(j)
           if(raa(2) .lt.0 )then ! si ref < 0 arete pas vue
             call setbit(2,flg(i),non)
             raa(2)=0
           else
             call setbit(2,flg(i),oui)
           endif
           call setbit(3,flg(i),non)
           call cd_reff(reff(1,i),raa)
           nume(i)=indx       ! numero original de l'element 
         enddo
        endif
      enddo
      close(nfic1)
      close(nfic2)
      return  

997   continue
      buf='               END OF FILE dans lecture des points'          #FR
c     buf='               END OF FILE while reading points'             #GB
      goto 10000
996   continue
      buf='               ERREUR dans lecture des points'               #FR
c     buf='               ERREUR while reading points'                  #GB
      print*,' dernier enregistrement lu:',j
      print*,' nbs=',nbs,' is=',is,' coord=',(coord(k,j),k=1,3)
      goto 10000
993   continue
      buf='               ERREUR dans lecture des faces'                #FR
c     buf='               ERREUR while reading  faces'                  #GB
      print*,' dernier enregistrement lu:',indx
      goto 10000
992   continue
      buf='               END OF FILE dans lecture des faces'           #FR
c     buf='               END OF FILE while reading faces'              #GB

10000 continue
      close(nfic1)
      close(nfic2)
      call instxt(outfil,'LEC_MSH2 A DETECTE UNE ERREUR:')              #FR
c     call instxt(outfil,'LEC_MSH2 A DETECTED A ERROR:')                #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      end
