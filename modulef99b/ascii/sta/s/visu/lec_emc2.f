      subroutine lec_emc2(typel,nfic2,nbs,nbe,na,nf,ns,if
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num
     + ,count,solut3,solut4,solut5,solut6,status)
      integer nfic2,nbs,nbe,na,nf,ns,if,typel
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs),count(nbs)
      integer status
      real coord(2,nbs)
      real solut3(2,nbe),solut4(2,nbs)   ! vecteur 
      real solut5(4,nbe),solut6(4,nbs)   ! tenseur
      include 'td2d.ins'
c=====================================================================
      integer i,j,k,l,i1,i2,jj,nbss,ff(4),rff,indx
      integer typp,nbelm,nbt,nbq
      character*256 buf
      real dd
      integer nusa(2,3) ! numero des 2 sommets de l'arete
      integer next2(2)
      data nusa/2,3 ,3,1 ,1,2/
      data next2/2,1/

c     NON TRAITES:  ORIG

      status=0
      
      do i=1,nbs
        num(i)=i    ! numero original du point
        refs(i)=0
      enddo
      do i=1,nbe
        refe(i)=0
        orig(i)=i
      enddo
      do i=1,nbe  
        reff(1,i)=0
        reff(2,i)=0
        typ(i)=triangle
        flg(i)=0
        call setbit(1,flg(i),oui)
        call setbit(2,flg(i),oui)
        call setbit(3,flg(i),oui)
        nume(i)=i   ! numero original de l'element 
      enddo
      if(typel.eq.1)then  ! AM_FMT
c        print*,' on lit les som ( faces )'
        read(nfic2,*,err=993,end=992)((som(k,i),k=1,3),i=1,nbe)
c        print*,' on lit les  coord'
        read(nfic2,*,err=996,end=997)((coord(k,i),k=1,2),i=1,nbs)
c        print*,' on lit les refs des triangles'
        read(nfic2,*,err=994,end=995)(refe(i),i=1,nbe)
c        print*,' on lit les refs des sommets'
        read(nfic2,*,err=994,end=995)(refs(i),i=1,nbs)
      elseif(typel.eq.2)then  ! AMDBA
c        print*,' on lit les  coord'
        read(nfic2,*,err=996,end=997)
     +                 (jj,(coord(k,i),k=1,2),refs(i),i=1,nbs)
c        print*,' on lit les som ( faces )'
        read(nfic2,*,err=993,end=992)
     +                 (jj,(som(k,i),k=1,3),refe(i),i=1,nbe)
      elseif(typel.eq.3)then  ! AM
        read(nfic2,err=993,end=992)
     +    ((som(k,i),k=1,3),i=1,nbe)
     +   ,((coord(k,i),k=1,2),i=1,nbs)
     +   ,(refe(i),i=1,nbe)
     +   ,(refs(i),i=1,nbs)
      elseif(typel.eq.4)then  ! FMT
c        print*,' on lit les som ( faces )'
        i=0
        do indx=1,nbe-if
          read(nfic2,*,err=993,end=992)nbss,(ff(k),k=1,nbss),rff
          if(nbss.eq.2)then
            i=i+1
            som(1,i)=ff(1)
            som(2,i)=ff(2) 
            som(3,i)=ff(1) 
            orig(i)=i
            typ(i)=segment
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),oui)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),non)
            nume(i)=indx   ! numero original de l'element 
          elseif(nbss.eq.3)then
            i=i+1
            som(1,i)=ff(1)
            som(2,i)=ff(2) 
            som(3,i)=ff(3) 
            orig(i)=i
            typ(i)=triangle
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),oui)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),oui)
            nume(i)=indx   ! numero original de l'element 
          elseif(nbss.eq.4)then
            i=i+1
            do  k=1,3
              som(k,i)=ff(k) 
            enddo
            orig(i)=i
            typ(i)=triangle
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),oui)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),non)
            nume(i)=indx   ! numero original de l'element 
            i=i+1
            orig(i)=i-1
            som(1,i)=ff(1)
            som(2,i)=ff(3) 
            som(3,i)=ff(4)
            typ(i)=triangle
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),non)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),oui)
            nume(i)=indx   ! numero original de l'element 
          else
            print*,'ERREUR Mauvais nombre de sommets',nbss
          endif
        enddo
c        print*,' on lit les  coord'
        do i=1,nbs
          read(nfic2,*,err=996,end=997) (coord(k,i),k=1,2),refs(i)
        enddo
      elseif(typel.eq.5)then ! format  FTQ
        rewind(nfic2)
        read(nfic2,*) nbss,nbelm,nbt,nbq
c        print*,' on lit les som ( faces )'
        i=0
        do indx=1,nbelm
          read(nfic2,*,err=993,end=992) typp,(ff(k),k=1,typp),rff
          if(typp.eq.3)then
            i=i+1
            orig(i)=i
            typ(i)=triangle
            som(1,i)=ff(1)
            som(2,i)=ff(2)
            som(3,i)=ff(3)
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),oui)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),oui)
            nume(i)=indx   ! numero original de l'element 
          else
            i=i+1
            orig(i)=i
            typ(i)=triangle
            som(1,i)=ff(1)
            som(2,i)=ff(2)
            som(3,i)=ff(3)
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),oui)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),non)
            nume(i)=indx   ! numero original de l'element 
            i=i+1
            orig(i)=i-1
            typ(i)=triangle
            som(1,i)=ff(1)
            som(2,i)=ff(3)
            som(3,i)=ff(4)
            refe(i)=rff
            flg(i)=0
            call setbit(1,flg(i),non)
            call setbit(2,flg(i),oui)
            call setbit(3,flg(i),oui)
            nume(i)=indx   ! numero original de l'element 
          endif
        enddo
c        print*,' on lit les  coord'
        read(nfic2,*,err=996,end=997)
     +         ((coord(k,i),k=1,2),refs(i),i=1,nbs)
      endif
11111   continue
      close(nfic2)
      
      if(infile.eq.oui)then
        return
      endif 

      do i=1,nbs
        count(i)=non
        do k=1,2
          solut4(k,i)=0.
        enddo
        solut6(1,i)=1.
        solut6(2,i)=1.
        solut6(3,i)=1.
        solut6(4,i)=-1.
      enddo
      do i=1,nbe   ! pour chaque element 
        do l=1,3   ! pour chaque arete 
          i1=som(nusa(1,l),i)
          i2=som(nusa(2,l),i)
          dd=sqrt( (coord(1,i1)-coord(1,i2))**2
     +            +(coord(2,i1)-coord(2,i2))**2)
          count(i1)=count(i1)+1
          count(i2)=count(i2)+1
c         creation de la solution "EM2W"; solution vectorielle associee a chaque sommets 
          do k=1,2
            solut4(k,i1)=solut4(k,i1)+coord(k,i2)-coord(k,i1)
            solut4(k,i2)=solut4(k,i2)+coord(k,i1)-coord(k,i2)
          enddo
c         creation de la solution "EM2U"; solution tensorielle associee a chaque sommets 
          do k=1,2
            solut6(k,i1)=solut6(k,i1)+coord(k,i2)-coord(k,i1)
            solut6(k,i2)=solut6(k,i2)+coord(k,i1)-coord(k,i2)
          enddo
          solut6(3,i1)=solut6(2,i1)
          solut6(3,i2)=solut6(2,i2)
          solut6(4,i1)=solut6(4,i1)+coord(1,i2)-coord(1,i1)
          solut6(4,i2)=solut6(4,i2)+coord(1,i1)-coord(1,i2)
          if(solut6(1,i1)*solut6(4,i1)
     +      -solut6(2,i1)*solut6(3,i1).gt.0.)then   ! pour avoir des valeurs propres de signe oposees
            solut6(4,i1)=-solut6(4,i1)
          endif
          if(solut6(1,i2)*solut6(4,i2)
     +      -solut6(2,i2)*solut6(3,i2).gt.0.)then   ! pour avoir des valeurs propres de signe oposees
            solut6(4,i2)=-solut6(4,i2)
          endif
        enddo
      enddo
      do i=1,nbs
        if(count(i).gt.0)then
          do k=1,2
            solut4(k,i)=solut4(k,i)/count(i)
          enddo
          do k=1,4
            solut6(k,i)=solut6(k,i)/count(i)
          enddo
          if(solut6(1,i).gt.0.)then     ! pour avoir des valeurs propres de signe oposees
            solut6(4,i)=-abs(solut6(4,i))
          else
            solut6(4,i)= abs(solut6(4,i))
          endif
        endif
      enddo
      do i=1,nbe
        do k=1,2
          solut3(k,i)=0.
        enddo
        do k=1,4
          solut5(k,i)=0.
        enddo
        do l=1,3 
c         creation de la solution "EM2V"; solution vectorielle associee a chaque elements 
          do k=1,2
            solut3(k,i)=solut3(k,i)+solut4(k,som(l,i))
          enddo
c         creation de la solution "EM2T"; solution tensorielle associee a chaque elements 
          do k=1,4
            solut5(k,i)=solut5(k,i)+solut6(k,som(l,i))
          enddo
        enddo
        do k=1,2
          solut3(k,i)=solut3(k,i)/3.
        enddo
        do k=1,4
          solut5(k,i)=solut5(k,i)/3.
        enddo
      enddo
      return  

997   continue
      buf='               END OF FILE dans lecture des points'          #FR
c     buf='               END OF FILE while reading points'             #GB
      goto 10000
996   continue
      buf='               ERREUR dans lecture des points'               #FR
c     buf='               ERREUR while reading points'                  #GB
      goto 10000
995   continue
      buf='               END OF FILE dans lecture des refs'            #FR
c     buf='               END OF FILE while reading  refs'              #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      goto 11111
994   continue
      buf='               ERREUR dans lecture des refs'                 #FR
c     buf='               ERREUR while reading refs'                    #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      goto 11111
993   continue
      buf='               ERREUR dans lecture des faces'                #FR
c     buf='               ERREUR while reading  faces'                  #GB
      goto 10000
992   continue
      buf='               END OF FILE dans lecture des faces'           #FR
c     buf='               END OF FILE while reading faces'              #GB

10000 continue
      close(nfic2)
      call instxt(outfil,'LEC_EMC2 A DETECTE UNE ERREUR:')              #FR
c     call instxt(outfil,'LEC_EMC2 A DETECTED A ERROR:')                #GB
      call instxt(outfil,buf)
      call afftxt(outfil)
      call dring
      status=1
      end
