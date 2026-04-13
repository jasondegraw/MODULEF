      subroutine ecr_amdba3(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m)
      character*4 typob
      integer dimob,nbs,nbe
      real coor(3,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin
      integer m(*)

      include 'ppyg_typ.ins'
      integer i,j,k,l_out,nfic,nbfac,refff(10),tag,status
      character*255 nomout
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)

      print*,'ECR_amdba3 "',dimob,',',typob,'" skin',skin
     +      ,' SUR    "',nomout(1:l_out),'.amdba3"'
      if(dimob.ne.3  .or. skin)then
        print*,'Ecriture impossible de "',nomout(1:l_out)               #FR
     +      ,'.amdba3"   car dimobj=',dimob,' et skin=',skin            #FR
c       print*,'Impossible write of "',nomout(1:l_out)                  #GB
c    +      ,'.amdba3"   because dimobj=',dimob,' and skin=',skin       #GB
        print*,'  need: dimob=3  &  no skin'
        return
      endif
      call trunit(nfic)     ! pour les points 
      call ouvrir(nfic,nomout(1:l_out)//'.amdba3'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_amdba3  ERREUR SUR OPEN de "'                       #FR
c       print*,'ECR_amdba3  ERROR WHILE OPENNING  "'                    #GB
     +                    ,nomout(1:l_out)//'.amdba3','"'
        return
      endif

c     comptage des faces frontieres
      tag=0
      call aldyalc(m,nbe,tag,'ECR_amdba3 tag')
        if(tag.eq.0)goto 999
      do i=1,nbe
        m(tag+i-1)=0
      enddo
      nbfac=0
      do i=1,nbe
        if(m(tag+i-1) .lt. 1)then
          m(tag+i-1)=1
          do k=1,4   ! pour tous les voisins
            if(vois(k,i).eq.0)then
              nbfac=nbfac+1
            elseif(refe(abs(vois(k,i))) .ne. refe(i))then
              nbfac=nbfac+1
              print*,'ELEMENT DE REF DIFFERENTES k',k,' i',i,' refe'
     +                 ,refe(i),refe(abs(vois(k,i)))
            endif
          enddo
        endif
      enddo
      write(nfic,*)nbs,nbe,nbfac
      do i=1,nbs
        write(nfic,*)(coor(k,i),k=1,3)
      enddo
      do i=1,nbe
        write(nfic,*)(som(k,i),k=1,4)
      enddo
      do i=1,nbe
        if(m(tag+i-1) .lt. 2)then
          m(tag+i-1)=2
          do k=1,4
            if(vois(k,i).eq.0)then
              call dc_reff(reff(1,i),refff)
              write(nfic,*) refff(6+k)     ! ref de la  face
            elseif(refe(abs(vois(k,i))) .ne. refe(i))then
              call dc_reff(reff(1,i),refff)
              write(nfic,*) refff(6+k)     ! ref de la  face
            endif
          enddo
        endif
      enddo
      do i=1,nbe
        if(m(tag+i-1) .lt. 3)then
          m(tag+i-1)=3
          do k=1,4
            if(vois(k,i).eq.0)then
              write(nfic,*) (som(nusf(j,k),i),j=1,3)     ! sommets de la face
            elseif(refe(abs(vois(k,i))) .ne. refe(i))then
              write(nfic,*) (som(nusf(j,k),i),j=1,3)     ! sommets de la face
            endif
          enddo
        endif
      enddo
      call aldydl(m,tag)
      close(nfic)
      return

999   continue
      print*,'ECR_amdba3 :ERREUR ALLOCATION'                            #FR
c     print*,'ECR_amdba3 :ERROR WHILE ALLOCATE'                         #GB
      close(nfic)
      end
