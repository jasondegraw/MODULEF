      subroutine ecr_am_fmt(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m,bin)
      character*4 typob
      integer dimob,nbs,nbe
      real coor(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin,bin
      integer m(*)

      include 'ppyg_typ.ins'
      integer i,j,k,l_out,nfic1,nbt
      integer status
      character*255 nomout
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)
      print*,'ECR_am_fmt "',dimob,',',typob,'" skin',skin,' bin',bin
     +      ,' SUR    "',nomout(1:l_out),'.am[_fmt]"'
      if(dimob.ne.2)then
        print*,'Ecriture impossible de "',nomout(1:l_out)               #FR
     +      ,'.am[_fmt]"   car dimobj=',dimob,' doit etre 2'            #FR
c       print*,'Impossible write of "',nomout(1:l_out)                  #GB
c    +      ,'.am[_fmt]"   because dimobj=',dimob,' must be 2'          #GB
        print*,'  need: dimob=2'
        return
      endif 
      nbt=0
      do i=1,nbe
        if(typ(i).eq.triangle)then   ! triangles
          nbt=nbt+1
        endif
      enddo
      if(nbt.eq.0)then
        print*,'ECR_am_fmt  ERREUR PAS DE TRIANGLES'                    #FR
c       print*,'ECR_am_fmt  ERROR NO TRIANGLES'                         #GB
        return
      endif

      call trunit(nfic1)     
      if(bin)then
        call ouvrir(nfic1,nomout(1:l_out)//'.am'                       
     +        ,'UNFORMATTED',0,status)
      else
        call ouvrir(nfic1,nomout(1:l_out)//'.am_fmt'                       
     +        ,'FORMATTED',0,status)
      endif
      if(status.ne.0)then
        print*,'ECR_am_fmt  ERREUR SUR OPEN de "'                       #FR
c       print*,'ECR_am_fmt  ERROR WHILE OPENNING  "'                    #GB
     +                    ,nomout(1:l_out)//'.am[_fmt]','"'
        return
      endif
      if(bin)then
        write(nfic1) nbs, nbe 
        write(nfic1)((som(k,i),k=1,3),i=1,nbe)
        write(nfic1)((coor(k,i),k=1,2),i=1,nbs)
        write(nfic1)(refe(i),i=1,nbe)
        write(nfic1)(refs(i),i=1,nbs)
      else
        write(nfic1,*) nbs, nbt 
        do i=1,nbe
          if(typ(i).eq.triangle)then   ! triangles
            write(nfic1,*)(som(k,i),k=1,3)
          endif
        enddo
        do i=1,nbs
           write(nfic1,*)(coor(k,i),k=1,2)
        enddo
        do i=1,nbt
          if(typ(i).eq.triangle)then   ! triangles
             write(nfic1,*)refe(i)
          endif
        enddo
        do i=1,nbs
           write(nfic1,*)refs(i)
        enddo
      endif
      close(nfic1)
      end
