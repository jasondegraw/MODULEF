      subroutine ecr_amdba(typob,dimob,nbs,nbe,coor,som,typ,vois
     +       ,refe,refs,reff,name_out,skin,m)
      character*4 typob
      integer dimob,nbs,nbe
      real coor(dimob,nbs)
      integer som(4,nbe),vois(4,nbe),typ(nbe),refe(nbe),reff(2,nbe)
      integer refs(nbs)
      character*(*) name_out
      logical skin
      integer m(*)

      include 'ppyg_typ.ins'
      integer i,j,k,l_out,nfic1,nbt
      integer status
      character*255 nomout
      
      l_out = len(name_out)
      nomout=name_out(1:l_out)
      print*,'ECR_amdba "',dimob,',',typob,'" skin',skin,' bin',bin
     +      ,' SUR    "',nomout(1:l_out),'.amdba"'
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
        print*,'ECR_amdba  ERREUR PAS DE TRIANGLES'                     #FR
c       print*,'ECR_amdba  ERROR NO TRIANGLES'                          #GB
        return
      endif

      call trunit(nfic1)     
      call ouvrir(nfic1,nomout(1:l_out)//'.amdba'                       
     +        ,'FORMATTED',0,status)
      if(status.ne.0)then
        print*,'ECR_amdba  ERREUR SUR OPEN de "'                        #FR
c       print*,'ECR_amdba  ERROR WHILE OPENNING  "'                     #GB
     +                    ,nomout(1:l_out)//'.amdba','"'
        return
      endif
      write(nfic1,*) nbs, nbt 
      do i=1,nbs
         write(nfic1,*)i,(coor(k,i),k=1,2),refs(i)
      enddo
      nbt=0
      do i=1,nbe
        if(typ(i).eq.triangle)then   ! triangles
          nbt=nbt+1
          write(nfic1,*)nbt,(som(k,i),k=1,3),refe(i)
        endif
      enddo
      close(nfic1)
      end
