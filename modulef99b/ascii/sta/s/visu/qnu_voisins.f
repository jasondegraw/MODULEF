      subroutine qnu_voisins(ns,nbe,typ,som,voi,refe,nhcod,hcod,arets
     +           ,coord,nbs,dim)
      integer ns    ! nombre de sommets par element
      integer nbe,nbs,nhcod,dim
      integer typ(nbe),som(4,nbe),voi(4,nbe),hcod(0:nhcod-1)
      integer arets(0:ns*nbe-1),refe(nbe)
      real coord(dim,nbs)
c     calcul les voisins des elements
      include 'td2d.ins'
cc      include 'ppyg_typ.ins'
      external hcodf
      integer hcodf
      real volume4,surface
      external volume4,surface
c=========================================================================================
      integer i,k,l,nue,nuf,h,p(3),s,mi,ma,nb_f_f
      integer nusf(3,4),nust(2,3),nuss(2,3),nbneg,nbnul
      integer xnue,xnuf,xp(3),xs,xh,xmi,xma,nbf,nbp,xpt
      real vol
      integer inivoi
      parameter( inivoi=-2**30 )
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/   ! norme simplex
cc      data nust/2,3 ,3,1 ,1,2/     ! norme simplex pour triangles
      data nust/1,2 ,2,3 ,3,1/       ! norme modulef pour triangles
      data nuss/1,2 ,1,2 ,1,2/
       
      call instxt(outfil,'Calcul des voisins et verifications')         #FR
C     call instxt(outfil,'Neighbouring computation and verifications')  #GB
      call afftxt(outfil)
c     verification des sens
      nbneg=0  ! nombre de negatifs
      nbnul=0  ! nombre de nuls
      do nue=1,nbe
        if(typ(nue).eq.tetraedre)then
          vol=volume4(som(1,nue),coord,nbs)
        elseif(typ(nue).eq.triangle)then
          vol=surface(coord(1,som(1,nue)),coord(1,som(2,nue))
     +               ,coord(1,som(3,nue)),dim)
        elseif(typ(nue).eq.segment)then
          vol=1.
        else
          print*,'element d''un type curieux ?',typ(nue)                #FR
c         print*,'element of a curious type ?',typ(nue)                 #GB
          vol=1.
        endif
        if(vol.lt.0.)then
          nbneg=nbneg+1
        elseif(vol.eq.0.)then
          nbnul=nbnul+1
        endif
      enddo
      if(nbneg.eq.nbe)then ! tous negatifs
        call instxt(outfil
     +        ,'QNU_VOISINS TOUS LES SIMPLEXES SONT NEGATIFS')          #FR
c    +        ,'QNU_VOISINS ALL SIMPLEXES ARE NEGATIVE')                #GB
        call instxt(outfil,'ON LES RETOURNE TOUS!')                     #FR
c       call instxt(outfil,'WE SWAP THEM ALL!')                         #GB
        call afftxt(outfil)
        print*,'QNU_VOISINS TOUS LES SIMPLEXES SONT NEGATIFS'           #FR
        print*,'ON LES RETOURNE TOUS!'                                  #FR
C       print*,'QNU_VOISINS ALL SIMPLEXES ARE NEGATIVE'                 #GB
C       print*,'WE SWAP THEM ALL!'                                      #GB
        call dring
        do nue=1,nbe  ! swap des 2 premiers sommets
          call swapi(som(1,nue),som(2,nue))
        enddo
      elseif(nbneg.gt.0)then
        call instxt(outfil
     +           ,'QNU_VOISINS CERTAINS SIMPLEXES SONT NEGATIFS')       #FR
C    +           ,'QNU_VOISINS SOME SIMPLEXES ARE NEGATIVE')            #GB
        call instxt(outfil,'ON LES RETOURNE.')                          #FR
        call instxt(outfil,'SI LECTURE BD., VOTRE BD. EST FAUSSE!!!!')  #FR
C       call instxt(outfil,'WE SWAP THEM ALL.')                         #GB
C       call instxt(outfil,'IF READING DB., YOUR DB. IS WRONG!!!!')     #GB
        call afftxt(outfil)
        print*,'QNU_VOISINS CERTAINS SIMPLEXES SONT NEGATIFS',nbneg,nbe #FR
        print*,'ON LES RETOURNE.'                                       #FR
        print*,'SI LECTURE BD., VOTRE BD. EST FAUSSE!!!!'               #FR
C       print*,'QNU_VOISINS SOME SIMPLEXES ARE NEGATIVE',nbneg,nbe      #GB
C       print*,'WE SWAP THEM ALL..'                                     #GB
C       print*,'IF READING DB., YOUR DB. IS WRONG!!!!'                  #GB
        call dring
        do nue=1,nbe  ! swap des 2 premiers sommets
          if(typ(nue).eq.tetraedre)then
            vol=volume4(som(1,nue),coord,nbs)
          elseif(typ(nue).eq.triangle)then
            vol=surface(coord(1,som(1,nue)),coord(1,som(2,nue))
     +               ,coord(1,som(3,nue)),dim)
          endif
          if(vol.lt.0.)then
cx            print*,nue,'  VOLUME simplexe',(som(k,nue),k=1,4),' < 0',vol
            call swapi(som(1,nue),som(2,nue))
            if(typ(nue).eq.tetraedre)then
              vol=volume4(som(1,nue),coord,nbs)
            elseif(typ(nue).eq.triangle)then
              vol=surface(coord(1,som(1,nue)),coord(1,som(2,nue))
     +               ,coord(1,som(3,nue)),dim)
            endif
          endif
        enddo
      endif
      if(nbnul.gt.0)then
        call instxt(outfil,'QNU_VOISINS CERTAINS SIMPLEXES SONT NULS')  #FR
        call instxt(outfil,'VOTRE BD EST FAUSSE!!!!!')                  #FR
c       call instxt(outfil,'QNU_VOISINS SOME SIMPLEXES ARE NULL')       #GB
c       call instxt(outfil,'YOUR DB. IS WRONG!!!!!')                    #GB
        call afftxt(outfil)
        print*,'QNU_VOISINS CERTAINS SIMPLEXES SONT NULS',nbnul,nbe     #FR
        print*,'VOTRE BD EST FAUSSE!!!!!'                               #FR
c       print*,'QNU_VOISINS SOME SIMPLEXES ARE NULL',nbnul,nbe          #GB
c       print*,'YOUR DB. IS WRONG!!!!!'                                 #GB
        call dring
        do nue=1,nbe 
          if(typ(nue).eq.tetraedre)then
            vol=volume4(som(1,nue),coord,nbs)
          elseif(typ(nue).eq.triangle)then
            vol=surface(coord(1,som(1,nue)),coord(1,som(2,nue))
     +               ,coord(1,som(3,nue)),dim)
          endif
          if(vol.eq.0.)then
            print*,nue,'  VOLUME simplexe',(som(k,nue),k=1,4),' = 0',vol
          endif
        enddo
      endif

      do i=0,nhcod-1
        hcod(i)=-ns
      enddo
      do nue=1,nbe   ! pour touts les elements 
        do l=1,ns
          voi(l,nue)=inivoi  ! voisins non initialises 
        enddo
        if(typ(nue).eq.triangle)then
          nbf=3  ! nombre de cotes/faces 
          nbp=2  ! nombre de sommets sur un cote/face 
        elseif(typ(nue).eq.tetraedre)then
          nbf=4  ! nombre de cotes/faces 
          nbp=3  ! nombre de sommets sur un cote/face 
        elseif(typ(nue).eq.segment)then
          nbf=2  ! nombre de cotes/faces 
          nbp=2  ! nombre de sommets sur un cote/face 
        else
          call instxt(outfil,'QNU_VOISIN: TYPE INCONNU')                #FR
c         call instxt(outfil,'QNU_VOISIN: UNKNOWN TYPE')                #GB
          call afftxt(outfil)
          print*,'qnu_voisin: typ inconnu=',typ(nue)
     +          ,' nue=',nue,' nbe=',nbe
          call dring
          goto 100
        endif
        do nuf=1,nbf    ! pour les  cotes/faces 
          do l=1,nbp    ! pour les sommets sur ce cote/face 
            if(typ(nue).eq.triangle)then
              p(l)=som(nust(l,nuf),nue) 
            elseif(typ(nue).eq.tetraedre)then
              p(l)=som(nusf(l,nuf),nue) 
            elseif(typ(nue).eq.segment)then
              p(l)=som(nuss(l,nuf),nue) 
            else
              goto 100
            endif
          enddo
          h=hcodf(p,nbp,nhcod)   ! hcode des sommets
          k=nuf+ns*(nue-1)-1
          arets(k)=hcod(h)       ! colision des aretes
          hcod(h)=k
        enddo
100     continue
      enddo
      
      call instxt(outfil,'calcul voisins: 2ieme passe')
      call afftxt(outfil)
      nb_f_f=0 ! nombre de faces frontieres
      do nue=1,nbe   ! pour touts les elements 
        if(typ(nue).eq.triangle)then
          nbf=3  ! nombre de cotes/faces 
          nbp=2  ! nombre de sommets sur un cote/face 
        elseif(typ(nue).eq.tetraedre)then
          nbf=4  ! nombre de cotes/faces 
          nbp=3  ! nombre de sommets sur un cote/face 
        elseif(typ(nue).eq.segment)then
          nbf=2  ! nombre de cotes/faces 
          nbp=2  ! nombre de sommets sur un cote/face 
        else
          call instxt(outfil,'QNU_VOISIN  2: TYPE INCONNU')             #FR
c         call instxt(outfil,'QNU_VOISIN  2: UNKNOWN TYPE')             #GB
          call afftxt(outfil)
          print*,'QNU_VOISIN 2: TYPE INCONNU',TYP(NUE)                  #FR
c         print*,'QNU_VOISIN 2: UNKNOWN TYPE',TYP(NUE)                  #GB
          call dring
          goto 200
        endif
        do nuf=1,nbf    ! pour les 3 cotes 
          if(voi(nuf,nue).eq.inivoi)then ! si voisin non initialise 
            s=0
            do l=1,nbp
              if(typ(nue).eq.triangle)then
                p(l)=som(nust(l,nuf),nue) 
              elseif(typ(nue).eq.tetraedre)then
                p(l)=som(nusf(l,nuf),nue) 
              elseif(typ(nue).eq.segment)then
                p(l)=som(nuss(l,nuf),nue) 
              else
                goto 200
              endif
              s=s+p(l)    ! somme des numero des sommets 
            enddo
            h=hcodf(p,nbp,nhcod)    ! hcode des sommets
            mi=p(1)
            ma=p(1)
            do l=2,nbp
              mi=min(mi,p(l))   ! min des sommets 
              ma=max(ma,p(l))   ! max des sommets 
            enddo
c            on parcourt le chainage hcod(h) pour rechercher un element ayant une arete
c              identique a l'arete p(1:2)
            xpt=hcod(h)
2           continue
            xnue=xpt/ns+1
c            print*,'nue=',nue,' nuf=',nuf,' xpt=',xpt,' xnue=',xnue
            if(xnue.eq.nue)then ! si on passe sur l'element en cours, on saute 
              xpt=arets(xpt)
              goto 2
            elseif(xpt.ge.0)then
              xnuf=mod(xpt,ns)+1 ! pour le cote/face xnuf  de l'element xnue
              xs=0
              do l=1,nbp
                if(typ(nue).eq.triangle)then
                  xp(l)=som(nust(l,xnuf),xnue) 
                elseif(typ(nue).eq.tetraedre)then
                  xp(l)=som(nusf(l,xnuf),xnue) 
                elseif(typ(nue).eq.segment)then
                  xp(l)=som(nuss(l,xnuf),xnue) 
                else
                  goto 200
                endif
                xs=xs+xp(l)    ! somme des sommets 
              enddo
              xh=hcodf(xp,nbp,nhcod)
              if(xh.eq.h)then
                xmi=xp(1)
                xma=xp(1)
                do l=2,nbp
                  xmi=min(xmi,xp(l))   ! min des sommets 
                  xma=max(xma,xp(l))   ! max des sommets 
                enddo
                if(xs.eq.s.and.xmi.eq.mi.and.xma.eq.ma)then ! on a trouve 
cx                    print*,' p=',(p(k),k=1,nbp)
cx                    print*,'xp=',(xp(k),k=1,nbp)
cx                    print*,' mi=',mi,' ma=',ma,' h=',h
cx                    print*,' nue=',nue,' nuf=',nuf
cx     +                    ,' xnue=',xnue,' xnuf=',xnuf
                  if(refe(nue).eq.refe(xnue))then ! meme sous dom 
                    voi(nuf,nue)=xnue
                    voi(xnuf,xnue)=nue
                  else
                    voi(nuf,nue)=-xnue
                    voi(xnuf,xnue)=-nue
                  endif
                else
                  xpt=arets(xpt)  ! element suivant dans le chainage 
                  goto 2
                endif
              else
                xpt=arets(xpt)  ! element suivant dans le chainage 
                goto 2
              endif
            else
              voi(nuf,nue)=0   ! pas de voisin ---> arete de peau 
              nb_f_f = nb_f_f + 1
            endif
          endif
        enddo
200     continue
      enddo
      print*,'qnu_voisins: nombre de faces frontieres=',nb_f_f
     +      ,' sans voisins'
c      do nue=1,nbe   ! pour touts les elements 
c        print*,'nue=',nue
c     +        ,' sommets=',(som(l,nue),l=1,3)
c     +        ,' voisins=',(voi(l,nue),l=1,3)
c        
c        do l=1,3
c          j=voi(l,nue)
c          if(j.gt.0)then
c            print*,'       vois=',j,' soms=',(som(k,j),k=1,3)
c          endif
c        enddo
c      enddo
      end

