       subroutine zgtext(t1,t2,t3,it1,it2,it3,string,zgtxyc,mouse,n)
       character*(*) string
       real t1(*),t2(*),t3(*)
       integer it1(*),it2(*),it3(*)
       integer n
       character*1 mouse(n)
       external zgtxyc
c      GETEXT generique
c      elle permet aux personnes fatiguees d'avoir la fonction
c       facilement
c      cette programation n'est pas geniale
c      les personnes dynamiques pouront faire mieux pour leur terminal
c       particulier
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c      la subroutine zgtxyc doit avoir la forme zgtxyc(x,y,c,mouse,n)
c                      real x,y
c                      integer n
c                      character*1 mouse(n)
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       string(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       string(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       string(it1(1)+1:it1(1)+it3(1))=texte entre
      include  'key_board.ins'
 
      real xcm,ycm,ix1,iy1,sz,siztxt,sens
      integer i,jeux
      character*1 c
c     position des caracters
      real posx(0:255)
      integer nbc    ! nombre de caracteres entres dans la ligne
      integer nucari ! numero du caracter que l'on va inserer
      integer nbcmax ! nombre de caracter de la zone editable
      integer shift  ! decalage en caractere de la zone editable/ligne
      integer nmax   ! nombre maxi de caracteres editables
      integer colfnd,coltxt
      real bas,haut,chfr
      character*255 buf
      integer maxundo
      parameter(maxundo=64)              ! nombre de lignes du undo
      character*255 lgundo(0:maxundo-1)  ! lignes du undo
      integer nbundo                     ! nombre de lignes du undo
      integer lundo(maxundo)             ! longueur de chaque ligne du undo
      character*255 lgpast               ! lignes du past buffer
      integer lpast                      ! longueur de la ligne du past
      logical souris
      integer c1,c2,lmark

      real basmk,hautmk,chfrmk,intrlg
      parameter(basmk=0.2)
      parameter(hautmk=0.7)
      parameter(chfrmk=0.2)
      parameter(intrlg=1.3)
      save nbundo,lundo,lgundo,lgpast,lpast

      data  nbundo/-1/
      data  lpast/0/
 
      call inqnco(coltxt)
      colfnd=0
      call inqptx(siztxt,sens,jeux)
      sz=siztxt*intrlg
      xcm=t1(1)  
      ycm=t2(1)  
      call ctrtxt(0.,0.)
      call drw3tx(siztxt,0.,0)

c     string(1:it1(1)) = texte non editable a imprimer
      buf=' '
      do i=1,it1(1)
        buf(1:1)=string(i:i)
        call txtsrn(buf(1:2),2,xcm+(i-1)*sz,ycm)
      enddo
      
      nbc=it3(1)   ! nombre de caracteres du texte initiale editable
      nucari=nbc+1 ! numero du caractere que l'on va inserer
      nmax=it2(1)  ! nombre maxi de caracteres editables
      nbcmax=min(nmax,254) ! nombre de caracter de la zone editable
      shift=0      ! decalage en caractere de la zone editable/ligne
      bas=sz*basmk
      haut=sz*hautmk
      chfr=sz*chfrmk
c     positions des caracteres editables
      do i=0,255
        posx(i)=xcm+it1(1)*sz+sz*i
      enddo
c     string(it1(1)+1:it1(1)+it3(1))=texte editable initial
      buf=' '
      if(it3(1).gt.0)then
        buf(1:)=string(it1(1)+1:it1(1)+it3(1))
      endif
      call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,shift)

5555  continue
      souris=.false.
      call zgtxyc(ix1,iy1,c,mouse,n)
      do i=1,n      ! est ce la souris ?
        if(c.eq.mouse(i))then
          souris=.true.
          ix1=max(ix1,posx(0))
          ix1=min(ix1,posx(nmax))
          iy1=max(iy1,ycm)
          iy1=min(iy1,ycm+sz)
        endif
      enddo
      if(c.eq.return.or.c.eq.cr)then
        t3(1)=posx(nbc)+it1(1)*sz
        t3(2)=ycm
        it3(1)=nucari-1
        if(it3(1).gt.0)then
          string(it1(1)+1:)=buf(1:it3(1))
        endif
      elseif(c.eq.back_space.or.c.eq.bs)then
        if(nbc.gt.0)then
          call bs1(buf,nucari,nbc,posx,ycm,colfnd,coltxt,bas,haut,chfr
     +        ,nbcmax,shift)
        endif
        goto 5555
      elseif(c.eq.char_del)then
        if(nbc.gt.0)then
          if(nucari.le.nbc.and.nucari.gt.shift)then
            call ligh3(-1,-1,colfnd) 
            call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
            nucari=min(nucari+1,nbc+1)
            call bs1(buf,nucari,nbc,posx,ycm,colfnd,coltxt,bas,haut,chfr
     +                     ,nbcmax,shift)
          endif
        endif
        goto 5555
      elseif(c.eq.line_del.or.c.eq.del)then
        if(nbc.gt.0)then
          call ligh3(-1,-1,colfnd)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift)
          nbundo=mod(nbundo+1,maxundo)  ! on ajoute une ligne au undo
          lundo(nbundo)=nucari-1
          do i=1,lundo(nbundo)
            lgundo(nbundo)(i:i)=buf(i:i)
          enddo
          nbc=0
          nucari=1
          shift=0
          call ligh3(-1,-1,coltxt)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                 shift)
        endif
        goto 5555
      elseif(c.eq.undo)then  ! undo: on copie dans la ligne la ligne precedement entree
        if(nbundo.lt.0)then
          call wchars('ZGTEXT: Nothing left to UNDO')
          call dring
          goto 5555
        elseif(lundo(nbundo).le.0)then
          call wchars('ZGTEXT: Nothing left to UNDO')
          call dring
          goto 5555
        endif
        call ligh3(-1,-1,colfnd)    ! efface la ligne du intxt 
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +              shift)
        call ligh3(-1,-1,coltxt)
        do i=1,lundo(nbundo)
          buf(i:i)=lgundo(nbundo)(i:i)
        enddo
        nbc=lundo(nbundo)
        nucari=nbc+1
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc
     +             ,nbcmax,shift)
        nbundo=mod(nbundo-1,maxundo)   !  retire une ligne au undo
        goto 5555
      elseif(c.eq.tpast)then      ! insert le past buffer
        if(lpast.ge.0)then 
          nbundo=mod(nbundo+1,maxundo)  ! on ajoute une ligne au undo
          lundo(nbundo)=nbc
          do i=1,lundo(nbundo)
            lgundo(nbundo)(i:i)=buf(i:i)
          enddo
          call ligh3(-1,-1,colfnd)                
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                ,nbcmax,shift)
          do i=nbc,nucari,-1    ! on fait un trou pour inserer le past buffer 
            if(i+lpast.le.255)then
              buf(i+lpast:i+lpast)=buf(i:i)
            endif
          enddo
          do i=1,lpast   ! on insert le past buffer 
            if(nucari+i-1.le.255)then
              buf(nucari+i-1:nucari+i-1)=lgpast(i:i)
            endif
          enddo
          nbc=nbc+lpast
          call ligh3(-1,-1,coltxt)  
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +              ,nbcmax,shift)
        else
          call wchars('ZGTEXT: PastBuffer empty')
          call dring
        endif
        goto 5555
      elseif(c.eq.copy)then  !copy :copie ce qui est marque et le met dans le past buffer 
        if(nbc.gt.0)then
          lundo(nbundo)=nbc
          do i=1,lundo(nbundo)
            lgundo(nbundo)(i:i)=buf(i:i)
          enddo
          lmark=nucari
          nucari=nint(max(0.,ix1-posx(0))/sz) ! numero du caracter marque
          nucari=max(min(nucari+shift,nbc+1),1)
          if(lmark.gt.nucari)then
            c1=nucari
            c2=lmark-1
          elseif(lmark.lt.nucari)then
            c1=lmark
            c2=nucari-1
          else
            c1=lmark
            c2=nbc
          endif
          if(c1.le.nbc)then
            call ligh3(-1,-1,colfnd) 
            call marqtx(posx(lmark-shift),ycm,bas,haut,chfr)       ! efface la marque 
            call ligh3(-1,-1,coltxt)   ! reaffiche la marque 
            call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
            lgpast=buf(c1:c2)    ! on met les caracteres dans le past buffer 
            lpast=c2-c1+1
          else
            nucari=lmark
          endif
          nbundo=mod(nbundo+1,maxundo)  ! on ajoute une ligne au undo
        endif
        goto 5555
      elseif(c.eq.cut)then   ! cut :copie et retire ce qui est marque et le met dans le past buffer 
        if(nbc.gt.0)then
          nbundo=mod(nbundo+1,maxundo)  ! on ajoute une ligne au undo
          lundo(nbundo)=nbc
          do i=1,lundo(nbundo)
            lgundo(nbundo)(i:i)=buf(i:i)
          enddo
          lmark=nucari
          nucari=nint(max(0.,ix1-posx(0))/sz)     ! numero du caracter marque
          nucari=max(min(nucari+shift,nbc+1),1)
          if(lmark.gt.nucari)then
            c1=nucari
            c2=lmark-1
          elseif(lmark.lt.nucari)then
            c1=lmark
            c2=nucari-1
          else
            c1=lmark
            c2=nbc
          endif
          if(c1.le.nbc)then
            call ligh3(-1,-1,colfnd) 
            call marqtx(posx(lmark-shift),ycm,bas,haut,chfr)       ! efface la marque 
            lgpast=buf(c1:c2)  !  on met les caracteres dans le past buffer 
            lpast=c2-c1+1
            call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,c1,nbc,nbcmax,
     +                  shift)
c            on retire les caracteres        
            do i=c1,c1+nbc-c2-1
              buf(i:i)=buf(i+c2-c1+1:i+c2-c1+1)
            enddo
            nbc=nbc-(c2-c1+1)
            nucari=max(1,min(nucari,lmark,nbc+1))
            call ligh3(-1,-1,coltxt)
            call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,c1,nbc,nbcmax,
     +                  shift)
          else
            nucari=lmark
          endif
        endif
        goto 5555
      elseif(c.eq.marg_left)then  ! positionne le curseur au debut du texte 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)       ! efface la marque 
        if(shift.ne.0)then   ! efface le texte 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift)
        endif
        nucari=1
        call ligh3(-1,-1,coltxt)
        if(shift.ne.0)then   ! reaffiche le texte 
          shift=0
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift)
        endif
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
        goto 5555
      elseif(c.eq.marg_right)then  ! positionne le curseur a la fin du texte 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)       ! efface la marque 
        if(nbc-shift.ge.nbcmax)then  ! efface le texte 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift)
        endif
        nucari=nbc+1
        call ligh3(-1,-1,coltxt)
        if(nbc-shift.ge.nbcmax)then  ! reaffiche le texte 
          shift=nbc-nbcmax+1
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift)
        endif
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
        goto 5555
      elseif(c.eq.mark.or.souris)then  ! mark: position pour inserer dans ligne 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=nint(max(0.,ix1-posx(0))/sz) ! numero du caracter a partir du quel on inserera
        nucari=max(min(nucari+shift,nbcmax+shift),1)
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
        goto 5555
      elseif(c.eq.curs_left)then  ! decale la marque de 1 carac  vers la gauche
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=max(nucari-1,1+shift)
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
        goto 5555
      elseif(c.eq.curs_right)then  ! decale la marque de 1 carac  vers la droite
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=min(nucari+1,nbcmax+shift)
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
        goto 5555
      elseif(c.eq.funct7)then ! ellimine ce qui est apres la marque 
        if(nbc.gt.0)then
          nbundo=mod(nbundo+1,maxundo)  ! on ajoute une ligne au undo
          lundo(nbundo)=nbc
          do i=1,lundo(nbundo)
            lgundo(nbundo)(i:i)=buf(i:i)
          enddo
          call ligh3(-1,-1,colfnd)       ! efface la marque 
          call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                   ,nbcmax,shift)
          call ligh3(-1,-1,coltxt)
          call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)
          nbc=max(nucari-1,0)
          buf(nucari:)=' '
        endif
        goto 5555
      elseif(ichar(c).ge.128)then ! pas un caractere asci standard 
        call wchars('Unknown character')
        goto 5555
      else
c       caractere normal
        if(nbc.lt.nmax)then  ! on a encore de la place
          call ligh3(-1,-1,colfnd)  !  efface apres nucari
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                 ,nbcmax,shift)
          do i=nbc,nucari,-1       ! decale le texte de 1 caractere
            buf(i+1:i+1)=buf(i:i)
          enddo
          buf(nucari:nucari)=c    ! on insere le caractere
          nucari=nucari+1
          nbc=max(nbc+1,nucari-1)
          call ligh3(-1,-1,coltxt)      ! reaffichage 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari-1,nbc
     +                    ,nbcmax,shift)
          goto 5555
        else    ! plus de place
          call wchars('ZGTEXT: Line too long - truncated')
          t3(1)=posx(nbc)+it1(1)*sz
          t3(2)=ycm
          it3(1)=nucari-1
          if(it3(1).gt.0)then
            string(it1(1)+1:)=buf(1:it3(1))
          endif
        endif
      endif  
      call ligh3(-1,-1,colfnd) 
      call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)  ! efface la marque 
      call ligh3(-1,-1,coltxt)
      call drw3tx(siztxt,sens,jeux)
      end
