      subroutine editxt(ptbut,xcm,ycm,nmax,prtxt,lprtxt
     +      ,xycmb ,txto,ltxto,ptout,xccm,yccm)
      character*(*) txto,prtxt
      real xcm,ycm,xycmb(4),xccm,yccm
      integer ptbut,nmax,ltxto,lprtxt,ptout
c     edit un texte sur le intxt pointe par ptbut
c     en in:
c        ptbut      = pointeur sur intxt ou curseur
c        xcm,ycm    = position initiale du texte   en cm.
c        xccm,yccm  = position du clique en cm.
c        xycmb      = encombrement de la zone editable en cm.
c        nmax       = nombre maxi de caracteres editables
c         prtxt     = pre-texte a affiche avant le texte editable
c        lprtxt     = nombre de caracteres du pre-texte
c        txto       = texte editable de ltxto caracters ( ltxto <= nmax)
c        ptout      = pointeur sur un outxt disponible pour les messages
c     en out:
c        txto       = texte edite de ltxto caracters ( ltxto <= nmax)
       include 'boutons.ins'
       include 'key_board.ins'
c ======================================================================
      integer i,j,colfnd,coltxt,c1,c2
      integer nbc       ! nombre de caracteres de la ligne
      integer nucari    ! numero du caractere courant
c     on a: 1<= nucari <= nbc+1  et shift+1<= nucari <= shift+nbcmax
      integer nbcmax    ! nombre de caracteres dans la fenetre editable
      real x,y,sz
      character*1 car
      
      character*255 buf
      real  posx(0:255)
      real bas,haut,chfr
      integer lmark      ! numero du caracter marquee 
      logical souris

      sz=siztxt(ptbut)*intrlg ! interligne 
      buf=' '
      shift(ptbut)=0
      nbcmax=min(nmax,254)
      do i=0,255   ! positions absolue des caracteres editables 
        posx(i)=xcm+lprtxt*sz +i*sz
        if(posx(i).ge.xycmb(2))then    ! nombre de caracteres visibles
          nbcmax=min(nbcmax,i-1)       ! dans la zone editable 
        endif
      enddo

      souris=.false.
      nbc=0         
      nucari=1
      car=txto(1:1)
      x=0.
      y=0.
      call colbut(ptbut,colfnd,coltxt)
c     trace le pourtour de la zone editable
      call ligh3(-1,-1,coltxt)
      call drw3tx(siztxt(ptbut),0.,0)
      call ctrtxt(0.,0.)
      call thick(mince)
      call rect(xycmb(1),xycmb(3),xycmb(2),xycmb(4))
      bas=siztxt(ptbut)*basmk    ! bas du curseur d'edition de texte
      haut=siztxt(ptbut)*hautmk  ! haut du curseur d'edition de texte
      chfr=siztxt(ptbut)*chfrmk  ! chanfrein du curseur d'edition de texte
      buf=' '
      do i=1,lprtxt  ! affichage du pre_texte
        buf(1:1)=prtxt(i:i)
        call txtsrn(buf(1:2),2,xcm+i*sz,ycm)
      enddo
cx      dx=xycmb(2)-xycmb(1)
cx      dy=xycmb(4)-xycmb(3)
cx      xcm=xycmb(1)
cx      ycm=xycmb(3)+(intrlg-1.)*dy                  
      if(ltxto.ge.1)then    ! texte initiale editable
        car=txto(ltxto:ltxto)
        ltxto=ltxto-1
        if(ltxto.gt.0)then
          buf=txto(1:ltxto)
        endif
        nbc=ltxto
        nucari=nbc+1 ! numero du prochain caracter
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,ltxto,nbcmax,
     +              shift(ptbut))
        goto 2
      elseif(lligtx(peditl(ptbut)).le.0)then
        goto 2
      elseif(lligtx(peditl(ptbut)).gt.0)then
        buf=ligtxt(peditl(ptbut))
        nbc=lligtx(peditl(ptbut))
        nucari=nbc+1   ! numero du prochain caracter
        x=xccm
        y=yccm
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +             shift(ptbut))
        goto 2
      endif

1     continue
      souris=.false.
      call getxyc(x,y,car)
      do i=1,nbmous      ! est ce la souris ?
        if(car.eq.mouse(i))then
          souris=.true.
          x=max(x,xycmb(1))
          x=min(x,xycmb(2))
          y=max(y,xycmb(3))
          y=min(y,xycmb(4))
        endif
      enddo
2     continue
      if(nbc.eq.0)nucari=1
      if(car.eq.bs)then
        if(nbc.gt.0)then
         call bs1(buf,nucari,nbc,posx,ycm,colfnd,coltxt,bas,haut,chfr
     +        ,nbcmax,shift(ptbut))
        endif
        goto 1
      elseif(car.eq.char_del)then
        if(nbc.gt.0)then
          if(nucari.le.nbc.and.nucari.gt.shift(ptbut))then
            call ligh3(-1,-1,colfnd) 
            call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
            nucari=min(nucari+1,nbc+1)
            call bs1(buf,nucari,nbc,posx,ycm,colfnd,coltxt,bas,haut,chfr
     +                     ,nbcmax,shift(ptbut))
          endif
        endif
        goto 1
      elseif(car.eq.del.or.car.eq.line_del)then
        if(nbc.gt.0)then
          call ligh3(-1,-1,colfnd)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
          nbc=0
          nucari=1
          shift(ptbut)=0
          call ligh3(-1,-1,coltxt)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                 shift(ptbut))
        endif
        goto 1
      elseif(car.eq.pad_right)then
        if(nbc.gt.0)then
          call ligh3(-1,-1,colfnd)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
          shift(ptbut)=min(shift(ptbut)+nbcmax/4,nbcmax-2)
          if(nucari-shift(ptbut).lt.0)then
            nucari=shift(ptbut)+1
          endif
          call ligh3(-1,-1,coltxt)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                 shift(ptbut))
        endif
        goto 1
      elseif(car.eq.pad_left)then
        if(nbc.gt.0)then
          call ligh3(-1,-1,colfnd)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
          shift(ptbut)=max(shift(ptbut)-nbcmax/4,0)
          if(nucari-shift(ptbut).ge.nbcmax)then
            nucari=nbcmax+shift(ptbut)-1
          endif
          call ligh3(-1,-1,coltxt)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                 shift(ptbut))
        endif
        goto 1
      elseif(car.eq.cr)then  ! fin de l'edition du texte 
        ltxto=nucari-1
        lligtx(peditl(ptbut))=ltxto
        if(ltxto.gt.0)then
          txto(1:ltxto)=buf(1:ltxto)
          ligtxt(peditl(ptbut))=txto(1:ltxto)
        endif
      elseif(car.eq.undo)then  ! undo: on copie dans la ligne la ligne precedement entree
        j=pretxt(ptbut)
        if(j.le.0)then
          call instxt(ptout,'editxt: Nothing left to UNDO')
          call afftxt(ptout)
          call dring
          goto 1
        elseif(lligtx(j).le.0)then
          call instxt(ptout,'editxt: Nothing left to UNDO')
          call afftxt(ptout)
          call dring
          goto 1
        endif
        call ligh3(-1,-1,colfnd)    ! efface la ligne du intxt 
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +              shift(ptbut))
        call ligh3(-1,-1,coltxt)
        do i=1,lligtx(j)
          buf(i:i)=ligtxt(j)(i:i)
        enddo
        nbc=lligtx(j)
        nucari=nbc+1
       call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,lligtx(j),nbcmax,
     +             shift(ptbut))
        if(j-1.lt.pttxt(ptbut))then
          j=pttxt(ptbut)+memtxt(ptbut)-1
        else
          j=j-1
        endif
        pretxt(ptbut)=j
        goto 1
      elseif(car.eq.tpast)then      ! entre la derniere ligne du past-buffer 
        if(nbpast.gt.0)then 
          call ligh3(-1,-1,colfnd)                
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                ,nbcmax,shift(ptbut))
          do i=nbc,nucari,-1    ! on fait un trou pour inserer le past buffer 
            if(i+lligtx(pppast).le.255)then
              buf(i+lligtx(pppast):i+lligtx(pppast))=buf(i:i)
            endif
          enddo
          do i=1,lligtx(pppast)   ! on insert le past buffer 
            if(nucari+i-1.le.255)then
              buf(nucari+i-1:nucari+i-1)=ligtxt(pppast)(i:i)
            endif
          enddo
          nbc=nbc+lligtx(pppast)
          call ligh3(-1,-1,coltxt)  
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +              ,nbcmax,shift(ptbut))
          pppast=pppast+1 ! ligne suivante du past 
          if(pppast.gt.nbpast)then
            pppast=ptpast
          endif
        else
          call instxt(ptout,'editxt: PastBuffer empty')
          call afftxt(ptout)
          call dring
        endif
        goto 1
      elseif(car.eq.copy)then  !copy :copie ce qui est marque et le met dans le past buffer 
        if(nbc.gt.0)then
          lmark=nucari
          nucari=nint(max(0.,x-posx(0))/sz) ! numero du caracter marque
          nucari=max(min(nucari+shift(ptbut),nbc+1),1)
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
            call marqtx(posx(lmark-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
            call ligh3(-1,-1,coltxt)   ! reaffiche la marque 
            call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
            ptpast =1         ! on met les caracteres dans le past buffer 
            nbpast =1 
            ligtxt(ptpast)=buf(c1:c2)
            lligtx(ptpast)=c2-c1+1
          else
            nucari=lmark
          endif
        endif
        goto 1
      elseif(car.eq.cut)then   ! cut :copie et retire ce qui est marque et le met dans le past buffer 
        if(nbc.gt.0)then
          lmark=nucari
          nucari=nint(max(0.,x-posx(0))/sz)     ! numero du caracter marque
          nucari=max(min(nucari+shift(ptbut),nbc+1),1)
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
            call marqtx(posx(lmark-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
            ptpast =1         ! on met les caracteres dans le past buffer 
            nbpast =1 
            ligtxt(ptpast)=buf(c1:c2)
            lligtx(ptpast)=c2-c1+1
            call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,c1,nbc,nbcmax,
     +                  shift(ptbut))
c            on retire les caracteres        
            do i=c1,c1+nbc-c2-1
              buf(i:i)=buf(i+c2-c1+1:i+c2-c1+1)
            enddo
            nbc=nbc-(c2-c1+1)
            nucari=max(1,min(nucari,lmark,nbc+1))
            call ligh3(-1,-1,coltxt)
            call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,c1,nbc,nbcmax,
     +                  shift(ptbut))
          else
            nucari=lmark
          endif
        endif
        goto 1
      elseif(car.eq.marg_left)then  ! positionne le curseur au debut du texte 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
        if(shift(ptbut).ne.0)then   ! efface le texte 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
        endif
        nucari=1
        call ligh3(-1,-1,coltxt)
        if(shift(ptbut).ne.0)then   ! reaffiche le texte 
          shift(ptbut)=0
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
        endif
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
        goto 1
      elseif(car.eq.marg_right)then  ! positionne le curseur a la fin du texte 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
        if(nbc-shift(ptbut).ge.nbcmax)then  ! efface le texte 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
        endif
        nucari=nbc+1
        call ligh3(-1,-1,coltxt)
        if(nbc-shift(ptbut).ge.nbcmax)then  ! reaffiche le texte 
          shift(ptbut)=nbc-nbcmax+1
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
        endif
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
        goto 1
      elseif(car.eq.mark.or.souris)then  ! mark: position pour inserer dans ligne 
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=nint(max(0.,x-posx(0))/sz) ! numero du caracter a partir du quel on inserera
        nucari=max(min(nucari+shift(ptbut),nbcmax+shift(ptbut)),1)
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
        goto 1
      elseif(car.eq.curs_left)then  ! decale la marque de 1 carac  vers la gauche
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=max(nucari-1,1+shift(ptbut))
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
        goto 1
      elseif(car.eq.curs_right)then  ! decale la marque de 1 carac  vers la droite
        call ligh3(-1,-1,colfnd) 
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)       ! efface la marque 
        nucari=min(nucari+1,nbcmax+shift(ptbut))
        call ligh3(-1,-1,coltxt)
        call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
        goto 1
      elseif(car.eq.funct7)then ! ellimine ce qui est apres la marque 
        if(nbc.gt.0)then
          call ligh3(-1,-1,colfnd)       ! efface la marque 
          call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
c          nucari=nint(max(0.,x-posx(0))/sz) ! numero du caracter a partir du quel on inserera
c          nucari=max(min(nucari+shift(ptbut),nbc+1),1)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                   ,nbcmax,shift(ptbut))
          call ligh3(-1,-1,coltxt)
          call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
          if(nucari.le.nbc)then
            ptpast =1         ! on met les caracteres retires dans le past buffer 
            nbpast =1 
            ligtxt(ptpast)=buf(nucari:nbc)
            lligtx(ptpast)=nbc-nucari+1
          endif
          nbc=max(nucari-1,0)
          buf(nucari:)=' '
        endif
        goto 1
      else   ! entre d'un caractere    
        if(ichar(car).gt.127)then   ! ce n'est pas un caractere asci standard 
          call instxt(ptout,'editxt: Unknown character')
          call afftxt(ptout)
          call dring
          goto 1
        elseif(nucari-shift(ptbut).ge.nbcmax)then ! plus de place dans la fenetre d'edition 
          call instxt(ptout
     +           ,'editxt: No room for more text at that position')
          call afftxt(ptout)
          print*,'nbc=',nbc,' nbcmax=',nbcmax,' nucari=',nucari
     +          ,' shift(ptbut)=',shift(ptbut),' nmax=',nmax
          call dring
c         on fait un PAD_RIGHT pour continuer
          call ligh3(-1,-1,colfnd)
          call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                shift(ptbut))
          shift(ptbut)=min(shift(ptbut)+nbcmax/4,nmax-nbcmax+1)
          if(nucari-shift(ptbut).lt.0)then
            nucari=shift(ptbut)+1
          endif
          call ligh3(-1,-1,coltxt)
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,1,nbc,nbcmax,
     +                 shift(ptbut))
c         on insert le caractere
          goto 2
        elseif(nbc.lt.nmax)then  ! insertion du caractere
          call ligh3(-1,-1,colfnd)  !  efface apres nucari
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc
     +                 ,nbcmax,shift(ptbut))
          do i=nbc,nucari,-1       ! decale le texte de 1 caractere
            buf(i+1:i+1)=buf(i:i)
          enddo
          buf(nucari:nucari)=car    ! on insere le caractere
          nucari=nucari+1
          nbc=max(nbc+1,nucari-1)
          call ligh3(-1,-1,coltxt)      ! reaffichage 
          call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari-1,nbc
     +                    ,nbcmax,shift(ptbut))
          goto 1
        else   ! ligne pleine
          call instxt(ptout,'editxt: Line too long - truncated')
          call afftxt(ptout)
          print*,'nbc=',nbc,' nbcmax=',nbcmax,' nucari=',nucari
     +          ,' shift(ptbut)=',shift(ptbut),' nmax=',nmax
          call dring
          goto 1
        endif
      endif
      j=pretxt(ptbut)      ! ajoute une ligne au undo 
      if(j.gt.0)then
        if(j+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
          j=pttxt(ptbut)
        else
          j=j+1
        endif
        pretxt(ptbut)=j
        if(ltxto.gt.0)ligtxt(j)=buf(1:ltxto)  ! rajoute la ligne cree au undo 
        lligtx(j)=ltxto
        if(nbc.gt.ltxto)then ! si il reste des caracteres apres 
          if(j+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
            j=pttxt(ptbut)
          else
            j=j+1
          endif
          pretxt(ptbut)=j
          ligtxt(j)=buf(ltxto+1:nbc)  ! rajoute le reste de la ligne au undo 
          lligtx(j)=nbc-ltxto
        endif
      endif
c     effacement du curseur d'edition                                                        
      call ligh3(-1,-1,colfnd)
      call marqtx(posx(nucari-shift(ptbut)),ycm,bas,haut,chfr)
c       efface la zone  editable
      call ligh3(-1,-1,colfnd)
      call debfac(0)
        call rect(xycmb(1),xycmb(3),xycmb(2),xycmb(4))
      call finfac
c      call update
c     trace le pourtour de la zone editable
      call ligh3(-1,-1,coltxt)
      call rect(xycmb(1),xycmb(3),xycmb(2),xycmb(4))
      end  
