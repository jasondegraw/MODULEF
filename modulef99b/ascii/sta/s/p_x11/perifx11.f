      subroutine perifx11(icodop,v1,v2,v3,i1,i2,i3,ich,string)
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*)string
      save
      common/perx11/coef,xmm,ymm,xp,yp,xmin,xmax,ymin,ymax
     +      ,nufont
     +  ,x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
     +  ,verbose
c     coef de transformation des C.M. en pixels
      real coef
c     taille de l'ecran en mm et en pixel
      integer*4 xmm,ymm,xp,yp
c     taille de la fenetre initiale en pixels
      integer*4 xpx,ypx,dxpx,dypx,border,border_h
      real xmin,xmax,ymin,ymax
      integer*4 nufont
c     choix
      integer*4 choix
c     tailles du pad et de la fenetre graphique en pixels
      integer *4 x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
      logical verbose
 
      character*80 devicename
      integer ldevicename
      character*255 buf
      integer*4 i14,i24,i34,kk,ich4,ix14,iy14,ix24,iy24
      integer*4 color,type,cote,intens
c     indice de la couleur
      integer*4 icolor
c     epaisseur en pixels
      integer*4 iepais
c     taille des caracteres en pixels
      integer*4 pxtaille
      integer*4 pxlong
      integer count,i,j,k,ii,synchro
      integer jeux
      real epais,taille,sens
      logical fac,stereo
c     index des sommets de la facette
      integer indx,indxd
      integer maxptf
      parameter(maxptf=128)
c     tableau des sommets de la
c     EN C IL EST DEFINI COMME      SHORT
      integer*2 icoor(0:1,0:maxptf)
      integer*2 icoord(0:1,0:maxptf)
      real deltax,deltay
c     nombre de couleurs
      integer*4 nbcolo
c     nombre de plans
      integer*4 nbplans
c     flag couleur
      integer*4 fcolor
c     flag stereo
      integer*4 fstereo
      integer maxcolo
      parameter(maxcolo= 4096)
c     choix table de couleur 0=fabriquee, 1=systeme
      integer choixtab
c     table de couleur
      real r(0:maxcolo-1),v(0:maxcolo-1),b(0:maxcolo-1)
c     sauvetage table de couleur
      real rs(0:maxcolo-1),vs(0:maxcolo-1),bs(0:maxcolo-1)
      real ri,vi,vv1,vv2,vv3,rr,vv,bb
      integer ir,iv
      integer*4 maxfonts,nbfonts,mxfonts
      integer ecartx,ecartyyy,ecartxx,jj
      parameter(maxfonts=512)
      character*255 namefonts(0:maxfonts)
      integer*4 sizefonts(0:maxfonts),nbchar(0:maxfonts)
      integer bold(0:maxfonts)
      character*1 iro(0:maxfonts),typefont*20
      integer ltypefont
      integer tab(32)
c      coef d'agrandissement des textes
      integer coeftxt
      parameter(coeftxt=1.5)
      integer*4 ClipRect(4),OldClipRect(4)
      integer oldclip
      logical  gauche
      integer flaginit
      real eps
      integer newfont
      parameter(eps=0.01)
c     POUR HARD_COPY
      real xpapier,ypapier,xxmax,yymax
      logical xdef,ydef,horiz,dlf,imp,gris,lcolor,paper
      integer sizef
      character*17 xwindow
      character*256 fname
      character*256 xpr
      integer stream,lxpr
      character*3 forma
      character*16 printer_name
      character*26 printer
 
      external x11flinsrn,x11draw1car,zcentr,zfndtc
      integer zcentr,zfndtc
 
      data count/1/
      data synchro/0/
      data flaginit /1/

      verbose=.false.
c      verbose=.true.
      flaginit=flaginit+1
      if(flaginit.eq.50000) then 
         flaginit = 0
         call x11verif(icodop)
c         print *,'P_X11:Synchro'
      endif
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
c     interrogation du device
      if(icodop.lt.0)then
        if(    icodop.eq.-1)then
c         impression dans i1= numero d'ordre
c         call wchari(i1,'X_WINDOW VERSION 11 (input allowed)')         #GB
          call wchari(i1,'X_WINDOW VERSION 11 (entrees possibles)')     #FR
          return
        elseif(icodop.eq.-2)then
c          definition des parametre d'appel avec dialogue
          ich(1)=0
          call wchars('Choix Initialisation:')                          #FR
c         call wchars('Initialisation''s choices')                      #GB
          call wchars(
     +    ' 0 = affichage plein ecran et dialogue dans zone en bas')    #FR
c    +    ' 0 = full screen display and i/o window in the bottom')      #GB
          call wchars(
     +    ' 1 = affichage et dialogue dans la fenetre courante ')       #FR
c    +    ' 1 = display and i/o in your current window ')               #GB
          call wchars(
     +    ' 2 = affichage plein ecran et dialogue deriere l''ecran')    #FR
c    +    ' 2 = full screen display and i/o behind the window')         #GB
          call wchars(
     +    ' 3 = affichage dans fenetre courante et dialogue'            #FR
     +    //' dans la fenetre definie')                                 #FR
c    +    ' 3 = current screen display and i/o in choosen window')      #GB
          call wchars(
     +    ' 4 = taille de la fenetre graphique en cm.'                  #FR
     +    //' dialogue dans fenetre courante')                          #FR
c    +    ' 4 = size of the graphical window in cm.'                    #GB
c     +    // '  and i/o in your current window ')                      #GB
          call rintg(
     +     'Faites votre Choix'                                         #FR
c    +     'Do your choice'                                             #GB
     +     ,ich(1),0,4)
          if(ich(1).eq.0)then
            ich(2)=98
            ich(3)=80
          elseif(ich(1).eq.1)then
            ich(2)=98
            ich(3)=70
          elseif(ich(1).eq.2)then
            ich(2)=98
            ich(3)=98
          elseif(ich(1).eq.3)then
            ich(2)=98
            ich(3)=98
            call wchars(
     +         'Definition de la fenetre d''affichage en %')            #FR
c    +         'Definition of the display window in %')                 #GB
            call rintg(
     +         '% de l''ecran en X'                                     #FR
c    +         '% the screen in X'                                      #GB
     +         ,ich(2),10,99)
            call rintg(
     +         '% de l''ecran en Y'                                     #FR
c    +         '% the screen in Y'                                      #GB
     +         ,ich(3),10,99)
          elseif(ich(1).eq.4)then
            ich(2)=30
            ich(3)=25
            call wchars(
     +         'Definition de la fenetre d''affichage en cm.')          #FR
c    +         'Definition of the display window in cm.')               #GB
            call rintg(
     +         'ecran graphique en X (en cm.)'                          #FR
c    +         '% graphical screen in X (in cm.)'                       #GB
     +         ,ich(2),5,50)
            call rintg(
     +         'ecran graphique en Y (en cm.)'                          #FR
c    +         '% graphical screen in Y (in cm.)'                       #GB
     +         ,ich(3),5,50)
          endif
          call getenvc('DISPLAY'//CHAR(0), string, len(string), ich(4))
          if (ich(4).ge.1 .and. ich(4).le.len(string)) then
             buf=string(1:ich(4))
             call wchars('DISPLAY = '//buf(1:ich(4)) )
          else
             string(1:1) = ' '
             ich(4)=1
             call rchars(
c    +           'Terminal name for X11'                                #GB
     +           'Nom du terminal pour x11'                             #FR
     +           ,string(1:),ich(4))
          end if
          ich(5)=maxcolo
          call rintg(
     +        'nombre maxi de couleurs'                                 #FR
c    +        'maximum color''s number'                                 #GB
     +        ,ich(5),1,maxcolo)
          ich(6)=0  ! par defaut modifiable
          call wchars(
     +     '1=table de couleur par defaut de X11 (NON MODIFIABLE)')     #FR
c    +     '1=Default X11 color table (Could not be changed)')          #GB
          call rintg(
     +     ' 0=table de couleur Modulef (GENERALEMENT MODIFIABLE)'      #FR
c    +     ' 0=Modulef color table (USELY IT COULD BE CHANGED)'         #GB
     +     ,ich(6),0,1)
          return
        elseif(icodop.eq.-3)then
c         parametres par defauts  sans dialogue
          ich(1)=0
          if(ich(1).eq.0)then
            ich(2)=98
            ich(3)=80
          elseif(ich(1).eq.1)then
            ich(2)=98
            ich(3)=80
          elseif(ich(1).eq.2)then
            ich(2)=98
            ich(3)=98
          elseif(ich(1).eq.3)then
            ich(2)=98
            ich(3)=98
          elseif(ich(1).eq.4)then
            ich(2)=30
            ich(3)=25
          endif
          ich4=ich(4)
          call getenvc('DISPLAY'//CHAR(0), string, len(string), ich4)
          ich(4)=ich4
          if (ich(4).ge.1 .and. ich(4).le.len(string)) then
             buf=string(1:ich(4))
             call wchars('DISPLAY = '//buf(1:ich(4)))
          else
             string(1:1)=' '
             ich(4)=1
          end if
          ich(5)=maxcolo
          ich(6)=0
          return
        endif
      endif
      call wchari(icodop,'  ERREUR PERIF X11 . CODOP INCONNU')          #FR
c     call wchari(icodop,'  ERROR PERIF X11 . UNKNOWN OPERATING CODE')  #GB
      return

1     continue
c       in:ich
c
c     initialisation
c     ich(1)= choix
c     ich(2)= % de l'ecran en x
c     ich(3)= % de l'ecran en y
c     ich(4)= nombre de caracteres de string
c     ich(5) = nombre maxi de couleurs
c     ich(6) = table de couleur systeme par defaut =1, f3d =0
c     string=nom du terminal
c      if(count.gt.1)return
c      count=count+1
      call wchars('INITIALISATION PERF_X11:')
      if(ich(1).eq.0)then
        call wchars(
     +        'affichage plein ecran et dialogue dans zone en bas')     #FR
c    +        'full screen display and i/o window in the bottom')       #GB
      elseif(ich(1).eq.1)then
        call wchars(
     +        'affichage et dialogue dans la fenetre courante')         #FR
c    +        'display and i/o in your current window ')                #GB
      elseif(ich(1).eq.2)then
        call wchars(
     +        'affichage plein ecran et dialogue deriere l''ecran')     #FR
c    +        'full screen display and i/o behind the window' )         #GB
      elseif(ich(1).eq.3)then
        call wchars(
     +        'affichage dans fenetre courante et dialogue dans '       #FR
     +        //'la fenetre definie')                                   #FR
c    +        'current screen display and i/o in the choosen window ')  #GB
      elseif(ich(1).eq.4)then
        call wchars(
     +        'affichage dans fenetre courante et dialogue dans '       #FR
     +        //'la fenetre definie')                                   #FR
c    +        'current screen display and i/o in the choosen window ')  #GB
        call wchars(
     +        'affichage dans fenetre graphique en cm.'                 #FR
     +      //' et dialogue dans fenetre courante')                     #FR
c    +    ' display in graphical window in cm.'                         #GB
c    +     // '  and i/o in your current window ')                      #GB
      else                                                            
        call wchari(ich(1),                                             
     +        'choix INCONNU')                                          #FR
c    +        'UNKNOWN choice:')                                        #GB
      endif
      if(verbose)then
        print*,' ecran en x=',ich(2),'  ecran en y=',ich(3)             #FR
c       print*,' screen in x=',ich(2),'  screen in y=',ich(3)           #GB
        print*,' nb carac string=',ich(4) 
        if(ich(4).gt.0)then
          buf=string(1:ich(4))
          call wchars('string="'//buf(1:ich(4))//'"')
        endif
        print*,'nombre de couleurs=',ich(5)                             #FR
c       print*,'number of colors=',ich(5)                               #GB
        if(ich(6).eq.0)then
          call wchars(
     +        'table couleur Modulef generalement modifiable')          #FR
c    +        'Modulef color table (USELY IT COULD BE CHANGED)')        #GB
        else
          call wchars(
     +      'table couleur systeme non modifiable')                     #FR
c    +      'Default X11 color table (Could not be changed)')           #GB
        endif
      endif
      devicename(1:)=string(1:ich(4))
c      print*,'perifx11: devicename= "',devicename(1:ich(4)),'"'
 
c     open du device
      ldevicename=ich(4)
      call x11opendisplay(devicename(1:ldevicename) // char(0)//'  ')
c     taille de l'ecran en mm. 
      call x11ecran(xmm,ymm,xp,yp)
      if(verbose)then
        print*,' taille de l''ecran en mm.   :',xmm,ymm                 #FR
c       print*,' Screen size in mm.   :',xmm,ymm                        #GB
        print*,' taille de l''ecran en pixels:',xp,yp                   #FR
c       print*,' Size screen in pixels:',xp,yp                          #GB
      endif
c     taille de la fenetre initiale en pixels
      call x11fen(xpx,ypx,dxpx,dypx,border,border_h)
      if(verbose)then
        print*,' taille de la fenetre initiale en pixels:'              #FR
c       print*,' Initial window size initial in pixels:'                #GB
        print*,' xpx=',xpx,' ypx=',ypx,' dxpx=',dxpx,' dypx=',dypx
        print*,' Border de la fenetre initiale:',border                 #FR
c       print*,' Border of the initial window:',border                  #GB
     +      ,' border_h=',border_h
      endif
      coef=(10.*xp)/xmm ! convertion cm. --> pixel
c     taille de la fenetre graphique en pixels
      choix=ich(1)
      if(verbose)print*,' choix=',choix
      if(choix.eq.0)then
        x_aff=border
        y_aff=border+border_h
        dx_aff= min((xp*ich(2))/100-2*border,xp-x_aff-border)
        dy_aff= min((yp*ich(3))/100-2*border-border_h
     +              ,yp-y_aff-2*border-border_h)
        x_pad=x_aff
        y_pad=y_aff+dy_aff+ 3*border + 2*border_h
        dx_pad=dx_aff
        dy_pad=yp-y_pad-2*border-border_h
      elseif(choix.eq.1)then
        if(dxpx.ne.0.and.dypx.ne.0)then
          x_aff=xpx
          y_aff=ypx+border_h
          dx_aff=dxpx
          dy_aff=dypx*ich(3)/100
          y_pad= y_aff+dy_aff+3*border+2*border_h
          dy_pad= dypx-dy_aff-4*border-2*border_h 
        else
          x_aff=border
          y_aff=border
          dx_aff= min((xp*ich(2))/100-2*border-border_h
     +                      ,xp-x_aff-2*border-border_h)
          dy_aff= min((yp*ich(3))/100-2*border-border_h
     +                      ,yp-y_aff-2*border-border_h)
          y_pad= y_aff+dy_aff+border
          dy_pad= yp-y_pad
        endif
        x_pad= x_aff
        dx_pad= dx_aff
      elseif(choix.eq.2)then
        if(dxpx.ne.0.and.dypx.ne.0)then
          x_aff=border
          y_aff=border+border_h
          dx_aff= min((xp*ich(2))/100-2*border-border_h
     +                      ,xp-x_aff-2*border-border_h)
          dy_aff= min((yp*ich(3))/100-2*border-border_h
     +                      ,yp-y_aff-2*border-border_h)
          x_pad=xpx
          y_pad=ypx
          dx_pad=dxpx
          dy_pad=dypx
        else
          x_aff= border
          y_aff= border
          dx_aff= min((xp*ich(2))/100-2*border-border_h
     +                      ,xp-x_aff-2*border-border_h)
          dy_aff= min((yp*ich(3))/100-2*border-border_h
     +                      ,yp-y_aff-2*border-border_h)
          x_pad=border
          y_pad=border
          dx_pad=dx_aff
          dy_pad=dy_aff
        endif
      elseif(choix.eq.3)then
        if(dxpx.ne.0.and.dypx.ne.0)then
          x_aff=xpx
          y_aff=ypx+border_h
          dx_aff=dxpx
          dy_aff=dypx
          x_pad= border
          y_pad= border+border_h
          dx_pad=min((xp*ich(2))/100-2*border-border_h
     +                     ,xp-x_pad-2*border-border_h)
          dy_pad=min((yp*ich(3))/100-2*border-border_h
     +                     ,yp-y_pad-2*border-border_h)
        else
          x_aff=xpx
          y_aff=ypx
          dx_aff=min((xp*ich(2))/100-2*border-border_h
     +                     ,xp-x_aff-2*border-border_h)
          dy_aff=min((yp*ich(3))/100-2*border-border_h
     +                     ,yp-y_aff-2*border-border_h)
          x_pad= border
          y_pad= border+border_h
          dx_pad=dx_aff
          dy_pad=dy_aff
        endif
      elseif(choix.eq.4)then
        if(dxpx.ne.0.and.dypx.ne.0)then
          x_aff=xpx
          y_aff=ypx+border_h
          dx_aff= min(coef*ich(2)-2*border-border_h
     +                  ,xp-x_aff-2*border-border_h)
          dy_aff= min(coef*ich(3)-2*border-border_h
     +                  ,yp-y_aff-2*border-border_h)
          x_pad= border
          y_pad= border+border_h
          dx_pad=dxpx
          dy_pad=dypx
        else
          x_aff=xpx
          y_aff=ypx
          dx_aff= min(coef*ich(2)-2*border-border_h
     +                  ,xp-x_aff-2*border-border_h)
          dy_aff= min(coef*ich(3)-2*border-border_h
     +                  ,yp-y_aff-2*border-border_h)
          x_pad= border
          y_pad= border+border_h
          dx_pad=xp-x_aff-2*border
          dy_pad=yp-y_aff-2*border-border_h
        endif
      endif
      nbcolo=ich(5)
      choixtab=ich(6)
      mxfonts=maxfonts
      if(verbose)then
        print*,' x_pad=',x_pad,' y_pad=',y_pad
     +      ,' dx_pad=',dx_pad,' dy_pad=',dy_pad
        print*,' x_aff=',x_aff,' y_aff=',y_aff
     +      ,' dx_aff=',dx_aff,' dy_aff=',dy_aff
      endif
      call x11device(choix,x_pad,y_pad,dx_pad,dy_pad
     +                    ,x_aff,y_aff,dx_aff,dy_aff,border
     +     ,nbcolo,nbplans,fcolor,fstereo
     +     ,sizefonts,namefonts,nbchar,nbfonts,mxfonts,choixtab)
c     analyse des noms des polices et des tailles
      do 5679 i=0,nbfonts-1
c       decoupe du nom de la font en champs separes par '-'
        do 5674 k=1,32
          tab(k)=nbchar(i)
5674    continue
        k=0
        do 5673 j=1,nbchar(i)
          if(namefonts(i)(j:j).eq.'-')then
            k=k+1
            tab(k)=j
          endif
5673    continue
c       taille de la font
        if(tab(8)-tab(7)-1.eq.1)then
          read(namefonts(i)(tab(7)+1:),'(i1)')sizefonts(i)
        elseif(tab(8)-tab(7)-1.eq.2)then
          read(namefonts(i)(tab(7)+1:),'(i2)')sizefonts(i)
        elseif(tab(8)-tab(7)-1.eq.3)then
          read(namefonts(i)(tab(7)+1:),'(i3)')sizefonts(i)
        else
          print*,'TAB(7)=',tab(7),' TAB(8)=',tab(8)
          sizefonts(i)=-1
          print*,i,'  on saute  "',namefonts(i)(1:nbchar(i)),'"'
        endif
c       analyse de l'epaisseur de la font
        if(namefonts(i)(tab(3):tab(4)).eq.'-bold-')then
          bold(i)=2
        elseif(namefonts(i)(tab(3):tab(4)).eq.'-semibold-')then
          bold(i)=1
        elseif(namefonts(i)(tab(3):tab(4)).eq.'-medium-')then
          bold(i)=0
        else
          bold(i)=-1
        endif
c       analyse du "style" de trace de la font
        if(namefonts(i)(tab(4):tab(5)).eq.'-i-')then
          iro(i)='i'
        elseif(namefonts(i)(tab(4):tab(5)).eq.'-r-')then
          iro(i)='r'
        elseif(namefonts(i)(tab(4):tab(5)).eq.'-o-')then
          iro(i)='o'
        else
          iro(i)='?'
        endif
c        print*,i,'   ',namefonts(i)(1:nbchar(i))
c     +    ,'  bold=',bold(i),' iro=',iro(i),' size=',sizefonts(i)
5679  continue
      call x11szscrn(dx_aff,dy_aff)
      xmin=0.
      xmax=dx_aff/coef
      ymin=0.
      ymax=dy_aff/coef
      if(verbose)then
        print*,' taille de la fenetre en cm.   :', xmax,ymax            #FR
c       print*,' size of the window in cm.   :', xmax,ymax              #GB
        print*,' taille de la fenetre en pixels: dx_aff='               #FR
c       print*,' size of the window in pixels: dx_aff='                 #GB
     +      ,dx_aff,' dy_aff=',dy_aff
        print*,' coef=',coef,', ', nint(coef*2.54) ,' point/inch '
      endif
c     epaisseur  en m.m.
      epais = 0.1
c     epaisseur en pixels
      iepais=max(int(coef*epais/10.),1)
c     continue par defaut
      type = 0
      gauche = .true.
      if(nbcolo.eq.2)then
c       noir et blanc
        color=1
        icolor=1
        r(0)=0.
        v(0)=0.
        b(0)=0.
        r(1)=1.
        v(1)=1.
        b(1)=1.
        call x11blackwhite(icolor)
      elseif(fcolor.ne.0)then  
c       couleur
        call x11initrvb(nbcolo,r,v,b,color,icolor)
        call x11loadcolor(icolor)
      else
c       gris
        call x11initrvb(nbcolo,r,v,b,color,icolor)
        print*,' GRIS color=',color,' icolor=',icolor
        call x11loadcolor(icolor)
      endif
      if(verbose)print *,' color pas default :',color,icolor
      fac=.false.
      stereo=.false.
      nufont=-1
      taille  = 0.4*coeftxt
c     taille en pixels
      pxtaille=taille*coef*1.4
      ecartx=100000
      j=0
      do 87655 i=0,nbfonts-1
        if(abs(pxtaille-sizefonts(i)).lt.ecartx)then
           j=i
           ecartx=abs(pxtaille-sizefonts(i))
        endif
87655 CONTINUE
      nufont=j
      newfont=j
      if(verbose)then
        print*,'f3d init : on a charge la police :',nufont              
     +      ,namefonts(nufont)(1:nbchar(nufont))
        print*,'nufont=',nufont, ' (nouvelle recherche de police) '
      endif
      call x11loadfont(nufont,namefonts(nufont))
      pxtaille=sizefonts(nufont)
      sens=0.
      jeux=0
      deltax=0.
      deltay=0.
      call x11thick(iepais)
      call x11draw3(type)
      oldclip=-1
      OldClipRect(1)=1
      OldClipRect(2)=1
      OldClipRect(3)=1
      OldClipRect(4)=1
      return
c
2     continue
c        in:
c         i1,i2,i3
c     caracteristiques graphiques (si <0 on ne les prends pas en compte)
c     i1=intensitee
c     i2= si stereo ( droite=4  / gauche=2 )
c     i3=numero de la couleur
      if(i1.ge.0)then
        intens=i1
      endif
      if(stereo)then
        if(i3.ge.0)then
          color=i3
          icolor=min(color,nbcolo-1)
        endif
        if(i2.ge.0)then
         cote=i2
c        faire le changement de couleur ad_hoc
         call x11setplanmask(cote)
         vv1=rs(icolor)
         vv2=vs(icolor)
         vv3=bs(icolor)
         intens=min(max(int((0.3*vv1+0.59*vv2+0.11*vv3)*16.),0),15)
cc            print *,'perifx11: i2, intens, icolor  = ',i2,intens,icolor
cc     +        ,vv1,vv2,vv3
         if(i2.eq.2)then
            gauche = .true.
            call x11loadcolor(intens)
          else
            gauche = .false.
            i14=intens*16
            call x11loadcolor(i14)
          endif
        endif
        return
      endif
 
      if(i3.ge.0)then
        if(color.ne.i3) then
          color=i3
          if(nbcolo.eq.2)then
c           noir et blanc }
            if(color.eq.0)then
c             fond
              ii=0
            else
              ii=1
            endif
            if(ii.ne.icolor)then
              icolor=ii
              call x11blackwhite(icolor)
c              print*,'call x11blackwhite(',icolor,')',count
c              count=0  
            endif
          else
c           couleur ou gris
            ii=min(color,nbcolo-1)
            if(ii.ne.icolor)then
              icolor=ii
              call x11loadcolor(icolor)
c              print*,'call x11loadcolor(',icolor,')',count
c              count=0  
            endif
          endif
        endif
      endif
      return
c
3     continue
c       call  draw3
c       call  thick
c      in:
c       i1,v1(1)
c     type trace des lignes
c     i1=type trace (si <0 on ne trace pas la ligne ou le texte)
c     v1(1) = epaisseur du trait en millimetres (si <0 on ne le prend pa
      if(i1.ne.type)then
        type=i1
        if(type.ge.0)then
          call x11draw3(type)
c          print*,'call x11draw3(',type,')'
        endif
      endif
      if(v1(1).ge.0. .and. v1(1).ne.epais)then
        epais =v1(1)
        ii=max(int(coef*epais/10.),1)
        if(ii.ne.iepais)then
          iepais=ii
          call x11thick(iepais)
c          print*,'call x11thick(',iepais,')'
          goto 8888    !  mise a jour epaisseur des textes
        endif
      endif
      return
c
4     continue
c     ligne
c     in:
c        v1(1:2),v2(1:2)
c     v1,v2  extremites de la ligne en c.m.
      if(type.lt.0)return
c      count=count+1  ! nombre de ligne tracees entre 2 changement de coul
      if(fac)then
       if(gauche) then
        indx=min(indx+1,maxptf)
        if(indx.eq.0)then
          icoor(0,indx)=    coef*v1(1)
          icoor(1,indx)=dy_aff-coef*v1(2)
          indx=min(indx+1,maxptf)
          icoor(0,indx)=    coef*v2(1)
          icoor(1,indx)=dy_aff-coef*v2(2)
        else
          icoor(0,indx)=    coef*v2(1)
          icoor(1,indx)=dy_aff-coef*v2(2)
        endif
       else
        indxd=min(indxd+1,maxptf)
        if(indxd.eq.0)then
          icoord(0,indxd)=    coef*v1(1)
          icoord(1,indxd)=dy_aff-coef*v1(2)
          indxd = min(indxd+1,maxptf)
          icoord(0,indxd)=    coef*v2(1)
          icoord(1,indxd)=dy_aff-coef*v2(2)
        else
          icoord(0,indxd)=    coef*v2(1)
          icoord(1,indxd)=dy_aff-coef*v2(2)
        endif
       endif
      else
        ix14=coef*v1(1)
        iy14=dy_aff-coef*v1(2)
        ix24=coef*v2(1)
        iy24=dy_aff-coef*v2(2)
        call x11linsrn(ix14,iy14,ix24,iy24)
      endif
      return
c
 
5     continue
c     texte
c     in:
c       i1,v1(1:2),string(1:i1)
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      if(type.lt.0)return
      if(i1.eq.1.)then
        if(zcentr(string(1:1),v1(1),v1(2),taille,x11flinsrn).eq.1)return
      endif
      if(newfont.ne.nufont)then
        nufont=newfont
        call x11loadfont(nufont,namefonts(nufont))
        pxtaille=sizefonts(nufont)
c          print*,'P_X11:on a charge la fonte :'
c     +    ,namefonts(nufont)(1:nbchar(nufont))
c          print*,' taille demandee:',taille,' trouvee:',pxtaille/coef
      endif
c       texte normal en
c                x= v1(1)-taille_x*deltax
c                y= v1(2)-taille_y*deltay
c                   avec taille_x et taille_y encombrement du texte en x
c                                             et en y .
      if(sens.eq.0.)then
        pxlong=pxtaille
        i14=i1
        call x11textextend(nufont,string,i14,pxlong,pxtaille)
        ix14 =      int( coef*v1(1)-pxlong  *deltax )
        iy14 = dy_aff- int( coef*v1(2)-pxtaille*deltay )
        call x11txtsrn(string(1:i1),i14,ix14,iy14)
      else
        call ztxt(string(1:i1),i1,v1(1),v1(2),sens,deltax,deltay
     +            ,taille,x11draw1car)
      endif
      return
 
6     continue
c     in:
c       i1
c     debut zone designable
c      i1=nom a donner a la zone
      return
 
7     continue
c     fin  de zone designable
      return
 
8     continue
c      in:
c        v1(1),v2(1),i1
c     caracteristique de trace du texte  (drw3tx)
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux (police)
      if(    i1           .eq.jeux
     + .and. v2(1)        .eq.sens
     + .and. v1(1)*coeftxt.eq.taille)then
         return
      endif
      jeux=i1
c     sens en radians
      sens=v2(1)
      if(taille.ne.v1(1)*coeftxt)then
c       taille en cm limitee a 1.5
        taille=min(max(v1(1)*coeftxt,0.2),1.5)
      endif
8888  continue
c     taille en pixels
      pxtaille=taille*coef*1.4
      if(iepais.gt.1) then
         typefont='-bold-'
      else
         typefont='-medium-'
      endif
      ltypefont = index(typefont,' ')-1
      ecartx  = 100000
      ecartxx = 100000
      j  = 0
      jj = 0
      do 87656 i=0,nbfonts-1
        ecartyyy=abs(pxtaille-sizefonts(i))
        if(iepais.gt.4.and.bold(i).eq.2)then
           k=1
        elseif(iepais.gt.2.and.bold(i).eq.1)then
           k=1
        elseif(iepais.le.2.and.bold(i).eq.0)then
           k=1
        endif
        if(jeux.eq.0.and.iro(i).eq.'r')then
          kk=1
        elseif(jeux.eq.1.and.iro(i).eq.'o')then
          kk=1
        elseif(jeux.eq.2.and.iro(i).eq.'i')then
          kk=1
        else
          kk=1
        endif
        if( iro(i).eq.'r'
     +    .and. index(namefonts(i),'-bitstream-charter-').ne.0
     +    .and. index(namefonts(i),typefont(1:ltypefont)).ne.0
C     +    .and.   index(namefonts(i),'-100-100-').ne.0
     +    .and.   ecartyyy.le.ecartxx)then
          jj =i
          ecartxx=ecartyyy
        endif
        if(k.ne.0.and.kk.ne.0
     +  .and.ecartyyy.le.ecartx)then
          if(ecartyyy.eq.ecartx) then
            if (iro(i).eq.'r') then
              j = i
              ecartx=ecartyyy
            endif
          else
              j = i
              ecartx=ecartyyy
          endif
        endif
87656 CONTINUE
      if (jj.ne.0.and.(ecartx-ecartxx).le.2) then
        j=jj
      elseif(jj.ne.0) then
c         print *,'load    de : ',namefonts(j )(1:nbchar(j )),ecartx
c         print *,'plutot que : ',namefonts(jj)(1:nbchar(jj)),ecartxx
      else
c         print *,'load    de : ',namefonts(j )(1:nbchar(j )),ecartx
c     +            ,' ou (0)' ,typefont(1:ltypefont)
      endif
      newfont=j
      return
 
9     continue
c      in:
c        i1
c     debut de facette i1=0 exterieure, i1=1 interieure(trou)
c          debfac(0)
c            ...
c          debfac(1)
c            ...
c          debfac(1)
c            ...
c          finfac
      fac=.true.
      indx=-1
      indxd=-1
      return
c
10    continue
c     fin de facette  on  trace une facette de indx+1 sommets
      if(stereo) then
c       print *,'fin facette intens =',intens,indx,indxd,gauche
       ix14=2
       call x11setplanmask(ix14)
       call x11loadcolor(intens)
       ix14=indx+1
       call x11facette(icoor,ix14)
       ix14=4
       call x11setplanmask(ix14)
       ix14=intens*16
       call x11loadcolor(ix14)
       ix14=indxd+1
       call x11facette(icoord,ix14)
       if(gauche) then
         ix14=2
         call x11setplanmask(ix14)
         call x11loadcolor(intens)
       endif
      else
c       fminx=icoor(0,0)
c       fmaxx=icoor(0,0)
c       fminy=icoor(1,0)
c       fmaxy=icoor(1,0)
c       do i=1,indx
c         fminx=min(fminx,icoor(0,i))
c         fmaxx=max(fmaxx,icoor(0,i))
c         fminy=min(fminy,icoor(1,i))
c         fmaxy=max(fmaxy,icoor(1,i))
c       enddo
c       if(fmaxx-fminx.le.1)return
c       if(fmaxy-fminy.le.1)return
       ix14=indx+1
       call x11facette(icoor,ix14)
      endif
      fac=.false.
      indx=-1
      return
c
11    continue
c     clean de l'ecran (on imprime)
      ix14=0
      call x11setplanmask(ix14)
      call x11clean()
      return 

12    continue
c     in:
c       ich(1),i1
c     display du segment  de numero ich(1)
c     i1=0 affichage normal, i1=1 mise en evidence du segment
      call viderbuff
      return

13    continue
c     in:
c       ich(1)
c     open du segment de numero ich(1), il est cree eteint.
c        si il existe deja, il complete
      return

14    continue
c     close fermeture du segment ouvert
      return

15    continue
c     in:
c       ich(1)
c     kill du segment de numero ich(1)
      return

16    continue
c     in:
c       ich(1)
c     effacement du segment de numero ich(1)
      return

17    continue
c      out:
c        v1(1:4)
c     renvoie la taille de l'ecran dans v1
c     taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      call x11szscrn(dx_aff,dy_aff)
      xmin=0.
      xmax=dx_aff/coef
      ymin=0.
      ymax=dy_aff/coef
      v1(1)=xmin
      v1(2)=xmax
      v1(3)=ymin
      v1(4)=ymax
      return
c
18    continue
c     teste si le segment de numero ich existe
c     in:
c        ich(1)=numero du segment
c     out:
c        i2= 0 si nom existe
c        i2#0  si nom n'existe pas
       i2=1
      return
c
19    continue
c     renvoie le numero du segment suivant
c     in:
c       i1=1 initialisation de la recherche des noms
c       i1=0 nom suivant
c     out:
c       i2=0 si la cle suivante existe
c       i2=1 s'il n'y a plus de cle
c       ich(1)=numero du segment
      i2=1
      return

20    continue
c     update des modifications , on met l'ecran a jour
      call viderbuff
      return
c
21    continue
c     fin  in:
c     i1=numero du device  si i1>0 fermeture total   sinon  partielle
      i14=i1
      call x11enddev(i14)
      return
c
22    continue
c     stereo  in :i1=1 (oui) i1=0 (non)
c             out: i2=0 ok on fait la stereo
c                  i2#0 on ne peut pas faire
      if(fstereo.ne.0)then
c       on peut la faire
        i2=0
        if(i1.eq.1.and..not.stereo)then
c          print *,'passe de non stereo a stereo',nbcolo
c         sauve l'ancienne table
          do i=0,nbcolo-1
            rs(i)=r(i)
            vs(i)=v(i)
            bs(i)=b(i)
          enddo
c         table de couleur stereo
          i=0
          do  ir=0,15
            do  iv=0,15
              vi=(iv/15.)*155.
              ri=(ir/15.)*255.
              r(i)=ri/255.
              v(i)=vi/255.
              b(i)=0.
              i=i+1
            enddo
          enddo
          do j=i,nbcolo-1
             r(j) = 1
             v(j) = 1
             b(j) = 1
          enddo
          ix14=nbcolo-1
          call x11changecolormap(r, v, b, r, v, b, 0,ix14, kk)
          vv1=rs(icolor)
          vv2=vs(icolor)
          vv3=bs(icolor)
          intens=min(max(int((0.3*vv1+0.59*vv2+0.11*vv3)*16.),0),15)
        elseif(i1.eq.0.and.stereo)then
c          print *,'passe de stereo a non stereo ',nbcolo
          ix14=nbcolo-1
          call x11changecolormap(rs, vs, bs, r, v, b, 0, ix14, kk)
          ix14=0
          call x11setplanmask(ix14)
          gauche = .true.
        else
c          print *,'on etait deja en mode normal stereo=',stereo
          return
        endif
c        icolor=1
c        color=1
        call x11loadcolor(icolor)
        stereo=i1.eq.1
      else
        i2=1
      endif
      return
 
23    continue
c      inqcol: out:
c               v1(1),v2(1),v3(1)
c              renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
c       print*,'inqcol color=',color,' r,v,b='
c     +  ,r(color),v(color),b(color)
       v1(1)=r(color)
       v2(1)=v(color)
       v3(1)=b(color)
       return

24    continue
c     setcol:in:
c             v1(1),v2(1),v3(1)
c              force v1(1),v2(1),v3(1) [0...1] comme couleur courante
c         color = couleur courante
      if(nbcolo.eq.2)then
c       noir et blanc
        if(v1(1).eq.r(0).and.v2(1).eq.v(0).and.v3(1).eq.b(0))then
c         inverse, trace avec la couleur du fond
          ii=0
        else
c         normale
          ii=1
        endif
        if(ii.ne.icolor)then
          icolor=ii
          color=ii
          call x11blackwhite(icolor)
c          print*,'setcol: call x11blackwhite(',icolor,')',count
c          count=0
        endif
      elseif(fcolor.eq.0)then
c       gris
        i=nbcolo
        if(v1(1).eq.r(0).and.v2(1).eq.v(0).and.v3(1).eq.b(0))then
          ii=0
        elseif(  abs(v1(1)-v2(1)).le.eps
     +      .and.abs(v2(1)-v3(1)).le.eps
     +      .and.abs(v3(1)-v1(1)).le.eps
     +  )then
c         on desire un gris
          ii=zfndtc(v1(1),v2(1),v3(1),r,v,b,i)
        else
c         autre couleur desiree que le gris on la converti en gris
          rr=0.3*v1(1)+0.59*v2(1)+0.11*v3(1)
          vv=rr
          bb=rr
          ii=zfndtc(rr,vv,bb,r,v,b,i)
        endif
        if(ii.ne.icolor)then
          icolor=ii
          color=ii
          call x11loadcolor(icolor)
c          print*,'setcol: call x11loadcolor(',icolor,')',count
c          count=0
        endif
      elseif(fcolor.ne.0)then
c       couleur
        i=nbcolo
        if(stereo)then
          rr=v1(1)
          vv=v2(1)
          bb=v3(1)
c          rr=0.3*rr+0.59*vv+0.11*bb
c          vv=rr
c          bb=0.
          ii=zfndtc(rr,vv,bb,rs,vs,bs,i)
          intens=min(max(int((0.3*rr+0.59*vv+0.11*bb)*16.),0),15)
          icolor=ii
          color=ii
          call x11setplanmask(cote)
          if(gauche)then
             call x11loadcolor(intens)
          else
             i14=intens*16
             call x11loadcolor(i14)
          endif
          return
        else
           ii=zfndtc(v1(1),v2(1),v3(1),r,v,b,i)
        endif
        if(ii.ne.icolor)then
           icolor=ii
           color=ii
           call x11loadcolor(icolor)
c     print*,'setcol: call x11loadcolor(',icolor,')',count
c          count=0
        endif
c     print*,'setcol :icolor=',icolor,' rvb=',v1(1),v2(1),v3(1)
      endif
      return 

25    continue
c     inbcol: out:
c               i1 = le nombre de couleurs possibles  (>=2)
       i1=nbcolo
      return

26    continue
c     settbc: in:
c              v1(1:i2-i1+1),v2(1:i2-i1+1),v3(1:i2-i1+1),i1,i2
c             out:
c              i3
c             force v1(1:i2-i1+1),v2(1:i2-i1+1),v3(1:i2-i1+1) [0..1] dan
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3#0
c        print*,'PERIF X11 TABLE DE COULEUR MODIFIABLE'
c      table modifiable
      if(stereo.or.choixtab.eq.1.or.(choixtab.eq.0.and.fcolor.eq.0))then
c       non modifiable
        i3=1
      else
        i14=i1
        i24=i2
        i34=i3
        call x11changecolormap(v1, v2, v3, r, v, b, i14, i24, i34)
        i3=i34
      endif
      return

27    continue
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:i2-i1+1),v2(1:i2-i1+1),v3(1:i2-i1+1)
c             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
c             la table de couleur courante entre les indices i1 et i2 in
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       j=0
       do 87657 i=i1,i2
         j=j+1
         v1(j)=r(i)
         v2(j)=v(i)
         v3(j)=b(i)
87657  CONTINUE
      return

28    continue
c--------  clip hardware sur le rectangle defini par v1(1:4) -----------
c       in:
c         v1(1:4) = xmin,xmax,ymin,ymax en c.m.
c         i1 = 1 => clip
c         i1 = 0 => pas de clip
      if(i1.eq.1) then
        ClipRect(1) = v1(1)*coef
        ClipRect(2) = dy_aff-v1(4)*coef
        ClipRect(3) = nint((v1(2)-v1(1))*coef)
        ClipRect(4) = nint((v1(4)-v1(3))*coef)
      else
        ClipRect(1) = 0
        ClipRect(2) = 0
        ClipRect(3) = dx_aff
        ClipRect(4) = dy_aff
      endif
      if(oldclip.ne.i1
     +  .or.OldClipRect(1).ne.ClipRect(1)
     +  .or.OldClipRect(2).ne.ClipRect(2)
     +  .or.OldClipRect(3).ne.ClipRect(3)
     +  .or.OldClipRect(4).ne.ClipRect(4)
     +)then
c        print *,'P_X11:ClipHard',i1,ClipRect
        oldclip=i1
        OldClipRect(1) =ClipRect(1)
        OldClipRect(2) =ClipRect(2)
        OldClipRect(3) =ClipRect(3)
        OldClipRect(4) =ClipRect(4)
        call X11ClipHard(ClipRect)
      endif
      return

29    continue
c     inqfac: out:
c            i1=0 si effacement selectif
c               ( c.a.d. si prioritee temporelle pour le filling)
c            i1#0 si pas d'effacement selectif
      i1=0
      return

30    continue
c     inqcur: out:
c           i1=0 si il existe des entrees associes a ce device
c                  device(n) ==> devici(n)
c           i1#0 si pas d'entrees associees a ce device
      i1=0
      return

31    continue
c     inqmqt: out:
c              i1=0 si qualitee max du text est hard_ware
c                        (le text soft est plus mauvais que le hard )
c              i1=1 si qualitee max du text est soft_ware
c                        (le text hard est plus mauvais que le soft )
      i1=0
      return

32    continue
c      in:
c        v1(1:2)
c     ctrtxt: centrage des textes .
c               v1(1) => deltax,  v1(2)=deltay
c      deltay=1 --->
c      deltay=0 --->texte
c                   ^   ^
c                   |   |
c        deltax=0 - -   |-  deltax=1
      deltax = v1(1)
      deltay = v1(2)
      return

33    continue
c     inqsgm  out: i1=nombre maxi de segments geres ( 0= aucun )
c      inquire du nombre maxi de segments geres
c      si i1 >0 cela signifie que l'on gere correctement TOUTES les inst
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return 

34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=color
      return
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX , I2 =CHOIX2, ICH(1),STRING)
C          CHOIX  = UN EVENTUEL CHOIX >=0  D'UN TERMINAL PARTICULIER 
C                   DE SORTIE
C                         0 -> PAS DE CHOIX ON LAISSE LE DRIVER 
C                              CHOISIR UNE SORTIE STANDARD POUR 
C                              L'INSTALATION 
C                        #0 -> ON CHOISI UN TERMINAL PARTICULIER POUR 
C                              LA SORTIE
C          CHOIX2 = UN EVENTUEL CHOIX >=0  SUR LES POSSIBILITEES 
C                                     COULEURS DU TERMINAL DE SORTIE 
C                                     CHOISI PRECEDEMENT
C                         0 PAS DE CHOIX: ON LAISSE LE DRIVER CHOISIR
C                            AUTOMATIQUEMENT SELON l'ECRAN  
C                         1 CHOIX D'UNE SORTIE N/B
C                         2 CHOIX D'UNE SORTIE COULEUR
      call wchars('HARD-COPY X11 NEW')
      buf(1:)=' '
      i=1
c     lecture des options utilisateur ou demande de help            
      call rchars(
     +         'Options ( ? pour le help) '                             #FR
c    +         'Options ( ? for the help) '                             #GB
     +         ,buf,i)
      if(index(buf(1:i),'?').ne.0)then
c       IMPRESSION DU HELP
c          impression des options
        call hcopts(0, buf(1:i),xxmax,yymax,horiz,dlf,imp
     +       ,gris,lcolor,paper,xdef,xpapier,ydef,ypapier,fname,sizef
     +       ,forma,printer_name)
        goto 35
      endif
!        decodage des options
      call hcopts(1, buf(1:i),xxmax,yymax,horiz,dlf,imp
     +        ,gris,lcolor,paper,xdef,xpapier,ydef,ypapier,fname,sizef
     +        ,forma,printer_name)
      if(sizef .le. 0)then
        fname='/tmp/hard_copy'
        sizef=14
      endif
      stream=15
      call getunf(stream,fname,'.ps')
      sizef=longg(fname)
      if(printer_name .eq. ' ')then
        printer=' '
      else
        printer=' -printer '//printer_name
      endif
      if(.not.imp)then
          call wchars('le PostScript est dans ' // fname(1:sizef))      #FR
c         call wchars('the PostScript code is in ' // fname(1:sizef))   #GB
      elseif(dlf) then
          call wchars('Impression et destruction de '//fname(1:sizef))  #FR
c         call wchars('Printing and then deleting '//fname(1:sizef))    #GB
      else
          call wchars('Impression sans destruction de '//fname(1:sizef))#FR
c         call wchars('Printing without deleting '//fname(1:sizef))     #GB
      endif
      call wchars('-----------------------------------------------')
c        recupere le numero de la fenetre en hexa
      call x11hardcopy(xwindow,len(xwindow))
!        envoie du hardcopy 
      xpr='prf_f3d -hardcopyX11 ' // xwindow  // ' -'//forma
      lxpr=longg(xpr)
      if(horiz)then
        xpr(lxpr+1:) = ' -h'
        lxpr=longg(xpr)
      else
        xpr(lxpr+1:) = ' -v'
        lxpr=longg(xpr)
      endif
      if(.not.paper)then
        xpr(lxpr+1:) = ' -slide'
        lxpr=longg(xpr)
      endif
      if(lcolor)then
        xpr(lxpr+1:)= '  -color'
        lxpr=longg(xpr)
      elseif(gris)then
        xpr(lxpr+1:) = ' -gray '
        lxpr=longg(xpr)
      else
        xpr(lxpr+1:)= ' -bw '
        lxpr=longg(xpr)
      endif
      if(.not.dlf)then
        xpr(lxpr+1:)= ' -nd '
        lxpr=longg(xpr)
      endif
      if(.not.imp)then
        xpr(lxpr+1:)= ' -np '
        lxpr=longg(xpr)
      else
        xpr(lxpr+1:)= printer   ! nom de l'imprimante de sortie
        lxpr=longg(xpr)
      endif
      if(xdef .and. ydef)then
        write(xpr(lxpr+1:),'(a,i4,a,i4)')
     +       ' -sxy ',int((595/21.)*xxmax),' ',int((595/21.)*yymax)
      elseif(xdef)then
        write(xpr(lxpr+1:),'(a,i4)')
     +       ' -sx ',int((595/21.)*xxmax)
      elseif(ydef)then
        write(xpr(lxpr+1:),'(a,i4)')
     +       ' -sy ',int((595/21.)*yymax)
      endif
      lxpr=longg(xpr)

      write(xpr(lxpr+1:),'(a,a)') ' -f ' , fname(1:sizef)
      lxpr=longg(xpr)
c      xpr(lxpr+1:lxpr+1)=char(0)
c      fname(sizef+1:sizef+1)=char(0)
c      print*,'lxpr=',lxpr,' XPR="',xpr(1:lxpr),'"'
      call exec(xpr(1:lxpr))
      call wchars('FIN HARD-COPY X11 NEW')
      RETURN
 
36    CONTINUE
C     COMMENTAIRE string(1:l1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      RETURN
      end
