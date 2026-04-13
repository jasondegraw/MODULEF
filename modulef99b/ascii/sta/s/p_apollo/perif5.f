      subroutine perif5(icodop,v1,v2,v3,i1,i2,i3,ich,string)
c     APOLLO automatique en direct fenetre utilisateur  
c                           ==========================
      save
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/gpr.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/pad.ins.ftn'
      include '/sys/ins/sio.ins.ftn'
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*)string
c
      real pis2,pi
      parameter(pi=3.141592653,pis2=pi/2.)
c
c      tableau de l'inquire complet de la becanne
      integer*2 inquire(32)
      integer*2 disp_len_r
      integer droite,gauche
      parameter(droite=4,gauche=2)
      integer d_g
c     table de couleur format apollo
      integer itabco(0:255),sauvtabco(0:255)
c     table de couleur stereo format apollo
      integer tabcos(0:255)
c     table de couleur courante format normal
      real r(0:255),v(0:255),b(0:255)
      real rs(0:255),vs(0:255),bs(0:255)
      logical couleur,stereo,lgq
      logical symbole_c
      integer zfndtc
      double precision dinfo
      real random
      external symbole_c,uncar_apollo,zfndtc,dinfo,random
      logical greyscale
c     couleur initiale du fond set du texte
      real coulf(3,0:6),coult(3,0:6)
c
c     taille d'un caractere
c
      integer*2 txsize(2),taille
      integer ibitdes
 
c     noms des segments
      integer maxnoms
      parameter(maxnoms=256)
      integer noms(0:maxnoms)
      logical existnoms(maxnoms)
      integer ptnom
c
c      external findnm
c      integer findnm
c
      common/coef_apollo/coef,taille_cm,size_scrn,mode,pad_g
      real coef,taille_cm,size_scrn(2)
      integer*2 mode,pad_g
      common /bensapollo_ecran/ size
      integer*2 size(2),hplane,lensid,ix(100,2),iy(100,2),size_ecran(2)
      integer *2 p1(2),p2(2),p3(3),window_no
      integer indx,indxdg(2),epais,jeux,itype,icoul,iymax,ist,i3old
      integer color,imaxi,idg,k,intens,intenss,icouls,colors
      real thick
      real vv1,vv2,vv3
      real xx1,yy1,s,t,x,y,sens,ri,vi,xx,yy,deltax,deltay
      integer i,j,ib,ir,iv,ic,type_init,ii
      real dd1,dd,nx,ny,dx,dy,rr,vv,bb
      logical face
      integer disp_desc
      character*80 sid
c
c     indentificateur du pad
c      window1 partie alpha_nu (direct)
c      window  partie graphique (direct)
      integer*2 window1(4),window(4),fenetre_clip(4)
      integer*2 old_fenetre_clip(4)
c     pad initial
      integer*2 pad_init(4)
      integer line,eof_linenum
      integer*2 x_offset,y_offset
      logical value
c     position cliquee du pad
      integer*2 x1_pad,y1_pad,x2_pad,y2_pad
      character*1 c_pad
 
c     configuration du terminal
      integer*2 config,display_config
 
c     taille de la table de couleur
      integer siztaco
c     nombre de couleurs accesssible par l'utilisateur
c      dans la table de couleurs du terminal
      integer nbcolo
c     indices de debut des couleurs accessibles de la table de couleur
      integer ideb2,ideb,ifin
c     nombre de couleurs apres les ideb
      integer delta2
 
      double precision dtime
      integer itime
 
      real offset,minimum
      parameter(offset=0.8,minimum=128)
 
c     choix de l'affichage
      integer borrow,std,pad_bas,pad_auto,pad_clic,full,pad_data,no_pad
      parameter(borrow=-1)
      parameter(std=0)
      parameter(pad_bas=1)
      parameter(pad_auto=2)
      parameter(pad_clic=3)
      parameter(full=4)
      parameter(pad_data=5)
      parameter(no_pad=6)
 
c    cccccccccccc include des parameters definissants les textes
c       cccccccccccc
      character*12 blancs
      character*60 txt1
      character*80 txt2
      character*80 txt3
      character*80 txt4
      character*80 txt5
      character*80 txt6
      character*80 txt7
      character*80 txt8
      character*80 txt9
      character*80 txt10
      character*80 txt11
      character*80 txt12
      character*80 txt13
      character*80 txt14
      character*80 txt15
      character*80 txt16
      character*80 txt17
      character*80 txt18
      character*80 txt19
      character*80 txt20
      character*80 txt21
      character*80 txt22
      character*80 txt23
      character*40 txt24
      character*80 txt25
      character*80 txt26
      character*80 txt27
 
      parameter (blancs='           ')
      parameter (txt1='APOLLO          (entrees possibles)')
      parameter
     +(txt2=blancs // '= -1 affichage plein ecran en mode BORROW'
     +                      //' (Permet la stereo)')
      parameter
     +(txt3=blancs // '= 0 affichage plein ecran '
     +                      //'et dialogue dans zone en bas')
      parameter
     +(txt4=blancs //'= 1 affichage dans le pad '
     +                     //'et dialogue dans zone en bas')
      parameter
     +(txt5=blancs //'= 2 affichage dans le pad '
     +                    //'et dialogue dans zone automatique')
 
      parameter
     +(txt6=blancs //'= 3 affichage dans le pad '
     +                    //'et dialogue dans zone cliquee')
      parameter
     +(txt7=blancs //'= 4 affichage plein ecran'
     +                   //' et dialogue deriere l''ecran')
      parameter
     +(txt8=blancs //'= 5 affichage dans le pad'
     +                  //' et dialogue dans zone donnee')
      parameter (txt9='Choisissez l''ecran')
      parameter (txt10='xmin de la fenetre en % de l''ecran')
      parameter (txt11='ymin de la fenetre en % de l''ecran')
      parameter (txt12='xmax de la fenetre en % de l''ecran')
      parameter (txt13='ymax de la fenetre en % de l''ecran')
      parameter (txt14= blancs // '        couleur du fond?')
      parameter (txt15=blancs // 'noir   .....  0')
      parameter (txt16=blancs // 'blanc  .....  1')
      parameter (txt17=blancs // 'gris   .....  2')
      parameter (txt18=blancs // 'bleu   .....  3')
      parameter (txt19=blancs // 'jaune  .....  4')
      parameter (txt20=blancs // 'rose   .....  5')
      parameter (txt21=blancs // 'brun   .....  6')
      parameter (txt22='Donnez la couleur initiale du fond')
      parameter (txt23='Erreur perif5 (APOLLO). Codop inconnu')
      parameter (txt24='initialisation du peripherique APOLLO')
      parameter (txt25='APOLLO: pad trop petit en hauteur, on grossi')
      parameter (txt26='APOLLO: fenetre alpha_nu standart trop petite')
      parameter (txt27='demerdez vous pour mettre votre pad la ou'
     $    //' il vous plait et tapez (RC)')
c    ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c      ccccc
c
      integer itabb(24)   ! couleurs suplementaires pour finir la table
      data itabb/
     + 3836385,6137698,10009561,3243390,10723957,
     + 12293440,10877549,12570013,5566277,10107260,
     + 15688308,7581770,7189736,11269229,5545610,
     + 7158159,3953205,11002681,2862909,6703453,
     + 12789496,8765692,3038153,16699833/
c
c     couleurs des differents fonds a l'initialisation
      data  coulf/  0.,  0.,  0.,       1.,  1.,  1.,
     +             .75, .75, .75,      .8,   1.,  1.,
     +              .95,.95, .75 ,     .99 ,  .75,  .7 ,
     +               .9, .8,  .7/
c     couleurs des differents textes a l'initialisation
      data  coult/  1., 1., 1.,       0.,  0.,  0.,
     +              1., .5, .5,       0.,  0.,  0.,
     +              0., 0., 0.,       0.,  0.,  0.,
     +              0., 0., 0./
 
c
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
      if(icodop.lt.0)then !interrogation du device
        if(    icodop.eq.-1)then ! impression dans i1= numero d'ordre
          call wchari(i1,txt1)
          return
        elseif(icodop.eq.-2)then ! definition des parametre d'appel avec
          call wchars(txt2)
          call wchars(txt3)
          call wchars(txt4)
          call wchars(txt5)
          call wchars(txt6)
          call wchars(txt7)
          call wchars(txt8)
          call wchars(blancs //'= 6 affichage dans le pad'
     +                   //' et pas de dialogue')
          ich(1)=std
          call rintg(txt9,ich(1),borrow,no_pad)
          if(ich(1).eq.pad_data)then
            dd=50.
            call rreal(txt10,dd,0.,100.)
            ich(3)=dd
            dd=50.
            call rreal(txt11,dd,0.,100.)
            ich(4)=dd
            dd=80.
            call rreal(txt12,dd,0.,100.)
            ich(5)=dd-ich(3)
            dd=80.
            call rreal(txt13,dd,0.,100.)
            ich(6)=dd-ich(4)
          endif
          call wchars(txt14)
          call wchars(txt15)
          call wchars(txt16)
          call wchars(txt17)
          call wchars(txt18)
          call wchars(txt19)
          call wchars(txt20)
          call wchars(txt21)
          ich(2)=0
          call rintg(txt22,ich(2),0,6)
          return
        elseif(icodop.eq.-3)then ! parametres par defauts ( sans dialogu
          ich(1)=std   ! affichage standard : plein ecran + zone en bas 
          ich(2)=0     ! couleur fond
          ich(3)=0
          ich(4)=100
          ich(5)=0
          ich(6)=100
          return
        endif
      endif
      print*,txt23,icodop
      return
1     continue
c     ich(1)= type de l'initialisation
c           -1= graphisme dans plein ecran mode BORROW
c            0= graphisme dans plein ecran + alpha_nu 4 lignes en bas
c            1= graphisme dans fenetre courante + alpha_nu 4 lignes en
c       bas de la fenetre
c            2= graphisme dans fenetre courante + alpha_nu dans fenetre
c       automatique.
c            3= graphisme dans fenetre courante + alpha_nu dans fenetre
c       cliquee.
c            4= graphisme dans plein ecran      + alpha_nu deriere
c       l'ecran
c            5= graphisme dans fenetre courante + alpha_nu dans fenetre
c       definie
c            6= graphisme dans fenetre courante + alpha_nu inexistant
c                          dans ich(2),ich(3),ich(4),ich(5).
c                               xmin,ymin,dx,dy en %.
      type_init=min(max(ich(1),borrow),no_pad)
c     inq de taille de l'ecran et du nombre de plans
      pad_g=int2(1) ! pour le borrow 
      if(type_init.eq.borrow)then
         mode=gpr_$borrow
      else
         mode=gpr_$direct
      endif
      call gpr_$inq_disp_characteristics(mode,pad_g,
     +          int2(64),inquire,disp_len_r,ist)
      call print_error('gpr_$inq_disp_characteristics',ist)
C----      print*,'x_window_origin ',inquire(3)
C----      print*,'y_window_origin ',inquire(4)
C----      print*,'x_window_size   ',inquire(5)
C----      print*,'y_window_size   ',inquire(6)
C----      print*,'x_visible_size  ',inquire(7)
C----      print*,'y_visible_size  ',inquire(8)
C----      print*,'x_extension_size',inquire(9)
C----      print*,'y_extension_size',inquire(10)
C----      print*,'x_total_size    ',inquire(11)
C----      print*,'y_total_size    ',inquire(12)
C----      print*,'x_pixels_per_cm ',inquire(13)
C----      print*,'y_pixels_per_cm ',inquire(14)
C----      print*,'nb plans        ',inquire(15)
C----      print*,'nb buffers      ',inquire(16)
C----      print*,'rgb color       ',inquire(31)
 
      size_ecran(1)=inquire(7)
      size_ecran(2)=inquire(8)
      size(1)=size_ecran(1)
      size(2)=size_ecran(2)
      coef = inquire(13)
      hplane=inquire(15)
      greyscale = inquire(24).eq.1
      itype=0
      epais=1
      thick=0.1
      jeux=0
      taille=11
      sens=0.
      deltax = 0.
      deltay = 0.
      s=0.
      t=.5
      stereo=.false.
      x=0.
      y=0.
      face=.false.
      d_g=1   !on prend la gauche
      indxdg(1)=1
      indxdg(2)=1
c     taille de la table de couleurs 2**(nombre de plans)
      siztaco = 2**(hplane)
 
      do i=0,255
        itabco(i)=0
      enddo
      if(mode.eq.gpr_$direct)then
c       restauration des couleurs system
        call exec('/com/lcm ')
c       demande de la taille du pad initial
        call pad_$pop_push_window(1,int2(1),.true.,ist)
        call pad_$set_scale(ios_$stdout,int2(1),int2(1),ist)
        call pad_$inq_full_window(ios_$stdout,int2(1),pad_init,ist)
        call pad_$inq_view(ios_$stdout,int2(1),line,eof_linenum
     $                     ,x_offset,y_offset,ist)
c       on prend la taille du pad courant dans window
        call pad_$inq_full_window(ios_$stdout,int2(1),window,ist)
c       window  = ecran graphique
c       window1 = ecran alpha_nu
        if(type_init.eq.std)then
c          0= graphisme dans plein ecran + alpha_nu 4 lignes en bas
          size(1)=size_ecran(1)
          size(2)=size_ecran(2)
          window(1)=0              ! top    
          window(2)=0              ! left   
          window(3)=size(1)        ! width  
          window(4)=size(2)*offset ! height 
c         fenetre alpha_nu dans l'autre partie de tout l'ecran
          window1(1)=window(4)+10  ! top   
          window1(2)=0            ! left  
          window1(3)=window(3)    ! width 
          window1(4)=int2(float(size(2))*(1.-offset))  ! height 
        elseif(type_init.eq.pad_bas)then
c         1= graphisme dans fenetre courante + alpha_nu 4 lignes en bas
c       de la fenetre
          if(window(4)*(1.-offset)-7.gt.minimum)then
             size(1)=window(3)
             size(2)=window(4)
             window(4)=size(2)*offset ! height 
c            fenetre alpha_nu dans l'autre partie du pad
             window1(1)=window(1)+window(4)+10  ! top   
             window1(2)=window(2)              ! left  
             window1(3)=window(3)              ! width 
             window1(4)=int2(float(size(2))*(1.-offset))  ! height 
          elseif(window(4)/2..lt.minimum)then
            print*,txt25
            window(1)=0
            window(2)=0
            window(3)= size_ecran(1)
            window(4)= size_ecran(2)*offset        ! height 
c           fenetre alpha_nu dans l'autre partie du pad
            window1(1)=window(1)+window(4)+10  ! top   
            window1(2)=window(2)              ! left  
            window1(3)=window(3)              ! width 
            window1(4)=int2(float(size_ecran(2))*(1.-offset)) ! height 
          else
c           fenetre alpha_nu standart trop petite (<minimum)
            print*,txt26
            window(4)=window(4)*0.5           ! height 
c           fenetre alpha_nu dans l 'autre partie du pad
            window1(1)=window(1)+window(4)+10  ! top   
            window1(2)=window(2)              ! left  
            window1(3)=window(3)              ! width 
            window1(4)=window(4) ! height 
          endif
        elseif(type_init.eq.pad_auto)then
c         2= graphisme dans fenetre courante + alpha_nu dans fenetre
c       automatique.
c         fenetre alpha_nu dans fenetre automatique.
          window1(1)=window(1)+window(4)+10  ! top   
          window1(2)=window(2)               ! left  
          window1(3)=window(3)               ! width 
          window1(4)=int2(float(size_ecran(2))*(1.-offset)) ! height 
        elseif(type_init.eq.pad_clic)then
c         3= graphisme dans fenetre courante + alpha_nu dans fenetre
c       cliquee.
1020      continue
          call rchars(txt27,c_pad,1)
          call pad_$inq_full_window(ios_$stdout,int2(1),window1,ist)
        elseif(type_init.eq.full)then
c         4= graphisme dans plein ecran      + alpha_nu deriere l'ecran
          window1(1)=window(1)
          window1(2)=window(2)
          window1(3)=window(3)
          window1(4)=window(4)
          window(1)=0              ! top    
          window(2)=0              ! left   
          window(3)=size_ecran(1)  ! width  
          window(4)=size_ecran(2)  ! height 
        elseif(type_init.eq.pad_data)then
c         5= graphisme dans fenetre courante + alpha_nu dans fenetre
c       definie
c                   dans ich(3),ich(4),ich(5),ich(6).
c                      xmin,ymin,dx,dy en %
          window1(1)=window(1)-int2(size_ecran(2)*(ich(4)+ich(6))/100.) 
          window1(2)=size_ecran(1)*ich(3)/100.                          
          window1(3)=size_ecran(1)*ich(5)/100.                          
          window1(4)=size_ecran(2)*ich(6)/100.                          
          window1(1)=max(0,window1(1))
        elseif(type_init.eq.no_pad)then
c         6= graphisme dans fenetre courante + alpha_nu inexistant
          dtime=dinfo('HORLOGE')
          dtime=mod(dtime,2.d0**30)+1.d0
          itime=dtime
          x=random(-itime)
          window1(1)=0      ! top    
          window1(2)=random(0)*size_ecran(2)    ! left   
          window1(3)=30     ! width  
          window1(4)=30     ! height 
        endif
        if(hplane.gt.4) then  ! 8 plans
          ideb2=16
          delta2=240
          nbcolo=delta2+1
        elseif(hplane.eq.1)then  !1 plan noir et blanc
          ideb2=0
          delta2=2
          nbcolo=delta2
        else     ! 4 plans 
          ideb2=0
          delta2=8
          nbcolo=delta2
        endif
 
c       taille graphique pour marrocco
        size(1)=window(3)
        size(2)=window(4)
 
c       fabrique le pad alpha_nu
        call pad_$set_full_window(ios_$stdout,int2(1),window1,ist)
 
c       fabrique le pad graphique
        call pad_$create_window('Fenetre_Fortran_3D',int2(0)  !laissez l
     &               ,pad_$transcript,int2(1),window,pad_g,ist)
        call print_error('perif5:pad_$create',ist)
        call pad_$set_auto_close(pad_g,int2(1),.true.,ist)
        call print_error('pad_$set_auto_close',ist)
        call gpr_$inq_disp_characteristics(mode,pad_g,
     +          int2(64),inquire,disp_len_r,ist)
        size(1)=inquire(5)
        size(2)=inquire(6)
        hplane = inquire(15)
        print*,txt24//' direct(',inquire(1),'):'
     + ,size(1),' x',size(2),' x',hplane,'  : nbcolo=',nbcolo
     +,' couleurs primaires ',inquire(24)
        call gpr_$init(mode,pad_g,inquire(7),int2(hplane-1)
     +                 ,disp_desc,ist)
 
        call print_error('gpr_$init',ist)
c        inquire total        de la becanne (ecran graphique)
        call gpr_$inq_disp_characteristics(mode,pad_g,
     +          int2(64),inquire,disp_len_r,ist)
        call print_error('gpr_$inq_disp_characteristics',ist)
        size(1)=inquire(5)
        size(2)=inquire(6)
c        print*,'size=           ',size
c        print*,'window=',window
c        print*,'window1=',window1
c
        call gpr_$set_obscured_opt(gpr_$pop_if_obs,ist)
        call print_error('gpr_$set_obscured_opt',ist)
 
        call gpr_$set_auto_refresh(.true.,ist)
        call print_error('gpr_$set_auto_refresh',ist)
        call gpr_$set_clipping_active(.true.,ist)
        call print_error('gpr_$set_clipping_active',ist)
      else
c       borrow
        if(hplane.gt.4) then  ! 8 plans
          ideb2=0
          delta2=256
          nbcolo=delta2
        elseif(hplane.eq.1)then  !1 plan noir et blanc
          ideb2=0
          delta2=2
          nbcolo=delta2
        else     ! 4 plans 
          ideb2=0
          delta2=16
          nbcolo=delta2
        endif
c       fenetre graphique dans tout l'ecran (size)
        window(1)=0
        window(2)=0
        window(3)=size(1)
        window(4)=size(2)
c       pas de fenetre alpha_nu (sur tty)
        print*,txt24//' borrow(',inquire(1),'):'
     + ,size(1),' x',size(2),' y',hplane,'  : nbcolo=',nbcolo
     +,' couleurs primaires ',inquire(24)
        call gpr_$init (mode,pad_g,size,
     &                  int2(hplane-1),disp_desc,ist)
        if(ist.ne.0)then
           call gpr_$set_plane_mask(int2(255),ist)
           call gpr_$set_clipping_active(.true.,ist)
           call gpr_$clear(-2,ist)
           return
        endif
        call gpr_$inq_bitmap(disp_desc,ist)
        call gpr_$clear(-2,ist)
        call gpr_$set_imaging_format(gpr_$interactive,ist)
        call gpr_$set_plane_mask(int2(255),ist)
        call gpr_$set_clipping_active(.true.,ist)
        call gpr_$set_text_background_value(-2,ist)
      endif
 
      iymax=size(2)
      call gpr_$inq_color_map(0,int2(siztaco),itabco,ist)
      call print_error('gpr_$inq_color_map',ist)
c     sauve la  table system
      do i=0,255
        sauvtabco(i)=itabco(i)
      enddo
      if(nbcolo.eq.2)then
        couleur=.false.
cx        call zcolor(r,v,b,nbcolo)
        do i=0,1
          if(itabco(i).eq.0)then
            r(i)=0.
            v(i)=0.
            b(i)=0.
          else
            r(i)=1.
            v(i)=1.
            b(i)=1.
          endif
        enddo
c       couleur par defaut d'ecriture
        color=1
        icoul=1
      else
        couleur=.true.
c       init table des couleur
        if(greyscale) then
          call zgrey(r,v,b,nbcolo)
          if(ideb2.eq.0) then
C           -- mode borrow  ---
C           il faut voir le curseur qui est de couleur 1
            call zgrey(r,v,b,nbcolo)
            r(1) = .7
            v(1) = .7
            b(1) = .7
          endif
        else
          call zcolor(r,v,b,nbcolo)
c         couleur du fond  coulf(ich(2))
          ich(2)=min(max(ich(2),0),6)
          r(0)=coulf(1,ich(2))
          v(0)=coulf(2,ich(2))
          b(0)=coulf(3,ich(2))
c         la couleur 1 est la couleur du curseur
          call zivrvb(r(0),v(0),b(0),r(1),v(1),b(1))
        endif
c       couleur par defaut d'ecriture coult(ich(2))
        color=zfndtc(coult(1,ich(2)),coult(2,ich(2)),coult(3,ich(2))
     +        ,r,v,b,nbcolo)
        icoul=color
        if(color.ne.0.and.ideb2.ne.0)then
          icoul=color+ideb2-1
        endif
      endif
      i3old = -1
c     met a jour la table de couleur hardware
      do i=0,nbcolo-1
        k=i
        if(i.ne.0.and.ideb2.ne.0)then
          k=i+ideb2-1
        endif
        itabco(k)=           int(b(i)*255.)
     &             + (2**8) *int(v(i)*255.)
     &             + (2**16)*int(r(i)*255.)
      enddo
c     ecriture table de couleur
      lgq=gpr_$acquire_display(ist)
      call gpr_$set_color_map(0,int2(1),itabco,ist)
      call gpr_$set_color_map(ideb2,int2(delta2),itabco(ideb2),ist)
      call gpr_$release_display(ist)
c     sauve la table
      do i=0,255
        tabcos(i)=itabco(i)
        rs(i)=r(i)
        vs(i)=v(i)
        bs(i)=b(i)
      enddo
c      print*,'perif5:  nombre de couleurs=',nbcolo
c     +      ,' ideb2=',ideb2,' delta2=',delta2
c      print*,'icoul init=',icoul,' color=',color
      call gpr_$set_draw_value(icoul,ist)
      call print_error('gpr_$set_draw_value',ist)
      call gpr_$set_text_value(icoul,ist)
      call print_error('gpr_$set_text_value',ist)
      call gpr_$set_fill_value(icoul,ist)
      call print_error('gpr_$set_fill_value',ist)
c ----  clear
      lgq=gpr_$acquire_display(ist)
      call gpr_$clear(0,ist)
      call gpr_$release_display(ist)
 
c----   init des polices de caracteres
      call fonts(-1,jeux,taille,epais)
c     materialisation du pad
      lgq=gpr_$acquire_display(ist)
      call gpr_$set_text_background_value(-1,ist)
      call gpr_$set_linestyle(gpr_$solid,int2(0),ist)
      call gpr_$move(int2(0),int2(0),ist)
      call gpr_$line(int2(size(1)-1)  ,int2(0)        ,ist)
      call gpr_$line(int2(size(1)-1)-1,int2(size(2)-1),ist)
      call gpr_$line(int2(0)          ,int2(size(2)-1),ist)
      call gpr_$line(int2(0)          ,int2(0)        ,ist)
      call gpr_$release_display(ist)
 
c     init des noms
      do ptnom=1,maxnoms
        existnoms(ptnom)=.false.
      enddo
      noms(0)=0
      return
c
2     continue
c     caracteristiques graphiques
c     i1=intensitee
c     i2= si stereo ( droite=4  / gauche=2 )
c     i3=couleur
      if(stereo.and.i2.gt.0)then
        if(i2.eq.droite)then
          d_g=1
          call gpr_$set_draw_value(240,ist)
          call print_error('gpr_$set_draw_value',ist)
          call gpr_$set_text_value(240,ist)
          call print_error('gpr_$set_text_value',ist)
          call gpr_$set_fill_value(240,ist)
          call print_error('gpr_$set_fill_value',ist)
          call gpr_$set_plane_mask(int2(240),ist)
          call print_error('gpr_$set_plane_mask',ist)
        elseif(i2.eq.gauche)then
          d_g=2
          call gpr_$set_draw_value(15,ist)
          call print_error('gpr_$set_draw_value',ist)
          call gpr_$set_text_value(15,ist)
          call print_error('gpr_$set_text_value',ist)
          call gpr_$set_fill_value(15,ist)
          call print_error('gpr_$set_fill_value',ist)
          call gpr_$set_plane_mask(int2(15),ist)
          call print_error('gpr_$set_plane_mask',ist)
        endif
      endif
      if(i3.ge.0)then
        color=i3
      endif
2000  continue
      color=min(max(color,0),nbcolo-1)
c     color index   r,v,b
c     icoul index  itabco
      if(color.ne.i3old)then
        i3old = color
        if(couleur)then
            ii=color
            if(color.ne.0.and.ideb2.ne.0)then
              ii=color+ideb2-1
            endif
        else
          if(color.eq.0)then
c           fond
            ii=0
          else
            ii=1
          endif
        endif
        if(ii.ne.icoul)then
          icoul=ii
          call gpr_$set_draw_value(icoul,ist)
          call print_error('gpr_$set_draw_value',ist)
          call gpr_$set_text_value(icoul,ist)
          call print_error('gpr_$set_text_value',ist)
          call gpr_$set_fill_value(icoul,ist)
          call print_error('gpr_$set_fill_value',ist)
        endif
      endif
      if(stereo)then
         vv1=rs(icoul)
         vv2=vs(icoul)
         vv3=bs(icoul)
         intens=min(max(nint((0.3*vv1+0.59*vv2+0.11*vv3)*15.),0),15)
         if(d_g.eq.1)then
            call gpr_$set_plane_mask(int2(240),ist)
            call print_error('gpr_$set_plane_mask',ist)
            call gpr_$set_draw_value(240,ist)
            call print_error('gpr_$set_draw_value',ist)
            call gpr_$set_text_value(240,ist)
            call print_error('gpr_$set_text_value',ist)
            call gpr_$set_fill_value(intens*16,ist)
            call print_error('gpr_$set_fill_value',ist)
         else
            call gpr_$set_plane_mask(int2(15),ist)
            call print_error('gpr_$set_plane_mask',ist)
            call gpr_$set_draw_value(15,ist)
            call print_error('gpr_$set_draw_value',ist)
            call gpr_$set_text_value(15,ist)
            call print_error('gpr_$set_text_value',ist)
            call gpr_$set_fill_value(intens,ist)
            call print_error('gpr_$set_fill_value',ist)
         endif
      endif
      return
c
3     continue
c     type trace des lignes
c     i1=type trace  (si <0 on ne trace pas la ligne ou le texte)
c     v1(1) = epaisseur du trait en millimetres  (si <0 on ne le prend pa
      if(i1.lt.0)then
        itype=i1
      elseif(mod(i1,5).ne.itype)then
        itype=mod(i1,5)
        if(itype.eq.0)then
c         en continue
          call gpr_$set_linestyle(gpr_$solid,int2(itype),ist)
          call print_error('perif5:gpr_$set_linestyle',ist)
        elseif(itype.gt.0)then
          call gpr_$set_linestyle(gpr_$dotted,int2(itype),ist)
          call print_error('perif5:gpr_$set_linestyle',ist)
        endif
      endif
      if(v1(1).ne.thick.and.v1(1).ge.0.)then
        thick=v1(1)
        if(thick.ge.0.)then
          epais=max(thick*coef/10.+0.5,1.)  !epaisseure en u.e.
          call gpr_$set_draw_width(int2(epais),ist)
          call print_error('perif5:gpr_$set_draw_width',ist)
          call fonts(0,jeux,taille,epais)
        endif
      endif
      return
c
4     continue
c     ligne
c     v1,v2  extremites de la ligne (real)
      if(itype.lt.0)return
      if(.not.face)then
c       on met les sommets en tableau
        xx=v1(1)*coef
        yy=v1(2)*coef
        xx1=v2(1)*coef
        yy1=v2(2)*coef
        lgq=gpr_$acquire_display(ist)
          ix(1,d_g)=int2(max(-32766.,min(32766.,xx)))
          iy(1,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy)))
          ix(2,d_g)=int2(max(-32766.,min(32766.,xx1)))
          iy(2,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy1)))
          call gpr_$multiline(ix(1,d_g),iy(1,d_g),int2(2),ist)
        call gpr_$release_display(ist)
      else
c       mode facette
        indx=indxdg(d_g)
        if(indx.eq.1)then
          xx=min(max(v1(1),-1000.),1000.)*coef
          yy=min(max(v1(2),-1000.),1000.)*coef
          ix(indx,d_g)=xx
          iy(indx,d_g)=size(2)-yy
          indxdg(d_g)=min(indxdg(d_g)+1,100)
          indx=indxdg(d_g)
          xx=min(max(v2(1),-1000.),1000.)*coef
          yy=min(max(v2(2),-1000.),1000.)*coef
          ix(indx,d_g)=xx
          iy(indx,d_g)=size(2)-yy
          indxdg(d_g)=min(indxdg(d_g)+1,100)
        else
          xx=min(max(v2(1),-1000.),1000.)*coef
          yy=min(max(v2(2),-1000.),1000.)*coef
          ix(indx,d_g)=xx
          iy(indx,d_g)=size(2)-yy
          indxdg(d_g)=min(indxdg(d_g)+1,100)
        endif
      endif
      return
c
5     continue
c     texte
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      xx=min(max(v1(1),-1000.),1000.)*coef
      yy=min(max(v1(2),-1000.),1000.)*coef
      if (i1.le.0) return
c      print *,'size txt perif5 =',i1,len(string),string(1:i1)
      if(.not.symbole_c(string,i1,xx,yy,taille,epais))
     + then
cw        if(sens.eq.0.)then
          call  gpr_$inq_text_extent (string(1:i1),int2(i1),txsize,ist)
          ix(1,d_g)=xx-txsize(1)*deltax
          iy(1,d_g)=size(2)-yy+txsize(2)*deltay
          lgq=gpr_$acquire_display(ist)
          call gpr_$move(ix(1,d_g),iy(1,d_g),ist)
          call gpr_$text(string,int2(i1),ist)
          call gpr_$release_display(ist)
cw        else
cw          call ztxt(string,i1,v1(1),v1(2),sens/(pi/2.),deltax,deltay
cw     +         ,taille_cm,uncar_apollo)
cw          call zsftxt(string,i1,v1(1),v1(2),sens/(pi/2.),deltax,deltay
cw     +         ,taille_cm)
cw        endif
      endif
      return
 
6     continue
c     debut as
c     in: i1=nom
      print*,'DEBAS(',i1,')'
      return
 
7     continue
c     fin as
      print*,'FINAS'
      return
 
8     continue
c     caracteristique de trace du texte
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux si i1=0 on cherche la police qui a la taille la plus
c           proche de celle demandee
c             si i1 #0 on prend la police i1
      if(  taille_cm.ne.v1(1)
     + .or.jeux.ne.i1
     + .or.sens.ne.v2(1)*pi/2. )then
        if(v1(1).gt.0.)then
          taille_cm=v1(1)
          taille=v1(1)*coef  !taille en u.e.
c          print*,'   perif5:taille en c.m.',v1(1),' taille en
c         u.e.',taille
        endif
        jeux=i1
        sens=v2(1)*pi/2.  !sens=angle de trace
ccccc ------------------------------------------------------------------
ccccc     a cause de la v10.1 on suprime la possibilite des textes non
c       horizontaux
ccccc ------------------------------------------------------------------
        call fonts(0,jeux,taille,epais)
        if(sens.gt.7.*pi/4..or.sens.lt.pi/4.)then
          call gpr_$set_text_path(gpr_$right,ist)
          sens=0.
        elseif(sens.lt.3.*pi/4.)then
          call gpr_$set_text_path(gpr_$up,ist)
          sens=pi/2.
        elseif(sens.lt.5.*pi/4.)then
          call gpr_$set_text_path(gpr_$left,ist)
          sens=pi
        else
          call gpr_$set_text_path(gpr_$down,ist)
          sens=3.*pi/2
        endif
      endif
      return
c
9     continue
c     debut de facette
      face=.true.
      indxdg(1)=1
      indxdg(2)=1
      return
c
10    continue
c     fin de facette
      face=.false.
      if(stereo)then
        indxdg(1)=indxdg(1)-1
        indxdg(2)=indxdg(2)-1
        imaxi=2
      else
        indxdg(d_g)=indxdg(d_g)-1
        imaxi=1
      endif
      do idg=1,imaxi
        if(stereo)then
          if(idg.eq.1)then
            call gpr_$set_plane_mask(int2(240),ist)
            call print_error('gpr_$set_plane_mask',ist)
            call gpr_$set_fill_value(intens*16,ist)
            call print_error('gpr_$set_fill_value',ist)
          else
            call gpr_$set_plane_mask(int2(15),ist)
            call print_error('gpr_$set_plane_mask',ist)
            call gpr_$set_fill_value(intens,ist)
            call print_error('gpr_$set_fill_value',ist)
          endif
        endif
        indx=indxdg(idg)
        if(indx.ge.3)then
          lgq=gpr_$acquire_display(ist)
          call gpr_$start_pgon(ix(1,idg),iy(1,idg),ist)
          call gpr_$pgon_polyline(ix(2,idg),iy(2,idg),int2(indx-1),ist)
          call gpr_$close_fill_pgon(ist)
          call gpr_$release_display(ist)
        endif
      enddo
      indxdg(1)=1
      indxdg(2)=1
      return
c
11    continue
c     clean de l'ecran
      call gpr_$set_clipping_active(.false.,ist)
      lgq=gpr_$acquire_display(ist)
      call gpr_$set_plane_mask(int2(255),ist)
      call gpr_$clear(0,ist)
      call gpr_$release_display(ist)
      call gpr_$set_clipping_active(.true.,ist)
      return
 
12    continue
c     display du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
c      print*,'DISPLAY(',ich(1),')'
c      i=findnm(noms,existnoms,maxnoms,ich(1))
c      if(i.gt.0)then
cc        print*,'       on affiche le segment',noms(i)
c      elseif(i.lt.0)then
cc        print*,'       demande d''affichage d''un segment inexistant:'
cc     $        ,noms(abs(i))
c        existnoms(abs(i))=.false.
c      endif
      return
 
13    continue
c     open du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
c      print*,'OPENG(',ich(1),')'
c      ptnom=findnm(noms,existnoms,maxnoms,ich(1))
c      if(ptnom.gt.0)then
cc        print*,'       on re-ouvre le segment',noms(ptnom)
c      elseif(ptnom.lt.0)then
cc        print*,'       on ouvre le segment',noms(abs(ptnom))
c      endif
      return
 
14    continue
c     close
c      print*,'CLOSEG du segment',noms(abs(ptnom))
      return
 
15    continue
c     kill du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
c      print*,'KILL(',ich(1),')'
c      ptnom=findnm(noms,existnoms,maxnoms,ich(1))
c      if(ptnom.gt.0)then
cc        print*,'       on detruit le segment',noms(ptnom)
c        existnoms(ptnom)=.false.
c      elseif(ptnom.lt.0)then
cc        print*,'       demande de destruction d''un segment
c       inexistant:'
cc     $        ,noms(abs(ptnom))
c        existnoms(abs(ptnom))=.false.
c      endif
      return
 
16    continue
c     remove du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
c      print*,'REMOVG(',ich(1),')'
c      ptnom=findnm(noms,existnoms,maxnoms,ich(1))
c      if(ptnom.gt.0)then
cc        print*,'       on efface le segment',noms(ptnom)
c      elseif(ptnom.lt.0)then
cc        print*,'       demande l''effacement d''un segment
c       inexistant:'
cc     $        ,noms(abs(ptnom))
c        existnoms(abs(ptnom))=.false.
c      endif
      return
 
17    continue
c     renvoie les valeurs du onto dans v1
c     onto= taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      call gpr_$inq_disp_characteristics(mode,pad_g,
     +          int2(64),inquire,disp_len_r,ist)
      size(1)=inquire(5)
      size(2)=inquire(6)
      v1(1)=0.
      v1(2)=float(size(1))/coef
      v1(3)=0.
      v1(4)=float(size(2))/coef
      size_scrn(1)=inquire(5)/coef
      size_scrn(2)=inquire(6)/coef
c      print*,'ecran6 (xmin,xmax,ymin,ymax)',v1(1),v1(2),v1(3),v1(4)
      return
c
18    continue
c     teste si le segment existe
c     ich=nom du segment ich(1),ich(2),ich(3)
c     renvoie dans i2 :
c            0 si nom existe
c            #0 si nom n'existe pas
c        print*,'INQEXS(',ich(1),',',i2,')'
c        ptnom=findnm(noms,existnoms,maxnoms,ich(1))
c        if(ptnom.gt.0)then
c          i2=0
cc          print*,'Le segment',noms(ptnom),' existe'
c        else
c          i2=1
cc          print*,'Le segment',noms(abs(ptnom)),' n''existe pas'
c        endif
      return
c
19    continue
c     renvoie le nom du segment suivant
c     en entree:
c       i1=1 initialisation de la recherche des noms
c       i1=0 nom suivant
c     en sortie:
c       i2=0 si la cle suivante existe
c       i2=1 s'il n|y a plus de cle
c       ich(1)..(3) =nom de la cle
c        print*,'INQNXS(',ich(1),',',i1,')'
c        if(i1.eq.1)then
cc          print*,'Initialisation de la recherche'
c          ptnom=0
c        else
cc         nom suivant
c1901      continue
c          ptnom=ptnom+1
c          if(ptnom.le.maxnoms)then
c            if(existnoms(ptnom))then
c              i2=0
c              ich(1)=noms(ptnom)
c            else
c              goto 1901
c            endif
c          else
c            i2=1
c          endif
c        endif
        return
 
20    continue
c       print*,'perif5:UPDATE des modifications'
      return
c
21    continue
c     fin
c     restaure l'ancienne table
      do i=0,255
        itabco(i)=sauvtabco(i)
      enddo
c     re-ecriture table de couleur
      lgq=gpr_$acquire_display(ist)
      call gpr_$set_color_map(0,int2(1),itabco,ist)
      call gpr_$set_color_map(ideb2,int2(delta2),itabco(ideb2),ist)
      call gpr_$release_display(ist)
 
      call gpr_$terminate(.false.,ist)
      call print_error('gpr_$terminate',ist)
      if(mode.eq.gpr_$direct)then
        call stream_$close(pad_g,ist)
        call print_error('stream_$closed',ist)
        call pad_$set_full_window(ios_$stdout,int2(1),pad_init,ist)
        call print_error('perif5:pad_$set_full_window',ist)
        call pad_$set_view(ios_$stdout,int2(1),line,x_offset,y_offset
     $              ,ist)
        call print_error('perif5:pad_$set_view',ist)
        call pad_$set_scale(ios_$stdout,int2(0),int2(0),ist)
        call print_error('perif5:pad_$set_scale',ist)
      endif
      return
c
22    continue
c     stereo  input:i1=1 (oui) i1=0 (non)
c             output: i2=0 ok on fait la stereo
c                     i2-=0 on ne peut pas faire
      i2=0
      if(siztaco.ge.16.and.mode.eq.gpr_$borrow)then
         if(i1.eq.1)then
c          print*,'perif5: passe en  stereo'
          if(.not.stereo)then
            stereo=.true.
c           sauve l'ancienne table
            do i=0,255
              tabcos(i)=itabco(i)
              rs(i)=r(i)
              vs(i)=v(i)
              bs(i)=b(i)
            enddo
c           table de couleur stereo
            i=0
            do  ir=0,15
              do  iv=0,15
                vi=(iv/15.)*155.
                ri=(ir/15.)*255.
                itabco(i)=256*nint(vi)+(2**16)*nint(ri)
                r(i)=ri/255.
                v(i)=vi/255.
                b(i)=0.
                i=i+1
              enddo
            enddo
            intenss=intens
            colors=color
            icouls=icoul
            intens=15
            color=1
            icoul=max(ideb2+color,0)
          else  ! on est deja en stereo 
            return
          endif
         else  ! revenir au mode normal 
           if(stereo)then
c             print*,'perif5:sort de stereo: restauration ancienne'
c     $             ,' table couleur'
             stereo=.false.
             call gpr_$set_plane_mask(int2(255),ist)
             call print_error('gpr_$set_plane_mask',ist)
             d_g=1
c            restaure l'ancienne table
             do i=0,255
               itabco(i)=tabcos(i)
               r(i)=rs(i)
               v(i)=vs(i)
               b(i)=bs(i)
             enddo
             color=colors
             intenss=intens
             icoul=icouls
           else ! on est deja en mode normal 
             return
           endif
         endif
 
c       ecriture table de couleur
        lgq=gpr_$acquire_display(ist)
        call gpr_$set_color_map(0,int2(1),itabco,ist)
        call gpr_$set_color_map(ideb2,int2(delta2),itabco(ideb2),ist)
        call gpr_$release_display(ist)
 
        call gpr_$set_draw_value(icoul,ist)
        call print_error('gpr_$set_draw_value',ist)
        call gpr_$set_text_value(icoul,ist)
        call print_error('gpr_$set_text_value',ist)
        call gpr_$set_fill_value(icoul,ist)
        call print_error('gpr_$set_fill_value',ist)
      else
c        print*,'perif5: on ne peut pas faire de stereo:'
c        print*,'      car: mode direct ou pas assez de plans'
        i2=-1
      endif
      return
 
23    continue
c      inqcol: renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
        v1(1)=r(color)
        v2(1)=v(color)
        v3(1)=b(color)
       return
 
24    continue
c     setcol: force v1(1),v2(1),v3(1) [0...1] comme couleur courante
      rr=v1(1)
      vv=v2(1)
      bb=v3(1)
      if(.not.couleur)then
        if(rr.eq.r(0).and.vv.eq.v(0).and.bb.eq.b(0))then
          color=0
        else
          color=1
        endif
      else
        if(stereo)then
          rr=0.3*rr+0.59*vv+0.11*bb
          vv=rr
          bb=0.
          color=zfndtc(rr,vv,bb,r,v,b,nbcolo)
        else
          color=zfndtc(rr,vv,bb,r,v,b,nbcolo)
        endif
      endif
      goto 2000
 
25    continue
c     inbcol: renvoie dans i1 le nombre de couleurs possibles
      i1=nbcolo
      return
 
26    continue
c     settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table de
c       couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
 
      if(stereo)then
        i3=1
        return
      endif
      i3=0
      ideb=max(0,min(i1,i2))
      ifin=min(nbcolo-1,max(i1,i2))
      j=1
      do  i=ideb,ifin
        r(i)=min(max(v1(j),0.),1.)
        v(i)=min(max(v2(j),0.),1.)
        b(i)=min(max(v3(j),0.),1.)
        k=i
        if(i.ne.0.and.ideb2.ne.0)then
          k=i+ideb2-1
        endif
        itabco(k)=            int(b(i)*255.)
     &              + (2**8) *int(v(i)*255.)
     &              + (2**16)*int(r(i)*255.)
        j=j+1
      enddo
      lgq=gpr_$acquire_display(ist)
        call gpr_$set_color_map(0,int2(1),itabco,ist)
        call gpr_$set_color_map(ideb2,int2(delta2),itabco(ideb2),ist)
      call gpr_$release_display(ist)
      return
 
27    continue
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
c             la table de couleur courante entre les indices i1 et i2
c       inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
      ideb=max(0,min(i1,i2))
      ifin=min(nbcolo-1,max(i1,i2))
      j=1
      do i=ideb,ifin
        v1(j)=r(i)
        v2(j)=v(i)
        v3(j)=b(i)
        j=j+1
      enddo
      return
 
28    continue
c--------  clip hard ------------
c     v1(1:4) = xmin,xmax,ymin,ymax
      if(i1.eq.1) then
c       clipping
        if(v1(2).gt.v1(1).and.v1(4).gt.v1(3)) then
          fenetre_clip(1) = max(int2(v1(1)*coef)-2  ,0)
          fenetre_clip(2) = max(size(2)-(v1(4)*coef),0)
          fenetre_clip(3) = min( int2(v1(2)*coef)
     &                          - fenetre_clip(1) , size(1) )
          fenetre_clip(4) = min( size(2)-int2(v1(3)*coef)
     &                          - fenetre_clip(2)+2 , size(2) )
          call gpr_$set_clipping_active(.true.,ist)
          call gpr_$set_clip_window(fenetre_clip,ist)
C          print *,'perif5:fenetre de clipping hard :'
C     &           ,(fenetre_clip(i),i=1,4),ist
        else
          print *,'perif5:fenetre de clipping hard invalide '
     &           ,(v1(i),i=1,4)
        endif
      else
c       pas de clipping
c        print *,' perif5: pas de clipping '
        fenetre_clip(1) = 0
        fenetre_clip(2) = 0
        fenetre_clip(3) = size(1)
        fenetre_clip(4) = size(2)
        call gpr_$set_clip_window(fenetre_clip,ist)
        call gpr_$set_clipping_active(.true.,ist)
      endif
      return
 
29    continue
c     inqfac: i1=0 si effacement selectif
      i1=0
      return
 
30    continue
c     inqcur: i1=0 si existe des entrees
      i1=0
      return
 
 
31    continue
c     inqmqt: i1=0 si qualitee max du text est hard_ware
c                        (le text soft est plus mauvais que le hard )
c             i1=1 si qualitee max du text est soft_ware
      i1=1
      return
 
32    continue
c     ctrtxt centrage des txtc v1(1) => deltax,  v(2)=deltay
      deltax = v1(1)
      deltay = v1(2)
      return
 
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les
c       instructions:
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
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 , i2 = choix couleur/nb)
      call hrdcp5(i1,i2)
      return

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return
      end
