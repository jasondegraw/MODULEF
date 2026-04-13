c     spectrum   (soft apollo)
      subroutine perif8(icodop,v1,v2,v3,i1,i2,i3,ich,string)
      save
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/gpr.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/pad.ins.ftn'
      include '/sys/ins/gmf.ins.ftn'
      include '/sys/ins/pgm.ins.ftn'
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*)string
c
      real r(0:256),v(0:256),b(0:256),rr,vv,bb
      real h(0:256),s(0:256),l(0:256),hh,ss,ll,ch,cs,cl
 
      integer plot,print,icote,ii1,imaxi,ii2,idg,intens,ic
      real ddd,dd
      parameter (plot=1,print=0)
c
      real pis2,pi
      parameter( pis2=1.570796,pi=3.141592653)
c
c     taille d'un caractere
      integer*2 txsize(2)
      integer ibitdes,jeux
c     pattern des traits tirettes
      integer*2 patern(4,4)
c
 
      integer nbcolo
 
      common /bensapollo_ecran/ size
      integer mxpoint
      parameter (mxpoint = 500)
      integer*2 lensid,ix(mxpoint,2),iy(mxpoint,2)
      integer*2 p1(2),p2(2),p3(3)
      integer indx,indxdg(2),k,ist,i,epais,idif,itype,d_g
      integer*2 taille
      integer*2 bpi,fenetre_clip(4)
      real sens,xx,yy,xx1,yy1,d,d1,deltax,deltay,dx,dy,nx,ny
      real pouce,lenght_x,lenght_y,coef
      parameter (bpi=200,pouce=2.54,lenght_x=11*pouce,lenght_y=8.5*pouce
     &          ,coef=bpi/pouce)
c
      integer color,i3old,imin,j
      logical face,parien,stereo
      integer couleur  !n_b,coloree,grisee
      integer n_b,coloree,grisee
      parameter(n_b=0,coloree=1,grisee=2)
      integer nbplot
      integer icont,disp_desc
      character*80 sid
c
c
      integer status
      integer attribute_desc_bitmap,bitmap_image,bitmap_1
      integer*2 hi_plane_id
      integer ptr_bitmap
      integer*2 size(2),bitmap_width
      integer*2 stream
c
c
      character namfil*24
 
      integer unit
      integer i_coul(0:9),noir,cyan,magenta,jaune
     +           , cyan_magenta , magenta_jaune , jaune_cyan
     +           , cyan_magenta_jaune
 
 
c          droite et gauche pour la stereo qui est en rouge et cyan....
      integer droite,gauche
      parameter(droite=4,gauche=2)
 
c     bases de couleurs normales
      parameter (  noir               = 2**0
     +           , cyan               = 2**1
     +           , magenta            = 2**2
     +           , jaune              = 2**3
     +           , cyan_magenta       = cyan+magenta
     +           , magenta_jaune      = magenta + jaune
     +           , jaune_cyan         = jaune + cyan
     +           , cyan_magenta_jaune = cyan + magenta + jaune )
c
      include 'spectrum_rvb.ins'
c
      data i_coul / 0 , noir , cyan , magenta , jaune
     +           , cyan_magenta , magenta_jaune , jaune_cyan
     +           , cyan_magenta_jaune , 0/
c
c     couleur du fond
      data r(  0)/1.00000/,v(  0)/1.00000/,b(  0)/1.00000/
c
      data icont/0/
c                 2#1010101010101010/
      data (patern(i,1),i=1,4)/4*16#aaaa/
c                 2#1111000011110000/
      data (patern(i,2),i=1,4)/4*16#f0f0/
c                 2#1100011111111000/
      data (patern(i,3),i=1,4)/4*16#c7f8/
c                 2#1100110011111100/
      data (patern(i,4),i=1,4)/4*16#aafa/
c
c
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
      if(icodop.lt.0)then !interrogation du device
        if(    icodop.eq.-1)then ! impression dans i1= numero d'ordre
          call wchari(i1,'VERSATEK (SPECTRUM logiciel INRIA-APOLLO)')
          return
        elseif(icodop.eq.-2)then ! definition des parametre 
c                                [[d'appel avec dialogue
          call wchars('             =0  SPECTRUM (noir/blanc)')
          call wchars('             =1  SPECTRUM (COULEUR)')
          call wchars('             =2  SPECTRUM (grisee)')
          ich(1)=1
          call rintg('Choisissez',ich(1),0,2)
          return
        elseif(icodop.eq.-3)then ! parametres par defauts 
c                                !( sans dialogue) 
          ich(1)=1
          return
        endif
      endif
      print*,'erreur perif8 versatec. codop inconnu',icodop
      return
 
1     continue
c     ich(1)= 0 => noir et blanc v80
c     ich(1)= 1 => couleur
c     ich(1)= 2 => grisee
      couleur=ich(1)
      if(couleur.eq.coloree) then
        print*,'initialisation de perif8 spectrum couleur 4 plans'
        hi_plane_id= 3
        namfil='/tmp/spectrum    '
      elseif(couleur.eq.grisee) then
        print*,'initialisation de perif8 grisee 4 plans'
        hi_plane_id= 0
        namfil='/tmp/spectrum    '
      else
        print*,'initialisation de perif8 versatec noir et blanc'
        hi_plane_id= 0
        namfil='/tmp/versatec    '
        couleur=n_b
      endif
      parien = .false.
      nbplot = 0
c     trace continue
      itype=0
c     epaisseur en nombre de traits
      epais=1
      jeux=0
      deltax = 0.
      deltay = 0.
c     taille en u.e.
      taille=11
c     sens horizontal en degres
      sens=0.
c     pas de filling
      face=.false.
      stereo=.false.
      d_g=1
      indxdg(1)=0
      indxdg(2)=0
c
      size(1)=2040  !multiple de 8
      size(2)=100
      call gpr_$init(gpr_$no_display,int2(0),size,int2(0),bitmap_1
     +              ,status)
      call print_error('gpr_$init',status)
      size(2)=size(2)*15
      i=0
6789  continue
      i=i+1
c     demande d'un nom de libre
      call getunf(unit,namfil(1:13),namfil(14:23))
      call attach_vf(unit,namfil,size,status)
c      ------------------------------------
      if(status.ne.0) then
        print *,'perif8:fatal erreur a l''ouverture du fichier'
        call print_error('perif8',status)
        if(i.lt.64)goto 6789
        print*,'on abandonne apres 64 essais infructueux'
      endif
c      alloue une structure qui contient les attributs initiaux, et
c      renvoie le descripteur de la structure
c
      call gpr_$allocate_attribute_block(attribute_desc_bitmap,status)
      call print_error('gpr_$allocate_attribute_block',status)
c     alloue une bitmap sans remise a zero
      call gpr_$allocate_bitmap(size,hi_plane_id
     +    ,attribute_desc_bitmap,bitmap_image,status)
      call print_error('gpr_$allocate_bitmap',status)
c       definie cette bitmap comme courante
      call gpr_$set_bitmap(bitmap_image,status)
      call print_error('gpr_$set_bitmap',status)
c
      call gpr_$set_clipping_active(.true.,ist)
      call print_error('gpr_$set_clipping_active',ist)
 
c     init des polices de caracteres
      call fonts(-1,jeux,taille,epais)
c     materialisation du pad
      call gpr_$set_text_background_value(-1,ist)
      call gpr_$set_linestyle(gpr_$solid,int2(0),ist)
      call gpr_$move(int2(1)         ,int2(1)         ,ist)
      call gpr_$line(int2(-1)+size(1),int2(1)         ,ist)
      call gpr_$line(int2(-1)+size(1),int2(-2)+size(2),ist)
      call gpr_$line(int2(1)         ,int2(-2)+size(2),ist)
      call gpr_$line(int2(1)         ,int2(1)         ,ist)
      call gpr_$set_text_value(1,ist)
      call gpr_$set_draw_value(1,ist)
c     fabrication des patterns de couleurs
      call set_bmp (couleur)
c     couleur initiale noir et nb de couleur
      color=1
      intens=0
      if(couleur.eq.coloree) then
c        couleur noir
         nbcolo=256
      elseif(couleur.eq.grisee) then
         color=6
         nbcolo=6
      else
         nbcolo=2
         r(0)=0
         v(0)=0
         b(0)=0
         r(1)=1
         v(1)=1
         b(1)=1
      endif
      call set_pat_fill(color)
      i3old=-1
c     coefs pour distance en h,s,l
      ch=4.
      cs=1.
      cl=3.
      return
 
2     continue
c     caracteristiques graphiques
c     i1=intensitee
c     i2=si stereo droite ou gauche
c     i3=couleur
      if(i3.ge.0)then
        color=min(abs(i3),256)
      endif
      if(i2.gt.0)then
        icote=i2
      endif
2000  continue
      if(color.ne.i3old)then
c        print*,'perif8:ligh3;color=',color
        call set_pat_fill (color)
        i3old = color
        if(color.ne.0)then
          if(couleur.ne.coloree)then
            color=1
            j=1
          else
            if(color.gt.8.)then
c             recherche de la couleur (des textes et des traits)
c              entre 1 et 8 la plus proche de color
              dd=1.e+20
              do i=1,8
                ddd= .5*abs(r(color)-r(i)) + .4*abs(v(color)-v(i))
     +               + .6*abs(b(color)-b(i))
                if(ddd.le.dd)then
                  j=i_coul(i)
                  dd=ddd
                endif
              enddo
            else
              j=i_coul(color)
            endif
          endif
          call gpr_$set_text_value(j,ist)
          call gpr_$set_draw_value(j,ist)
          intens=min(max(nint( (0.3*r(color)+0.59*v(color)
     $                      +0.11*b(color))*5. ),0),5)
        else
          call gpr_$set_text_value(0,ist)
          call gpr_$set_draw_value(0,ist)
        endif
      endif
      if(stereo.and.couleur.eq.coloree)then
c         print*,'perif8:ligh3:stereo:intens=',intens,' icote=',icote
         if(icote.eq.gauche)then
           d_g=1
           call gpr_$set_plane_mask(int2(4),ist)
           call print_error('gpr_$set_plane_mask',ist)
          if(intens.eq.5)then
            ic=9
          else
            ic=191-intens
          endif
          j=i_coul(3)  ! magenta
         elseif(icote.eq.droite)then
           d_g=2
           call gpr_$set_plane_mask(int2(2),ist)
           call print_error('gpr_$set_plane_mask',ist)
          if(intens.eq.5)then
            ic=9
          else
            ic=64-intens
          endif
          j=i_coul(2)    !cyan
         endif
        call set_pat_fill (ic)
        call gpr_$set_text_value(j,ist)
        call gpr_$set_draw_value(j,ist)
      endif
      return
 
3     continue
c     type trace des lignes
c     i1=type trace
c     v1(1) = epaisseur du trait en millimetres
      itype=min(max(i1,0),4)
      epais=max(nint(v1(1)*coef/10.),1)
3001    continue
      if(itype.eq.0)then
c       en continue
        call gpr_$set_linestyle(gpr_$solid,int2(itype),ist)
        call print_error('perif8:gpr_$set_linestyle',ist)
      elseif(itype.gt.0)then
c        call gpr_$set_linestyle(gpr_$dotted,int2(itype),ist)
        call gpr_$set_line_pattern(int2(1),patern(itype,1),int2(16),ist)
        call print_error('perif8:gpr_$set_linestyle',ist)
      endif
      return
 
4     continue
c     ligne
c     v1,v2  extremites de la ligne (real)
      if(itype.lt.0)return
      parien = .true.
      if(.not.face)then
        xx=v1(1)*coef
        yy=v1(2)*coef
        xx1=v2(1)*coef
        yy1=v2(2)*coef
        if(epais.le.1)then
          ix(1,d_g)=int2(max(-32766.,min(32766.,xx)))
          iy(1,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy)))
          ix(2,d_g)=int2(max(-32766.,min(32766.,xx1)))
          iy(2,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy1)))
          call gpr_$multiline(ix(1,d_g),iy(1,d_g),int2(2),ist)
        else
          call thick_l(xx,yy,xx1,yy1,epais)
        endif
      else
c       mode facette
c       on met les sommets en tableau
        if(indxdg(d_g).eq.0)then
          indxdg(d_g)=1
          indx=1
          xx=v1(1)*coef
          yy=v1(2)*coef
          ix(indx,d_g)=int2(max(-32766.,min(32766.,xx)))
          iy(indx,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy)))
        endif
        if(indxdg(d_g).lt.mxpoint) then
          indxdg(d_g)=indxdg(d_g)+1
          indx=indxdg(d_g)
          xx=v2(1)*coef
          yy=v2(2)*coef
          ix(indx,d_g)=int2(max(-32766.,min(32766.,xx)))
          iy(indx,d_g)=int2(max(-32766.,min(32766.,float(size(2))-yy)))
        endif
      endif
      return
 
5     continue
c     texte
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      parien = .true.
      xx=v1(1)*coef
      yy=v1(2)*coef
c      print*,'perif8:texte:x,y=',v1(1),v1(2),' intens=',intens
c     $      ,' d_g=',d_g
      if(i1.eq.1
     +    .and.(string(1:1).eq.'.'
     +    .or.string(1:1).eq.'+'
     +    .or.string(1:1).eq.'*'
     +    .or.string(1:1).eq.'o'
     +    .or.string(1:1).eq.'x'
     +    .or.string(1:1).eq.'x'
     +    .or.string(1:1).eq.'o'))then
        call gpr_$inq_text_extent(string,int2(1),txsize,ist)
        xx=xx-txsize(1)/2
        yy=yy-txsize(2)/2
      else
c        centrage :deplacement normal
        nx=-sin(sens)*taille*deltay
        ny= cos(sens)*taille*deltay
c        centrage : deplacement longitudinal
        dx=cos(sens)*i1*taille*deltax
        dy=sin(sens)*i1*taille*deltax
        xx=xx-dx-nx
        yy=yy-dy-ny
      endif
      ix(1,d_g)=int2(max(-32766,min(32766,int(xx))))
      iy(1,d_g)=int2(max(-32766,min(32766,int4(size(2))-int(yy))))
      call gpr_$move(ix(1,d_g),iy(1,d_g),ist)
      call gpr_$text(string,int2(i1),ist)
      return
 
6     continue
c     debut as
c     i1=nom
      return
 
7     continue
c     fin as
      return
 
8     continue
c     caracteristique de trace du texte
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux si i1=0 on cherche la police qui a la taille la plus
c           proche de celle demandee
c             si i1 #0 on prend la police i1
      taille=v1(1)*coef
      jeux=i1
      sens=v2(1)*pi/2.
      call fonts(0,jeux,taille,epais)
      if(sens.gt.7*pi/4..or.sens.lt.pi/4.)then
        call gpr_$set_text_path(gpr_$right,ist)
      elseif(sens.lt.3*pi/4.)then
        call gpr_$set_text_path(gpr_$up,ist)
      elseif(sens.lt.5*pi/4.)then
        call gpr_$set_text_path(gpr_$left,ist)
      else
        call gpr_$set_text_path(gpr_$down,ist)
      endif
      return
c
9     continue
c     debut de facette
      face=.true.
      indxdg(1)=0
      indxdg(2)=0
      return
c
10    continue
c     fin de facette
      face=.false.
      if(stereo)then
        imaxi=2
      else
        imaxi=1
      endif
      do idg=1,imaxi
        if(stereo)then
c          print*,'perif8:finfac:stereo:intens=',intens
c     $          ,' indxdg=',indxdg(idg)
          if(idg.eq.1)then   ! couleur 3 magenta
            call gpr_$set_plane_mask(int2(4),ist)
            call print_error('gpr_$set_plane_mask',ist)
            if(intens.eq.5)then
              ic=9
            else
              ic=191-intens
            endif
            j=i_coul(3)    !magenta
          else        ! couleur 2  cyan 
            call gpr_$set_plane_mask(int2(2),ist)
            call print_error('gpr_$set_plane_mask',ist)
            if(intens.eq.5)then
              ic=9
            else
              ic=64-intens
            endif
            j=i_coul(2)    !cyan
          endif
          call set_pat_fill (ic)
          call gpr_$set_text_value(j,ist)
          call gpr_$set_draw_value(j,ist)
        endif
        indx=indxdg(idg)
        if(indx.ge.3)then
          call gpr_$start_pgon(ix(1,idg),iy(1,idg),ist)
          call gpr_$pgon_polyline(ix(2,idg),iy(2,idg),int2(indx-1),ist)
          call gpr_$close_fill_pgon(ist)
        endif
      enddo
      indxdg(1)=0
      indxdg(2)=0
      return
c
11    continue
c     clean de l'ecran
c     ecriture de la bitmap
      if(parien) then
        nbplot = nbplot +1
        call send_image  (bitmap_image,bitmap_1,size,hi_plane_id)
        call gpr_$clear(0,ist)
c       materialisation du pad
        call gpr_$set_linestyle(gpr_$solid,int2(0),ist)
        call gpr_$move(int2(1)         ,int2(1)         ,ist)
        call gpr_$line(int2(-1)+size(1),int2(1)         ,ist)
        call gpr_$line(int2(-1)+size(1),int2(-2)+size(2),ist)
        call gpr_$line(int2(1)         ,int2(-2)+size(2),ist)
        call gpr_$line(int2(1)         ,int2(1)         ,ist)
      endif
      parien = .false.
      goto 3001
 
12    continue
c     display du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
      goto 20
c
13    continue
c     open du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
      return
 
14    continue
c     close
      return
 
15    continue
c     kill du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
 
16    continue
c     remove du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
      return
 
17    continue
c     renvoie les valeurs du onto dans v1
c     onto= taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      v1(1)=0.
      v1(2)=size(1)/coef
      v1(3)=0.
      v1(4)=size(2)/coef
      return
c
18    continue
c     teste si le segment existe
c     ich=nom du segment ich(1),ich(2),ich(3)
c     renvoie dans i2 :
c           0 si nom existe
c          #0 si nom n'existe pas
      return
 
19    continue
c     renvoie le nom du segment suivant
c     en entree:
c       i1=1 initialisation de la recherche des noms
c       i1=0 nom suivant
c     en sortie:
c       i2=0 si la cle suivante existe
c       i2=1 s'il n|y a plus de cle
c       ich(1)..(3) =nom de la cle
 
20    continue
c     update des modifications
c               ------------------------------------
c
c      ecriture de la bitmap
      if(parien) then
        call send_image  (bitmap_image,bitmap_1,size,hi_plane_id)
        nbplot = nbplot +1
      endif
      parien = .false.
      return
 
21    continue
c     fin
      icont=0
      if(parien) then
        nbplot = nbplot +1
c       ecriture de la bitmap on double
c        print *,'h  plan id =',hi_plane_id
        call send_image  (bitmap_image,bitmap_1,size,hi_plane_id)
      endif
      print *,'perif8 versatec: on imprime ',nbplot,' dessin(s)'
     $       ,' dans fichier:',namfil
      call output_vf (print,4,0)
      call detach_vf(unit)
      if(nbplot.ne.0.or.parien) then
        call exec('prf_f3d -versaplot -nc -d '//namfil)
      endif
c      call exec ('dlf '// namfil)
c     desalloue les bit_map
      call gpr_$terminate(.false.,ist)
      call print_error('gpr_$terminate',ist)
      return
 
22    continue
c     stereo  i1=1 (oui) i1=0 (non)
      if(i1.eq.1)then
        stereo=.true.
        color=1
        intens=0
      else
        stereo=.false.
        call gpr_$set_plane_mask(int2(15),ist)
        call print_error('gpr_$set_plane_mask',ist)
        color=2
        call set_pat_fill(color)
      endif
      i3old=-1
      i2=0
      goto 2000
 
23    continue
c      inqcol: renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
       if(couleur.eq.coloree.or.couleur.eq.grisee)then
         v1(1)=r(color)
         v2(1)=v(color)
         v3(1)=b(color)
       else
         v1(1)=0.
         v2(1)=0.
         v3(1)=0.
       endif
       return
 
24    continue
c     setcol: force v1(1),v2(1),v3(1) [0...1] comme couleur courante
      if(stereo)then
        intens=min(max(nint((0.3*v1(1)+0.59*v2(1)+0.11*v3(1))*5.),0),5)
c        print*,'perif8:setcol:stereo:intens=',intens
        if(d_g.eq.1)then  ! couleur 3 magenta
          call gpr_$set_plane_mask(int2(4),ist)
          call print_error('gpr_$set_plane_mask',ist)
          if(intens.eq.5)then
            ic=9
          else
            ic=191-intens
          endif
          j=i_coul(3)    !magenta
        else             ! couleur 2  cyan 
          call gpr_$set_plane_mask(int2(2),ist)
          call print_error('gpr_$set_plane_mask',ist)
          if(intens.eq.5)then
            ic=9
          else
            ic=64-intens
          endif
          j=i_coul(2)    !cyan
        endif
        call set_pat_fill (ic)
        call gpr_$set_text_value(j,ist)
        call gpr_$set_draw_value(j,ist)
        return
      endif
      if(couleur.eq.n_b)then
        if(v1(1).eq.1..and.v2(1).eq.1..and.v3(1).eq.1.)then
          color=0
        else
          color=1
        endif
      else
        rr=v1(1)
        vv=v2(1)
        bb=v3(1)
cc       conversion en hsl
c        call rgbhsv(rr,vv,bb,hh,ss,ll)
c       recherche de la couleur de la spectrum la plus proche
c         de rr,vv,bb
        d=1.e+30
        if(couleur.eq.coloree)then
          imin=0
        else
          imin=8
        endif
        do  i=imin,imin+nbcolo
          d1=(rr-r(i))**2+(vv-v(i))**2+(bb-b(i))**2
c           d1= (ch*(hh-h(i)))**2+(cs*(ss-s(i)))**2
c     +        +(cl*(ll-l(i)))**2
          if(d1.lt.d)then
            color=i-imin
            d=d1
c          elseif(d1.eq.d)then
c            if(abs(hh-h(i)).lt.abs(hh-h(color+imin)))then
c              color=i-imin
c              d=d1
c            endif
          endif
        enddo
c        print*,rr,vv,bb,' ========> la couleur',color,' du spectrum'
      endif
      goto 2000
 
25    continue
c     inbcol: renvoie dans i1 le nombre de couleurs possibles
      i1=nbcolo
      return
 
26    continue
c    settbc: force v1(1:),v2(1:),v3(1:) [0...1] dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             renvoie i3=0 si table modifiable sinon i3=-1
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c      print*,'versatec: impossible de modifier la table de couleur'
      i3=-1
      return
 
27    continue
c     inqtbc: renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
c             les indices i1 et i2 varient entre 0 et nbcolo-1
      if(couleur.eq.coloree)then
        imin=0
      else
        imin=9
      endif
      ii1=min(i1,i2)
      ii2=max(i1,i2)
      ii1=min(max(ii1,0),nbcolo-1)
      ii2=min(max(ii2,0),nbcolo-1)
      j=0
      do i=ii1,ii2
        j=j+1
        v1(j)=r(i+imin)
        v2(j)=v(i+imin)
        v3(j)=b(i+imin)
      enddo
      return
 
28    continue
c--------  clip hard ------------
c     v1(1:4) = xmin,xmax,ymin,ymax
      if(i1.eq.1) then
c       clipping
        if(v1(2).gt.v1(1).and.v1(4).gt.v1(3)) then
          fenetre_clip(1) =         v1(1)*coef
          fenetre_clip(2) = size(2)-v1(4)*coef
          fenetre_clip(3) = min( int2(v1(2)*coef+1.)
     &                          - fenetre_clip(1), size(1) )
          fenetre_clip(4) = min( int2(size(2)-v1(3)*coef+1.)
     &                          - fenetre_clip(2) , size(2) )
          call gpr_$set_clipping_active(.true.,ist)
          call gpr_$set_clip_window(fenetre_clip,ist)
        else
          print *,'perif8:fenetre de clipping hard invalide '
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
      i1=1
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
c     si i1 >0 cela signifie que l'on gere correctement TOUTES
c                                                       ======
c      les instructions:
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
c     hardcopy ( i1 =choix  1 | 2 )
      print*,'PAS DE HARD-COPY POUR PERIF8!'
      return

36    continue
c     commentaire dans string(1:i1)
c      print*,'%%%%%% ',string(1:i1),' %%%%%%'
      return

      end
