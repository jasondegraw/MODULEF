      subroutine lookk
      include 'td2d.ins'
      include 'bds.ins'
      include 'key_board.ins'
      integer  scnbut,ptccod
      external scnbut,ptccod
c===============================================================================
      integer mxgen,mxmem
      parameter(mxgen=30000,mxmem=10000)
      integer nfic
      integer i,ix,iy,nbx,nby,nbxmin,nbymin,nbxmax,nbymax
      real dx,dy,x1,y1,x2,y2,delta
      integer sizpil
      data sizpil/111/

      call wchars('<<<<<<<<<<< INITILISATION DE VISU >>>>>>>>>>>>>')
      nbx=1
cx      nbxmin=1
cx      nbxmax=maxfen
cx      call rintg('Nombre d''ecrans initiaux en X ?',nbx,nbxmin,nbxmax)
      nby=1
cx      nbymin=1
cx      nbymax=max(maxfen/nbx,1)
cx      call rintg('Nombre d''ecrans initiaux en Y ?',nby,nbymin,nbymax)
      

      infile=oui
      outfil=0
      devic=0
      call defdev(devic,paro,pari,strdev)
      call szscrn(tecran(1),tecran(2),tecran(3),tecran(4))
      call inbcol(nbcolo)
      call inqcur(existc)  ! ya at'il un curseur? 
      if(existc)then  ! si il y a un curseur
        call inqcrc(nbbout,tbout)    ! nombre de touches de la souris
      else
        nbbout=0 
      endif
      call inqtbc(r,v,b,0,nbcolo-1)
      call settbc(r,v,b,0,1,i)
      tmodif = i.eq.0     ! i=0 --> table de couleur modifiable
      if(.not.tmodif)then 
        if(debug)print*,'LOOKK: table de couleur non modifiable'
      endif 
c     init des couleurs
      colors(1,1)=1.  ! rouge
      colors(2,1)=0.
      colors(3,1)=0.
      colors(1,2)=1.  ! jaune
      colors(2,2)=1.
      colors(3,2)=0.
      colors(1,3)=0.  ! vert
      colors(2,3)=1.
      colors(3,3)=0.
      colors(1,4)=0.  ! cyan
      colors(2,4)=1.
      colors(3,4)=1.
      colors(1,5)=0.  ! bleu
      colors(2,5)=0.
      colors(3,5)=1.
      colors(1,6)=1.  ! magenta
      colors(2,6)=0.
      colors(3,6)=1.
      colors(1,7)=1.  ! blanc
      colors(2,7)=1.
      colors(3,7)=1.
      colors(1,8)=0.  ! noir
      colors(2,8)=0.
      colors(3,8)=0.
      colors(1,9)=0.5 ! gris
      colors(2,9)=0.5
      colors(3,9)=0.5
      colors(1,10)=0.25  ! gris clair
      colors(2,10)=0.25
      colors(3,10)=0.25
      colors(1,11)=0.75  ! gris sombre
      colors(2,11)=0.75
      colors(3,11)=0.75
      colors(1,12)=0.  ! bleu sombre
      colors(2,12)=0.
      colors(3,12)=0.5
      colors(1, 13)= 0.4392157   ! aquamarine
      colors(2, 13)= 0.8588235
      colors(3, 13)= 0.5764706
      colors(1, 14)= 0.1960784   ! MediumAquamarine
      colors(2, 14)= 0.8000000
      colors(3, 14)= 0.6000000
      colors(1, 15)= 0.3725490   ! CadetBlue
      colors(2, 15)= 0.6235294
      colors(3, 15)= 0.6235294
      colors(1, 16)= 0.2588235   ! CornflowerBlue
      colors(2, 16)= 0.2588235
      colors(3, 16)= 0.4352941
      colors(1, 17)= 0.4196078   ! DarkSlateBlue
      colors(2, 17)= 0.1372549
      colors(3, 17)= 0.5568628
      colors(1, 18)= 0.7490196   ! LightBlue
      colors(2, 18)= 0.8470588
      colors(3, 18)= 0.8470588
      colors(1, 19)= 0.5607843   ! LightSteelBlue
      colors(2, 19)= 0.5607843
      colors(3, 19)= 0.7372549
      colors(1, 20)= 0.1960784   ! MediumBlue
      colors(2, 20)= 0.1960784
      colors(3, 20)= 0.8000000
      colors(1, 21)= 0.4980392   ! MediumSlateBlue
      colors(2, 21)= 0.0000000
      colors(3, 21)= 1.000000
      colors(1, 22)= 0.1843137   ! MidnightBlue
      colors(2, 22)= 0.1843137
      colors(3, 22)= 0.3098039
      colors(1, 23)= 0.1372549   ! NavyBlue
      colors(2, 23)= 0.1372549
      colors(3, 23)= 0.5568628
      colors(1, 24)= 0.1372549   ! navy
      colors(2, 24)= 0.1372549
      colors(3, 24)= 0.5568628
      colors(1, 25)= 0.1960784   ! SkyBlue
      colors(2, 25)= 0.6000000
      colors(3, 25)= 0.8000000
      colors(1, 26)= 0.0000000   ! SlateBlue
      colors(2, 26)= 0.4980392
      colors(3, 26)= 1.000000
      colors(1, 27)= 0.1372549   ! SteelBlue
      colors(2, 27)= 0.4196078
      colors(3, 27)= 0.5568628
      colors(1, 28)= 1.000000   ! coral
      colors(2, 28)= 0.4980392
      colors(3, 28)= 0.0000000
      colors(1, 29)= 0.5568628   ! firebrick
      colors(2, 29)= 0.1372549
      colors(3, 29)= 0.1372549
      colors(1, 30)= 0.6470588   ! brown
      colors(2, 30)= 0.1647059
      colors(3, 30)= 0.1647059
      colors(1, 31)= 0.9568627   ! sandybrown
      colors(2, 31)= 0.6431373
      colors(3, 31)= 0.3764706
      colors(1, 32)= 0.8000000   ! gold
      colors(2, 32)= 0.4980392
      colors(3, 32)= 0.1960784
      colors(1, 33)= 0.8588235   ! goldenrod
      colors(2, 33)= 0.8588235
      colors(3, 33)= 0.4392157
      colors(1, 34)= 0.9176471   ! MediumGoldenrod
      colors(2, 34)= 0.9176471
      colors(3, 34)= 0.6784314
      colors(1, 35)= 0.1843137   ! DarkGreen
      colors(2, 35)= 0.3098039
      colors(3, 35)= 0.1843137
      colors(1, 36)= 0.3098039   ! DarkOliveGreen
      colors(2, 36)= 0.3098039
      colors(3, 36)= 0.1843137
      colors(1, 37)= 0.1372549   ! ForestGreen
      colors(2, 37)= 0.5568628
      colors(3, 37)= 0.1372549
      colors(1, 38)= 0.1960784   ! LimeGreen
      colors(2, 38)= 0.8000000
      colors(3, 38)= 0.1960784
      colors(1, 39)= 0.4196078   ! MediumForestGreen
      colors(2, 39)= 0.5568628
      colors(3, 39)= 0.1372549
      colors(1, 40)= 0.2588235   ! MediumSeaGreen
      colors(2, 40)= 0.4352941
      colors(3, 40)= 0.2588235
      colors(1, 41)= 0.4980392   ! MediumSpringGreen
      colors(2, 41)= 1.000000
      colors(3, 41)= 0.0000000
      colors(1, 42)= 0.5607843   ! PaleGreen
      colors(2, 42)= 0.7372549
      colors(3, 42)= 0.5607843
      colors(1, 43)= 0.1372549   ! SeaGreen
      colors(2, 43)= 0.5568628
      colors(3, 43)= 0.4196078
      colors(1, 44)= 0.0000000   ! SpringGreen
      colors(2, 44)= 1.000000
      colors(3, 44)= 0.4980392
      colors(1, 45)= 0.6000000   ! YellowGreen
      colors(2, 45)= 0.8000000
      colors(3, 45)= 0.1960784
      colors(1, 46)= 0.1843137   ! DarkSlateGrey
      colors(2, 46)= 0.3098039
      colors(3, 46)= 0.3098039
      colors(1, 47)= 0.3294118   ! DimGrey
      colors(2, 47)= 0.3294118
      colors(3, 47)= 0.3294118
      colors(1, 48)= 0.6588235   ! LightGrey
      colors(2, 48)= 0.6588235
      colors(3, 48)= 0.6588235
      colors(1, 49)= 0.6235294   ! khaki
      colors(2, 49)= 0.6235294
      colors(3, 49)= 0.3725490
      colors(1, 50)= 0.5568628   ! maroon
      colors(2, 50)= 0.1372549
      colors(3, 50)= 0.4196078
      colors(1, 51)= 0.8000000   ! orange
      colors(2, 51)= 0.1960784
      colors(3, 51)= 0.1960784
      colors(1, 52)= 0.8588235   ! orchid
      colors(2, 52)= 0.4392157
      colors(3, 52)= 0.8588235
      colors(1, 53)= 0.6000000   ! DarkOrchid
      colors(2, 53)= 0.1960784
      colors(3, 53)= 0.8000000
      colors(1, 54)= 0.5764706   ! MediumOrchid
      colors(2, 54)= 0.4392157
      colors(3, 54)= 0.8588235
      colors(1, 55)= 0.7372549   ! pink
      colors(2, 55)= 0.5607843
      colors(3, 55)= 0.5607843
      colors(1, 56)= 0.9176471   ! plum
      colors(2, 56)= 0.6784314
      colors(3, 56)= 0.9176471
      colors(1, 57)= 0.3098039   ! IndianRed
      colors(2, 57)= 0.1843137
      colors(3, 57)= 0.1843137
      colors(1, 58)= 0.8588235   ! MediumVioletRed
      colors(2, 58)= 0.4392157
      colors(3, 58)= 0.5764706
      colors(1, 59)= 1.000000   ! OrangeRed
      colors(2, 59)= 0.0000000
      colors(3, 59)= 0.4980392
      colors(1, 60)= 0.8000000   ! VioletRed
      colors(2, 60)= 0.1960784
      colors(3, 60)= 0.6000000
      colors(1, 61)= 0.4352941   ! salmon
      colors(2, 61)= 0.2588235
      colors(3, 61)= 0.2588235
      colors(1, 62)= 0.5568628   ! sienna
      colors(2, 62)= 0.4196078
      colors(3, 62)= 0.1372549
      colors(1, 63)= 0.8588235   ! tane
      colors(2, 63)= 0.5764706
      colors(3, 63)= 0.4392157
      colors(1, 64)= 0.8470588   ! thistle
      colors(2, 64)= 0.7490196
      colors(3, 64)= 0.8470588
      colors(1, 65)= 0.6784314   ! turquoise
      colors(2, 65)= 0.9176471
      colors(3, 65)= 0.9176471
      colors(1, 66)= 0.4392157   ! DarkTurquoise
      colors(2, 66)= 0.5764706
      colors(3, 66)= 0.8588235
      colors(1, 67)= 0.4392157   ! MediumTurquoise
      colors(2, 67)= 0.8588235
      colors(3, 67)= 0.8588235
      colors(1, 68)= 0.3098039   ! violet
      colors(2, 68)= 0.1843137
      colors(3, 68)= 0.3098039
      colors(1, 69)= 0.6235294   ! BlueViolet
      colors(2, 69)= 0.3725490
      colors(3, 69)= 0.6235294
      colors(1, 70)= 0.8470588   ! wheat
      colors(2, 70)= 0.8470588
      colors(3, 70)= 0.7490196
      colors(1, 71)= 0.5764706   ! GreenYellow
      colors(2, 71)= 0.8588235
      colors(3, 71)= 0.4392157
      call ini_coul ! initialisation de la table de couleur   
      call initmn
      call trunit(nfic)
      call lirmn(nfic,prefix(1:lprefix)//'td2d_ecran')
      call lirmn(nfic,prefix(1:lprefix)//'td2d_pads')  
      call lirmn(nfic,prefix(1:lprefix)//'menu')
      call lirmn(nfic,prefix(1:lprefix)//'normal')
      call lirmn(nfic,prefix(1:lprefix)//'gestion')
      call lirmn(nfic,prefix(1:lprefix)//'pgestion')
      call lirmn(nfic,prefix(1:lprefix)//'full')
      call lirmn(nfic,prefix(1:lprefix)//'visu3d')
      call lirmn(nfic,prefix(1:lprefix)//'lecture')
      call lirmn(nfic,prefix(1:lprefix)//'comment_voir')
      call lirmn(nfic,prefix(1:lprefix)//'decoration')
      call lirmn(nfic,prefix(1:lprefix)//'isovaleurs')
      call lirmn(nfic,prefix(1:lprefix)//'couleur')
      call lirmn(nfic,prefix(1:lprefix)//'def_coupe')
      call lirmn(nfic,prefix(1:lprefix)//'deformees')
      call lirmn(nfic,prefix(1:lprefix)//'vecteur')
      call lirmn(nfic,prefix(1:lprefix)//'tenseur')
      call lirmn(nfic,prefix(1:lprefix)//'fonction')
      call lirmn(nfic,prefix(1:lprefix)//'solution')

      if(existc)then  ! si il y a un curseur
        ptout=ptccod('outpad')
        outfil=ptout
      endif
      call initialisat          ! initialisations generales 
      pxy=0
      fmark=1 ! fenetre marquee par defaut au depart
      level=0 
      dx=1./nbx
      dy=1./nby
      delta=0.003
      do ix=0,nbx-1
        do iy=0,nby-1
          x1=ix*dx +delta
          x2=x1+dx -delta
          y1=iy*dy +delta
          y2=y1+dy -delta
          call creer_fen(0,x1,y1,x2,y2) ! une fenetre par defaut au depart 
        enddo
      enddo
      call cliphd(.true.)
      end
