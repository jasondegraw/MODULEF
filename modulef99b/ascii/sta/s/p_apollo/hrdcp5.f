      subroutine hrdcp5(chx,chcoul)
      integer chx,chcoul
c **********************************************************************
c     but : hardcopy de l'ecran d'un apollo sur un driver
c     chcoul choix de sortie couleur ou noir/blanc
c     chcoul = 0 choix automatique selon les possibilitees
c            = 1 noir/blanc
c            = 2 couleur
c     suivant le nombre de couleurs de l'apollo:
c     si noir et blanc ou nombre de couleurs < 8:
c          chx = 1  -->  LASER_WRITER
c          chx = 2  -->  V80
c     si couleur:
c          chx = 1  -->  T4692
c          chx = 2  -->  SPECTRUM
c     -----
c **********************************************************************
c     suivant le nombre de couleurs on fait un hardcopy sur le tektro
c     ou sur la laser ou la V80
      character*256  kinfo,namfil,utili
      external kinfo
      character*4 extend,suffix
      integer l,nbcolo,i,count,unit,lutili,choix
      real x
      integer v80,laser,t4692,spectrum
      parameter(v80=0,laser=1,t4692=3,spectrum=3)
      integer longg
      external longg
 
 
c      save count
c      data count/0/
 
      call inbcol(nbcolo)
      utili=kinfo('UTILISATEUR')
      do 1 lutili=80,1,-1
         if(utili(lutili:lutili).ne.' ')goto 2
1     continue
      lutili=1
      utili='X'
2     continue
      if(chcoul.eq.1)then ! noir| blanc 
        nbcolo=2
      elseif(chcoul.eq.2)then ! couleur
        nbcolo=256
      endif
      if(nbcolo.lt.8)then
        if(chx.eq.1)then
          choix=laser
        elseif(chx.eq.2)then
          choix=v80
        else
          choix=laser
        endif
      else
        if(chx.eq.1)then
          choix=t4692
        elseif(chx.eq.2)then
          choix=spectrum
        else
          choix=t4692
        endif
      endif
      suffix='.bmf'
      if (nbcolo .lt. 8) then
        if(choix.eq.v80)then
          namfil='/tmp/v80.' // utili(1:lutili) 
          suffix=' '
        elseif(choix.eq.laser)then
          namfil='/tmp/' // utili(1:lutili)
        endif
      else
        if(choix.eq.t4692)then
          namfil='/tmp/' // utili(1:lutili)
        elseif(choix.eq.spectrum)then
          namfil='/tmp/' // utili(1:lutili)
        endif
      endif
 
      l=longg(namfil)
      if (nbcolo .lt. 8) then
        if(choix.eq.v80)then
          print*,'HARDCOPY NOIR ET BLANC SUR VERSATEC V80'
          call hard80(1,namfil) ! pour V80 
          l=longg(namfil)
          print*,'Impression du fichier de HARDCOPY:"'
     +                       //namfil(1:l)//'"'
          call exec('prf_f3d -gmf  -nc -d '//namfil(1:l))
        elseif(choix.eq.laser)then
          print*,'HARDCOPY NOIR ET BLANC SUR LASER "',namfil(1:l),'"'
          call savimg(namfil)
          l=longg(namfil)
          print*,'Impression du fichier de HARDCOPY:"'
     +                       //namfil(1:l)//'"'
          call exec('prf_f3d -bmf_bw -nc -d '//namfil(1:l))
        endif
      else
        if(choix.eq.t4692)then
          print*,'HARDCOPY COULEUR TEKTRO 4692  "',namfil(1:l),'"'
          call savimg(namfil)
          l=longg(namfil)
          print*,'Impression du fichier de HARDCOPY:"'
     +                       //namfil(1:l)//'"'
        call exec('prf_f3d -bmf_color -nc -d ' //namfil(1:l))
        elseif(choix.eq.spectrum)then
          print*,'HARDCOPY COULEUR SPECTRUM'
          call copie_screen(namfil)
          l=longg(namfil)
          print*,'Impression du fichier de HARDCOPY:"'
     +                       //namfil(1:l)//'"'
          call exec('prf_f3d -versaplot -nc -d '//namfil(1:l))
        endif
      endif
      print*,'FIN DU HARDCOPY APOLLO'
      end
