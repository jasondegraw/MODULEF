      subroutine scrtch(string)
      character *(*) string
c
c     affiche dans la fenetre reserv (en haut), string
c
      include 'emc2_commons.ins'
      common /F3D6/idevic
      integer idevic
c
      real ym,f(4)
      integer i,l
      character buf*256
c
      if(idevic.eq.0)then
        print*,'scrtch: ',string
        return
      endif

      ym=(reserv(3)+reserv(4))/2.1
      f(1)=reserv(1)
      f(2)=reserv(2)
      f(3)=ym
      f(4)=reserv(4)
      call noirci(f)
      call fentr2(f(1),f(2),f(3),f(4))
      call masqu2(0.,1.,0.,1.)
      call ligh3(-1,-1,colore(haut))
      call thick(epais)
      call limits(0)
 
c     si le texte n'est pas vide on l'affiche
      call thick(mince)
      call drw3tx((reserv(2)-reserv(1))/132.,0.,0)
      do 1 i=len(string),1,-1
         if(string(i:i).ne.' ')then
           goto 2
         endif
1     continue
2     continue
      l=min(i,256- (len(txmenu(numenu))+2) )
      if(l.ge.1.or.string(1:1).ne.' ')then
        i=index(txmenu(numenu),' ')
        if(i.eq.0)i=len(txmenu(numenu))
        buf=txmenu(numenu)(1:i) // ':' // string(1:l)
        call txt2d(buf,i+1+l,0.005,0.3)
        print*,'SCRTCH:',buf(1:i+1+l)
        call dring
        scrtc=.true.
      else
        scrtc=.false.
      endif
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      end
