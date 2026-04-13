      subroutine intext(outext,nbcmax,intxt,nbcin)
      character *(*) outext,intxt
      integer nbcmax,nbcin
c
c     affiche dans la fenetre reserv (en haut), outext et attend
c     un texte en entree (intxt) de nbcmax caracteres au plus
c     nbcin= nombre de caracteres effectivement entres
c
      include 'emc2_commons.ins'
      common /F3D6/idevic
      integer idevic
c
 
      real ym,f(4),xxx,yyy
      integer i,i1,l,ll
      character buf*256,buf1*256
c
      if(idevic.eq.0)then
        nbcin=0
        intxt=' '
        call rchars(outext, intxt, nbcin)
        if (nbcin.lt.len(intxt))    intxt(nbcin+1:)=' '
        return
      endif
c     teste si on est en interpretation
      if(ptintr.ne.0)then
c       on lit le texte sur le fichier
        intxt(1:nbcmax)=' '
        read(interp(ptintr),*,err=1,end=2)buf(1:len(outext))
     +     ,intxt(1:max(1,nbcmax))
c       recherche de la fin de la chaine
        do 10 nbcin=nbcmax,1,-1
          if(intxt(nbcin:nbcin).eq.';')goto 11
10      continue
        nbcin=1
11      continue
        intxt(nbcin:)=' '
        nbcin=nbcin-1
        if(nbcin.eq.0)then
          call scrtch(outext(1:len(outext)))
          print*,'INTEXT:',outext(1:len(outext))
        else
          buf= outext(1:len(outext)) // ' ' // intxt(1:nbcin)
          call scrtch(buf(1:len(outext)+nbcin+1))
          print*,'INTEXT:',buf(1:len(outext)+nbcin+1)
        endif
      else
        ym=(reserv(3)+reserv(4))/2.1
        f(1)=reserv(1)
        f(2)=reserv(2)
        f(3)=ym
        f(4)=reserv(4)
        call noirci(f)
        call fentr2(f(1),f(2),f(3),f(4))
        call masqu2(f(1),f(2),f(3),f(4))
        call ligh3(-1,-1,colore(haut))
        call thick(epais)
c        call limits(0)
 
        call thick(mince)
        call drw3tx((reserv(2)-reserv(1))/132.,0.,0)
        i=index(txmenu(numenu),' ')
        if(i.eq.0)i=16
        buf=txmenu(numenu)(1:i) // ':' // outext(1:len(outext))
        intxt=' '
        xxx=f(1)+0.005*(f(2)-f(1))
        yyy=f(3)+0.3*  (f(4)-f(3))
        nbcin=0
        call getext(buf(1:i+1+len(outext)),xxx,yyy
     +           ,min(nbcmax,256),intxt,nbcin)
        if(nbcin.gt.0)then
          do 99 l=nbcin,1,-1
            nbcin=l
            if(intxt(l:l).ne.' ')goto 98
99        continue
          nbcin = 0
98        continue      
        endif
        if(nbcin.ne.0)then
          print*,'INTEXT:',buf(1:i+1+len(outext))
     +        ,(intxt(ll:ll),ll=1,nbcin)
        else
          print*,'INTEXT:',buf(1:i+1+len(outext))
        endif
        scrtc=.true.
      endif
c     teste si on est en trace
1     continue
      if(trace.ne.0)then
        if(nbcin.eq.0)then
          buf(1:1)=';'
        else
          buf=intxt(1:nbcin) // ';'
        endif
        call inquot(buf(1:nbcin+1),buf1,i1)
        call inquot(outext(1:len(outext)),buf,i)
        write(trace,*)buf(1:i),' ',buf1(1:i1)
      endif
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      return
 
2     continue
      nbcin=0
      call fentr2(fentre(1),fentre(2),fentre(3),fentre(4))
      call masqu2(masque(1),masque(2),masque(3),masque(4))
      return
      end
