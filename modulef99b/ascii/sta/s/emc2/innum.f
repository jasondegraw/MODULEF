      subroutine innum(outext,reel,intg,bool,type,contrs
     +    ,mini,maxi,minr,maxr)
      character *(*) outext
      integer intg,type,contrs,mini,maxi
      real reel,minr,maxr
      logical bool
c
c     affiche dans la fenetre reserv (en haut), outext et attend
c     un nombre en entree  de type type (0=entier, 1=real, 2=logical) .
c         si constr=0 pas de contraintes
c         si constr -= 0 contraintes et: selon  type
c            mini,maxi   min et max en entier
c            minr,maxr   min et max en float
c
      include 'emc2_commons.ins'
      common /F3D6/idevic
      integer idevic
c
 
      real ym,f(4)
      integer i,i1,nbcin
      character buf*256,buf1*256,intxt*256
c
      if(idevic.eq.0)then
        if(type.eq.0)then  ! entier
           if (contrs.eq.0) then
            call rintg(outext,intg,-IINFO('GRAND'),IINFO('GRAND'))
           else 
            call rintg(outext,intg,mini,maxi)
           endif
        elseif(type.eq.1)then ! real
          if (contrs.eq.0) then
            call rreal(outext,reel,-RINFO('GRAND'),RINFO('GRAND'))
          else
            call rreal(outext,reel,minr,maxr)
          endif
        elseif(type.eq.2)then ! bool
          LECT=IINFO('L')
          IMPR=IINFO('I')
          write(IMPR,*)outext
          read(LECT,*) bool 
        endif
        return
      endif
c     teste si on est en interpretation
      if(ptintr.ne.0)then
c       on lit le texte sur le fichier d'interpretation
        intxt=' '
        read(interp(ptintr),*,err=1,end=2)buf(1:len(outext))
     +     ,intxt
c       recherche de la fin de la chaine
        do 10 nbcin=len(intxt),1,-1
          if(intxt(nbcin:nbcin).eq.';')goto 11
10      continue
        nbcin=1
11      continue
        intxt(nbcin:)=' '
        nbcin=nbcin-1
        if(nbcin.eq.0)then
          call scrtch(outext(1:len(outext)))
c          print*,'innum:',outext(1:len(outext))
        else
          buf= outext(1:len(outext)) // ' ' // intxt(1:nbcin)
          call scrtch(buf(1:len(outext)+nbcin+1))
c          print*,'innum:',buf(1:len(outext)+nbcin+1)
        endif
      else
c       on n'est pas en interpretation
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
        if(i.eq.0)i=len(txmenu(numenu))
        buf=txmenu(numenu)(1:i) // ':' // outext(1:len(outext))
        intxt=' '
        nbcin=0
c       pour attirer l'attention de l'utilisateur
        call dring
        call getnum(buf(1:17+len(outext)),f(1)+0.005*(f(2)-f(1))
     +                                   ,f(3)+0.3  *(f(4)-f(3))
     +   ,reel,intg,bool,type,contrs,mini,maxi,minr,maxr)
        if(type.eq.0)then
          if(contrs.eq.0)then
            print*,'INNUM:',buf(1:17+len(outext))
          else
            print*,'                   min=',mini,' maxi=',maxi
          endif
          print*,'                     :',intg
        elseif(type.eq.1)then
          if(contrs.eq.0)then
            print*,'INNUM:',buf(1:17+len(outext))
          else
            print*,'                    min=',minr,' maxr=',maxi
          endif
          print*,'                      :',reel
        elseif(type.eq.2)then
          print*,'INNUM:',buf(1:17+len(outext)),bool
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
