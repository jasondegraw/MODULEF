      integer function lgscan(opt,ident,lident,rval,buf,status,ptout)
      character*(*) buf
      integer status,ptout
c-----------------------------------------------------------------------
c     but: fonction d'analyseur lexical (scanner)
c-----------------------------------------------------------------------
c     in:
      integer opt
 
c       opt = 0 => on scanne
c       opt = -1 => on initailise
c       opt = 2  => impression pour erreur
c       opt = 3  => retour
c       opt = 4  => lire
c
c---------------
c     out:
      integer lident
      character ident*(*)
      double precision rval
c
c     renvoit dans scan le numero du terminal trouver
c        scan=valeur du caractere si special
c        scan=300 si nombre entier
c        scan=301 si nombre real
c        scan=400 si ident, (ident=chaine carac),(lident=nb carac)
c        scan=500 si string
c        scan=600 si EOF
c        scan = valeur du mot cle si mot cles
c
c        ident =  chaine de charactere contenant l'entite sytaxique lue
c                 qui est forme de lident caracteres
c
c        rval valeur du nombre courant lue
c
c-----------------------------------------------------------------------
c     programmeur F.Hecht INRIA.
c-----------------------------------------------------------------------
      external lglibn
      logical lglibn
c
      include 'lgparam.ins' 

      integer option
      character ch*1,buffer*255,string*255
c     -- buf contient la chaine de caractere lue
      integer ptbuf,carlue,ptold
c     -- ptbuf
 
      logical echo,debug
      integer trace
      save ptbuf,carlue,echo,trace,debug
 
      integer ptcles
c
      integer i,j,k,l,ptb1,typval,io
c
      integer lecteu,imprim,len
      intrinsic len
 
      character*50 nomfic,fmt*11,acc*10
      logical op
 
      save buffer,imprim,ptold
c
       include 'lgbouts_mots_cles.ins'
      data debug/.false./
c------------ fin des dcl ----------------------------------------------
c
      lgscan = 0
      option = opt
      status=ok
1     continue
      if(option.eq.-1)then
         debug = .false.
         echo  = .false.
         imprim = 6
         trace = 0
         ident = ' '
         lident = 0
         rval = 0.d0
         carlue=len(buf)
         ptbuf=0
         ptold = 0
         buffer = buf 
c        fin de l'initialisation
         return
      elseif(option.eq.2) then
        write(string,'(a,a,i3,a)')'###### ',ident,lident,' ######'
        call printy(string,ptout)
        goto 20000
      elseif(option.eq.3) then
      elseif(option.eq.4) then
      elseif(opt.eq.5) then
        debug = .not.debug
        return
      elseif(opt.eq.6) then
        echo =.not.echo
        return
      endif
      option = 3
      ptold = ptbuf
c
      ident = ' '
      lident = 0
      rval = 0
      if(ptbuf.eq.0) then
       carlue = len(buf)
       buffer = buf
      endif
2     continue
      ptbuf=ptbuf+1
      if(ptbuf.eq.carlue+1)then
c-----------------------------------------------------------------------
c       new_line = ';' (fin d'instruction)
c       new_line = rien 
c-----------------------------------------------------------------------
          lgscan=59
          ident=';'
          lident = 1
          return
c        goto 2
      elseif(ptbuf.gt.carlue+1)then
c-----------------------------------------------------------------------
c       nouvelle carte
c-----------------------------------------------------------------------
        ptbuf=0
        ptold = 0
        if(trace.ne.0)then
c         trace si lecture initial
          write (trace,'(a)') buf(1:carlue)
        endif
          status=suite
          return
      endif
      ch = buf(ptbuf:ptbuf)
      ptb1 = ptbuf
      if(ch.eq.'''')then
c-----------------------------------------------------------------------
c        'caracteres'
c-----------------------------------------------------------------------
        lident=0
8       continue
        if(ptbuf.lt.carlue)then
          ptbuf=ptbuf+1
          ch = buf(ptbuf:ptbuf)
          if(ch.ne.'''')then
c           on bouffe tout sauf '
            lident=lident+1
            ident(lident:lident)=ch
            goto 8
          elseif(ptbuf.lt.carlue) then
c           on teste si on a ''
            if(buf(ptbuf+1:ptbuf+1).eq.'''')then
              lident=lident+1
              ident(lident:lident)=ch
              ptbuf=ptbuf+1
              goto 8
            endif
          endif
c         la chaine est dans ident et a lident caracteres
          ident(lident+1:)=' '
          lgscan=500
        else
           call printy(
     +          ' erreur lgscan chaine a cheval sur 2 cartes'           #FR
c    +          ' error lgscan string over 2 cards'                     #GB
     +             ,ptout)
           call printy('  retapez! ',ptout)                             #FR
c          call printy('  re enter! ',ptout)                            #GB
           ptbuf=carlue+1
           goto 2
        endif
      elseif(lglibn(buf,ptbuf,carlue,rval,typval))then
c-----------------------------------------------------------------------
c        nombre
c-----------------------------------------------------------------------
        lgscan = 300 + typval
        ident=buf(ptb1:ptbuf)
        lident=ptbuf-ptb1+1
      elseif((lge(ch,'A').and.lle(ch,'Z')).or.
     +       (lge(ch,'a').and.lle(ch,'z')).or.
     +        ch.eq.'_') then
c-----------------------------------------------------------------------
c        identificateur ou mots cles
c-----------------------------------------------------------------------
        lident=0
9       continue
        if(    (lge(ch,'A').and.lle(ch,'Z'))
     +    .or. (lge(ch,'a').and.lle(ch,'z'))
     +    .or. (lge(ch,'0').and.lle(ch,'9'))
     +    .or.  ch.eq.'_'     ) then
          lident=lident+1
          ident(lident:lident)=ch
          ptbuf=ptbuf+1
          if(ptbuf.le.carlue) then
            ch = buf(ptbuf:ptbuf)
            goto 9
          endif
        endif
c       fin de l'ident il est dans ident et a lident caracs
        ptbuf=ptbuf-1
        ident(lident+1:)=' '
c
c       teste si mot cles
c       -----------------
        do 11 i=1,nbcles
         ptcles=adr(i)
          if(nbc(i).ne.lident)goto 11
          k=nbc(i)
          do 10 j=1,k
           l=ptcles+j-1
            if(cles(l).ne.ident(j:j))goto 11
10        continue
c        c'est un mot clef
         lgscan = val(i)
         return
11      continue
        lgscan=400
      elseif(ch.eq.' ')then
c-----------------------------------------------------------------------
c        blancs
c-----------------------------------------------------------------------
       lgscan = 32
12     continue
        if(ptbuf.lt.carlue)then
          if(buf(ptbuf+1:ptbuf+1).eq.' ')then
             ptbuf=ptbuf+1
             goto 12
          endif
        else
          lgscan=10
          ptbuf=carlue+1
        endif
        goto 2
      elseif(ch.eq.'*')then
c-----------------------------------------------------------------------
c       *   ou ** => ^ (puissance)
c-----------------------------------------------------------------------
        lgscan = 42
        if(ptbuf+1.le.carlue) then
          if(buf(ptbuf+1:ptbuf+1).eq.'*') then
            ptbuf=ptbuf+1
            lgscan = 94
          endif
        endif
      elseif(ch.eq.'-')then
c-----------------------------------------------------------------------
c       -   ou  -- commentaire
c-----------------------------------------------------------------------
        lgscan = 45
        if(ptbuf+1.le.carlue) then
          if(buf(ptbuf+1:ptbuf+1).eq.'-') then
c           -- debut de commentaire fin de ligne
            ptbuf=carlue+1
            lgscan=10
            goto 2
          endif
        endif
      else
c-----------------------------------------------------------------------
c      teste si c'est un caractere special
c-----------------------------------------------------------------------
cc  ------
cc   \<CR> on saute la character Fin de line (fin instruction)
cc  ------
        if(ch.eq.'\\'.and.carlue.eq.ptbuf) then
          ptbuf=ptbuf+1
          goto 2
        endif
        do 14 i=1,nbspc
         if(ch.eq.specia(i:i))then
          lgscan=valspc(i)
          ident=ch
          lident = 1
          return
         endif
14      continue
c-----------------------------------------------------------------------
c       caractere inconnue
c-----------------------------------------------------------------------
        if(.not.echo) then
         write(string,'(a,i3,a,a,a)')'carlue=',carlue,' ch="',ch,'"'
         call printy(string,ptout)
        endif
        buffer=' '
        buffer(ptbuf:ptbuf)='|'
        call printy('caractere inconnu on le saute',ptout)              #FR
c       call printy('unknown character we skip it',ptout)               #GB
        call printy(buffer(1:carlue),ptout)
        goto 2
      endif
      return
10000 continue
20000 continue
      call printy('##'//buffer(1:carlue),ptout)
      string(1:3)='## '
      string(3+ptold:)=
     +         '^ position de l''erreur'                                #FR
c    +         '^ error position'                                       #GB
      call printy(string,ptout)
      end
