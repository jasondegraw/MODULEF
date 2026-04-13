      integer function calc_scan(opt,ident,lident,rval)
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
c        scan=600 si eof
c        scan = valeur du mot cle si mot cles
c
c        ident =  chaine de charactere contenant l'entite sytaxique lue
c                 qui est forme de lident caracteres
c
c        rval valeur du nombre courant lue
c
c-----------------------------------------------------------------------
c     programmeur f.hecht inria.
c-----------------------------------------------------------------------

      integer option
      character buf*255,ch*1
c     -- buf contient la chaine de caractere lue
      integer ptbuf,carlue,ptold
c     -- ptbuf

      integer mxetiq
      parameter (mxetiq=20)
      logical echo,fatal,debug
      integer ptetiq,nuetiq(mxetiq),trace,lgneti(mxetiq)

      external lglibn,fouvri
      logical  lglibn
      integer fouvri
c
      integer ptcles
c
      integer i,j,k,l,ptb1,typval,io
c
      integer lecteu,imprim,len
      intrinsic len

      character*50 nomfic,fmt*11,acc*10
      logical op

      save buf,ptbuf,carlue,echo,ptetiq,nuetiq,trace,lgneti,imprim,ptold
      save debug
c
      include 'calc_mots_cles.ins'
      data debug/.false./
c------------ fin des dcl ----------------------------------------------
c
      fatal=.false.
      calc_scan = 0
      option = opt
      if(debug)
     +  print *,'OPTION = ',option,',len(ident)=',len(ident)
     +                  ,' ''',(ident(i:i),i=1,lident),''''
1     continue
      if(option.eq.-1)then
c        print *,' initialisation de calc_scan'
         debug = .false.
         carlue = 0
         ptbuf = 1
         ptetiq = 1
         nuetiq(ptetiq) = 5
         lgneti(ptetiq) = 0
         echo  = .false.
         imprim = 6
         trace = 0
         ident = ' '
         lident = 0
         rval = 0.d0
c        fin de l'initialisation
         return
      elseif(option.eq.2) then
c       print *,ptbuf,carlue,len(ident)
        print *,'###### ',ident,lident,' ######'
        goto 20000
      elseif(option.eq.3) then
c-----------------------------------------------------------------------
c       fin de fichier
c-----------------------------------------------------------------------
        if(ptetiq.le.1) then
          fatal=.true.
          write (imprim, *)'fatal error :fin de fichier sur sdt input'
          goto 20000
        endif
        close (nuetiq(ptetiq))
        ptetiq=ptetiq-1
        carlue = 0
        ptbuf = 1
        if(opt.eq.option) return
      elseif(option.eq.4) then
c----------------------- lire   -------------------
        ptetiq=ptetiq+1
        if(ptetiq.gt.mxetiq) then
          fatal=.true.
          write (imprim,*)'la pile des etiquettes est pleine '
     +       ,',il y a plus de ',mxetiq,' imbrications '
          write (imprim, *)'fatal error libset ',(ident(i:i),i=1,lident)
          goto 10000
        endif
        j=4
        lgneti(ptetiq)=0
        if(ident(1:lident).eq.'*') then
          nuetiq(ptetiq)=nuetiq(1)
        else
          io = fouvri(nuetiq(ptetiq),ident(1:lident),'old',0)
          if(io.ne.0) then
            write (imprim, *)'erreur calc_scan',io
     +                       ,' dans l''open du fichier '
     +                       ,(ident(i:i),i=1,lident)
            ptetiq=ptetiq-1
            write (imprim, *)'on ne fait rien '
            goto 20000
          endif
        endif
        lecteu=nuetiq(ptetiq)
        if(ptbuf+1.le.carlue)
     +      print *,'attention calc_scan: on perd la fin de la ligne'
     +             ,ptbuf,carlue
        ptbuf=carlue
        return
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
2     continue
      ptbuf=ptbuf+1
      if(ptbuf.eq.carlue+1)then
c-----------------------------------------------------------------------
c       new_line = ';' (fin d'instruction)
c       new_line = rien
c-----------------------------------------------------------------------

        calc_scan=59
        ident = ';'
        lident = 1
        return

      elseif(ptbuf.gt.carlue+1)then
c-----------------------------------------------------------------------
c       nouvelle carte
c-----------------------------------------------------------------------
3       continue
        ptbuf=0
        ptold = 0
        lgneti(ptetiq)=lgneti(ptetiq)+1
c        if(nuetiq(ptetiq).eq.nuetiq(1)) print'(a,$)','lg> '
        read(nuetiq(ptetiq),'(a255)',end=1)buf
        do 4 i=255,1,-1
         carlue = i
         if(buf(i:i).ne.' ') goto 5
4       continue
        if(trace.ne.0.and.nuetiq(ptetiq).eq.nuetiq(1))
     +           write (trace,'(a)') ' '
        carlue=0
        goto 3
5       continue
        if(trace.ne.0.and.nuetiq(ptetiq).eq.nuetiq(1))then
c         trace si lecture initial
          write (trace,'(a)') buf(1:carlue)
        endif
        if(echo.or.debug)then
          write(imprim,'(1x,i2,'','',i4,'' :'',a)')ptetiq,lgneti(ptetiq)
     +          ,buf(1:carlue)
        endif
c       si -- en debut de ligne: ligne commentaire
        if(buf(1:2).eq.'--')goto 3
        goto 2
7       continue
      endif
      ch = buf(ptbuf:ptbuf)
      ptb1 = ptbuf
c     print *,ptbuf,' ''',ch,''''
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
          calc_scan=500
        else
           write (imprim,*)
     +     ' erreur calc_scan chaine a cheval sur 2 cartes'
           if(nuetiq(ptetiq).eq.nuetiq(1))then
             write (imprim,*)'  retapez! '
           else
             write (imprim,*)
     +       ' fatal error format libre dans :calc_scan '
             goto 10000
           endif
           ptbuf=carlue+1
           goto 2
        endif
      elseif(lglibn(buf,ptbuf,carlue,rval,typval))then
c-----------------------------------------------------------------------
c        nombre
c-----------------------------------------------------------------------
        calc_scan = 300 + typval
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
         calc_scan = val(i)
         return
11      continue
        calc_scan=400
      elseif(ch.eq.' ')then
c-----------------------------------------------------------------------
c        blancs
c-----------------------------------------------------------------------
       calc_scan = 32
12     continue
        if(ptbuf.lt.carlue)then
          if(buf(ptbuf+1:ptbuf+1).eq.' ')then
             ptbuf=ptbuf+1
             goto 12
          endif
        else
          calc_scan=10
          ptbuf=carlue+1
        endif
        goto 2
      elseif(ch.eq.'*')then
c-----------------------------------------------------------------------
c       *   ou ** => ^ (puissance)
c-----------------------------------------------------------------------
        calc_scan = 42
        if(ptbuf+1.le.carlue) then
          if(buf(ptbuf+1:ptbuf+1).eq.'*') then
            ptbuf=ptbuf+1
            calc_scan = 94
          endif
        endif
      elseif(ch.eq.'-')then
c-----------------------------------------------------------------------
c       -   ou  -- commentaire
c-----------------------------------------------------------------------
        calc_scan = 45
        if(ptbuf+1.le.carlue) then
          if(buf(ptbuf+1:ptbuf+1).eq.'-') then
c           -- debut de commentaire fin de ligne
            ptbuf=carlue+1
            calc_scan=10
            goto 2
          endif
        endif
cw      elseif(ch.eq.'$') then
cwc---------------------------------------------------------------------
cwc       $  commentaire
cwc---------------------------------------------------------------------
cw        do 13 i=ptbuf+1,carlue
cw         if(buf(i:i).eq.'$') then
cw          ptbuf=i
cw          calc_scan = 32
cw          return
cw         endif
cw13      continue
cw        calc_scan = 10
cw        ptbuf = carlue+1
      else
c-----------------------------------------------------------------------
c      teste si c'est un caractere special
c-----------------------------------------------------------------------
        do 14 i=1,nbspc
         if(ch.eq.specia(i:i))then
          calc_scan=valspc(i)
          ident=ch
          lident = 1
          return
         endif
14      continue
c-----------------------------------------------------------------------
c       caractere inconnue
c-----------------------------------------------------------------------
        if(.not.echo) then
         write(imprim,'(1x,i2,'','',i4,'' :'',a)')ptetiq,lgneti(ptetiq)
     +          ,buf(1:carlue)
        endif
        buf=' '
        buf(ptbuf:ptbuf)='|'
        write (imprim,*)'caractere inconnu on le saute'
        write(imprim,'(1x,i2,'','',i4,'' :'',a)')ptetiq,lgneti(ptetiq)
     +        ,buf(1:carlue)
        goto 2
      endif
      return
10000 continue
      write (imprim, *)
     +      'trace back des fichiers ouverts par format libre'
      write (imprim, *)
     +      '------------------------------------------------'
      do 110 i=1,ptetiq

       inquire(nuetiq(i),name=nomfic,iostat = io)
       if(io.ne.0)  nomfic=' '
       write (imprim, *)i,' ligne=',lgneti(i),' numero du fichier ='
     +        ,nuetiq(i),' nom =',nomfic
110       continue
      write (imprim, *)
     +      'fin du trace back des fichiers ouverts'
      write (imprim, *)
     +      '--------------------------------------'
      write (imprim, *)
     +      'liste des autres fichiers ouverts '
      write (imprim, *)
     +      '----------------------------------'
      do 130 i=1,99
       do 120 j=1,ptetiq
        if(nuetiq(j).eq.i) goto 130
120        continue
       nomfic=' '
       inquire (i,opened=op,name=nomfic,form=fmt,access=acc
     +         ,iostat=io)
       if(io.eq.0.and.op) then
         write (imprim,'(1x,i2,3(1x,a))') i,nomfic,fmt,acc
       endif
130       continue
      write (imprim, *)
     +      'fin de la liste des autres fichiers ouverts '
      write (imprim, *)
     +      '-------------------------------------------'
20000 continue
      inquire(nuetiq(ptetiq),name=nomfic,iostat = io)
      if(io.ne.0)  nomfic=' '
      if(nuetiq(ptetiq).eq.nuetiq(1)) nomfic ='-std_input'
      j = max(index(nomfic//' ',' ')-1,1)
      print *,'##',(buf(i:i),i=1,carlue)
      print *,'##',(' ',i=1,ptold-1),'^ position de l''erreur ligne ',
     +  ptetiq,'.',lgneti(ptetiq),' de ',nomfic(1:j)
      if(fatal)                          
     +  stop 'fatal erreur 1 dans calc_scan'
      if(ptetiq.le.0.or.ptetiq.gt.mxetiq)
     +  stop 'fatal erreur 2 dans calc_scan'
      if(nuetiq(ptetiq).ne.nuetiq(1))
     +  stop 'fatal erreur 3 dans calc_scan'
      end
