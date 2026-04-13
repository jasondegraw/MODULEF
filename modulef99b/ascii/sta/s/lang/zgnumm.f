      logical function zgnumm(buf)
      character*131 buf
c
      include 'zgcommon.ins'
      integer iinfo
      external iinfo 

c     typval entier,reel,double
c
      integer signex,iexp,n,debut,nbdigit
c
c
c
      iexp=0
      rval=0.d00
      signex=1
      nbdigit=1
      typval=entier
      debut=ptbuf
      sizden=0
      zgnumm=.true.

      if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))
     +then
c      <d>
        rval=rval*10.d00+dble(ichar(buf(ptbuf:ptbuf))-ichar('0'))
        ptbuf=ptbuf+1
        if(ptbuf.gt.len(buf))goto 998
c       *<d>
1       continue
        if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))then
          rval=rval*10.d00+dble(ichar(buf(ptbuf:ptbuf))-ichar('0'))
          nbdigit=nbdigit+1
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
          goto 1
        endif
c         ('.' | ")
        if(buf(ptbuf:ptbuf).eq.'.')then
          typval=reel
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
          n=1
c         *<d>
2         continue
          if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))
     +    then
            rval=rval+dble(ichar(buf(ptbuf:ptbuf))-ichar('0'))/10.d00**n
            nbdigit=nbdigit+1
            ptbuf=ptbuf+1
            if(ptbuf.gt.len(buf))goto 998
            n=n+1
            goto 2
          endif
        endif
      elseif(buf(ptbuf:ptbuf).eq.'.')then
c        '.'<d>
          typval=reel
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
          n=1
c         *<d>
3         continue
          if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))
     +    then
            rval=rval+dble(ichar(buf(ptbuf:ptbuf))-ichar('0'))/10.d00**n
            nbdigit=nbdigit+1
            ptbuf=ptbuf+1
            if(ptbuf.gt.len(buf))goto 998
            n=n+1
            goto 3
          endif
      else
c        print*,'c''est pas un nombre'
        zgnumm=.false.
        return
      endif
      if( buf(ptbuf:ptbuf).eq.'e'.or.buf(ptbuf:ptbuf).eq.'E'
     +.or.buf(ptbuf:ptbuf).eq.'d'.or.buf(ptbuf:ptbuf).eq.'D')then
        if(buf(ptbuf:ptbuf).eq.'e'.or.buf(ptbuf:ptbuf).eq.'E')then
          typval=reel
        elseif(buf(ptbuf:ptbuf).eq.'d'.or.buf(ptbuf:ptbuf).eq.'D')then
          typval=double
        endif
c       exposant
        ptbuf=ptbuf+1
        if(ptbuf.gt.len(buf))goto 998
c       <s>= '+' | '-'
        if(buf(ptbuf:ptbuf).eq.'-')then
          signex=-signex
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
        elseif(buf(ptbuf:ptbuf).eq.'+')then
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
        endif
c       <d>
        if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))then
          iexp=iexp*10+(ichar(buf(ptbuf:ptbuf))-ichar('0'))
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
        else
          print*,buf
          ident=' '
          ident(debut:ptbuf)='!'
          print*,ident
          print*,' ERREUR: nombre de syntaxe bizard'
          zgnumm=.false.
          return
        endif
c       *<d>
4       continue
        if(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))then
          iexp=iexp*10+(ichar(buf(ptbuf:ptbuf))-ichar('0'))
          ptbuf=ptbuf+1
          if(ptbuf.gt.len(buf))goto 998
          goto 4
        endif
c       fin de l'exposant
        iexp=min(iexp,300)
        iexp=signex*iexp
        rval=rval*10.d00**iexp
      endif
      ptbuf=ptbuf-1
998   continue
      if(nbdigit.gt.7)typval=double
      if(abs(iexp).gt.37)typval=double
      if(typval.eq.entier)then
        if(rval.lt.iinfo('GRAND'))then
          ival=rval
        else
          typval=double
        endif
      endif
      sizden=ptbuf-debut+1
      ident(1:)=buf(debut:ptbuf)
      end 

