      logical function lglibn(buf,ptbuf,carlue,rval,typval)
c-----------------------------------------------------------------------
c     retourne .true. si on l'entite syntaxique courante est un nombre
c     et le nombre est retourne dans rval
c-----------------------------------------------------------------------
c    si buf(ptbuf:) est
c    '.abc.........' => .fasle et ptbuf et rval sont inchanges
c    '.123.........' => .true. et ptbuf = ptbuf + 3 , rval = .123d0
c    '12.456e+5a...' => .true. et ptbuf = ptbuf + 8 , rval = .12456d+7
c    en sortie:
c       ptbuf pointe sur le dernier character du nombre
c     typeval = 0 => entier
c     typeval = 1 => reel
c-----------------------------------------------------------------------
c     programmeur f.hecht inria.
c-----------------------------------------------------------------------
      character c*1,buf*(*)
c     ptbuf
      integer ptbuf,carlue
c
      integer signex,exp,mxexp,n,k,i,ptb1,ptb2,typval
      double precision x,d,rval
      parameter(mxexp=300)
c
      lglibn=.false.
      n=0
      x=0.d0
      exp=0
      k=1
      signex=1
c     entier
      typval = 0
      ptb1 = ptbuf
100   continue
      c = buf(ptb1:ptb1)
      if(lge(c,'0').and.lle(c,'9')) then
        lglibn=.true.
        i=ichar(c)-ichar('0')
        goto (1,2,3,4) k
1       continue
         n=n+1
         x=10*x+i
        goto 10
2       continue
         d=d/10.d0
         x = x + d*i
        goto 10
3       continue
         typval = 1
         k=4
4       continue
         exp = 10*exp+i
        goto 10
10      continue
      elseif(c.eq.'.'.and.k.le.1) then
        typval = 1
        d=1.d0
        k=2
      else
        if (lglibn) then
          if(k.le.2
     +       .and.(c.eq.'E'.or.c.eq.'D'.or.c.eq.'e'.or.c.eq.'d')) then
            k = 3
            ptb2=ptb1
          elseif (c.eq.'-'.and.k.eq.3) then
            signex= -signex
          elseif (c.eq.'+'.and.k.eq.3) then
            signex=  signex
          else
            goto 200
          endif
        else
          goto 200
        endif
      endif
      ptb1=ptb1+1
      if(ptb1.le.carlue) goto 100
200   continue
      if(lglibn) then
        if(k.eq.3) then
          ptbuf=ptb2 - 1
        else
          ptbuf=ptb1 -1
        endif
c       on empile le nombre dans la pile des expressions
        rval= x *  10.d0 ** min(signex*exp,mxexp-n)
      endif
      end
