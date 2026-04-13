      logical function qnuexp (act,scan,x)
      integer act,scan
      external scan
      integer i,j,k,n,m,s,spins
      parameter (m=512)
      real*8 r(m),x,pi,r8
      parameter (pi=3.141592653589793238462643d0)
      integer type(m),reel,chaine,mark,sins(0:m),blins
      parameter (reel = 1,chaine = 2,mark = 0)
      logical erreur,valid
      integer errmin,errmax
      parameter (errmin=150,errmax=166)
      character*50 cerr(errmin:errmax)
      save r,s,type,erreur,spins,sins,blins

      data s /0/
      data cerr /   'une expression apres (',
     +     'une expression apres +',
     +     'une expression apres -',
     +     'une expression apres *',
     +     'une expression apres /',
     +     'une expression apres ^',
     +     'une ) apres l''expression',
     +     'la ) de la fonction a un argument',
     +     'l''expression de la fonction a 1 argument',
     +     'la ( de la fonction a un argument',
     +     'la ) de la fonction a N arguments',
     +     'l''argument 1 de la fonction a N arguments',
     +     'une , entre deux arguments d''une fonction',
     +     'l''argument m de la fonction a n arguments',
     +     'la ( de la fonction a N arguments)',
     +     'une expression apres =',
     +     'une } de la fin d''un bloc d''instructions'/
      data erreur /.false./
      qnuexp = .true.
      if(act.eq.-1) then
c       print *,' initialisation de qnuexp'
        s = 0
        blins = 0
        sins(blins)=0
        spins = sins(blins)
        erreur = .false.

      elseif(act.lt.100) then
      elseif(act.eq.100) then
c       donne la valeur du sommet de pile
        s = s  - 1
        if(s.ne.spins) then
          print *,' erreur de la pile ',s,'<>',spins
          r(s) = r(s+1)
          x = r(s)
          type(s) = reel
          qnuexp = .false.
          goto 2000
        endif
        if(erreur) then
          x = 0.
          print *,'erreur dans l''expression: sa valeur sera nulle'
        elseif(type(s).eq.reel.and.type(s+1).eq.reel) then
          x = r(s+1)
c          print '(a,i2,a,g24.15e3)','<instruction>(',s,') = ',x
        else
          print *,'erreur on ne rend qu''une valeur reelle',s,type(s)
          x = 0.
        endif
        r(s) = x
        type(s) = reel
        qnuexp = .not.erreur
        erreur = .false.
        s = spins
      elseif(act.lt.120) then
c       operateur unaire
        if(erreur) return
        if(s.le.0) goto 1000
        if(type(s).ne.reel) then
         if(type(s).ne.mark.or.act.lt.115) then
           print *,' erreur qnuexp: type incorrect ',type(s),'<>',reel
         goto 2000
         endif
        endif
c        print *,' operateur unaire reel:',act,' r(',s,')=',r(s),s
        goto (101,102,103,104,105,106,107,108,109
     +   ,110,111,112,113,114,115,116,117,118,119 ) act-100
        goto 3000
101     continue
        r(s)=-r(s)
        return
102     continue
        r(s)=sin(r(s))
        return
103     continue
        r(s)=cos(r(s))
        return
104     continue
        r(s)=tan(r(s))
        return
105     continue
        r(s)=atan(r(s))
        return
106     continue
        r(s)=exp(r(s))
        return
107     continue
        if(r(s).le.0) then
         print *,'erreur qnuexp: log (', r(s),' < 0 )'
         goto 2000
        endif
        r(s)=log(r(s))
        return
108     continue
        if(r(s).lt.0) then
         print *,'erreur qnuexp: log10 (', r(s),' < 0 )'
         goto 2000
        endif
        r(s)=log10(r(s))
        return
109     continue
        if(r(s).lt.0) then
         print *,'erreur qnuexp: srqt (', r(s),' < 0 )'
         goto 2000
        endif
        r(s)=sqrt(r(s))
        return
110     continue
        r(s)=abs(r(s))
        return
111     continue
        r(s)=int(r(s))
        return
112     continue
        r(s)=nint(r(s))
        return
113     continue
        if(r(s).lt.-1.or.r(s).gt.1) then
         print *,'erreur qnuexp: asin ( -1 <', r(s),' < 1 )'
         goto 2000
        endif
        r(s)=asin(r(s))
        return
114     continue
        if(r(s).lt.-1.or.r(s).gt.1) then
         print *,'erreur qnuexp: acos ( -1 <', r(s),' < 1 )'
         goto 2000
        endif
        r(s)=acos(r(s))
        return
115     continue
c       max
        r8 = -1.d+308
        do 11510 i=s,1,-1
          if(type(i).eq.mark) then
            s = i
            r(s) = r8
            type(s) = reel
            return
          elseif(type(i).eq.reel) then
            r8 = max(r8,r(i))
          else
           print *,'max: mauvais type d''argument ',i-s,',type=',type(i)
          endif
11510   continue
        print *,'max pb nombre d''argument ',s
        s = 0
        goto 2000
116     continue
c       min
        r8 = 1.d+308
        do 11610 i=s,1,-1
          if(type(i).eq.mark) then
            s = i
            r(s) = r8
            type(s) = reel
            return
          elseif(type(i).eq.reel) then
            r8 = min(r8,r(i))
          else
           print *,'min: mauvais type d''argument ',i-s,',type=',type(i)
          endif
11610   continue
        s = 0
        print *,'min pb nombre d''argument ',s
        goto 2000
117     continue
         if(r(s).ne.0) then
          r(s)=1.
         endif
         return
118     continue
         if(r(s).eq.0) then
           r(s) = 1.
         else
           r(s) = 0.
         endif
         return
119     continue
        x = r(s)
        return
      elseif(act.lt.140) then
c       operateur binaire
        if(erreur) return
        s = s - 1
        if(s.le.0) goto 1000
        if( (type(s).ne.reel.and.act.ne.130).or.type(s+1).ne.reel) then
         print *,'erreur qnuexp: type incorrect ',type(s),' ou '
     +          ,type(s+1),' <> ',reel
         goto 2000
        endif
c        print *,' operateur binaire :',act,' r(',s,':+1)=',r(s),r(s+1),
        goto (120,121,122,123,124,125,126,127,128,129
     +       ,130) act-119
        goto 3000
120     continue
        r(s)=r(s)+r(s+1)
        return
121     continue
        r(s)=r(s)-r(s+1)
        return
122     continue
        r(s)=r(s)*r(s+1)
        return
123     continue
        if(r(s+1).eq.0) then
          print *,' erreur division : diviseur nulle '
          goto 2000
        else
          r(s)=r(s)/r(s+1)
        endif
        return
124     continue
        if(r(s+1).eq.nint(r(s+1))) then
          r(s)=r(s)**nint(r(s+1))
        else
          r(s)=r(s)**r(s+1)
        endif
        return
125     continue
        if(abs(r(s))+abs(r(s+1)).eq.0.) then
          r(s) = 0.
        else
          r(s)=atan2(r(s),r(s+1))
        endif
        return
126     continue
        r(s)=sign(r(s),r(s+1))
        return
127     continue
        r(s)=mod(r(s),r(s+1))
        return
128     continue
        if(r(s).lt.r(s+1) ) then
         r(s) = 1
        else
         r(s) = 0
        endif
        return
129     continue
        if(r(s).gt.r(s+1) ) then
         r(s) = 1
        else
         r(s) = 0
        endif
        return
130     continue
        x = r(s+1)
        return
      elseif(act.lt.149) then
c       ajouter en sommet de pile s = s + 1
        if(erreur) return
        s = s + 1
        if(s.gt.m) goto 1000
        type(s) = reel
c        print *,' operateur set :',act
        goto (140,141,142,143,144,145,146) act-139
        goto 3000
140     continue
        r(s) = pi
        return
c       setexp
141     continue
        r(s) = x
        return
142     continue
c       putmrk
        r(s) = x
        type(s) = mark
        return
143     continue
        blins = blins + 1
        spins = s
        if(blins.gt.m) goto 4000
        sins(blins) = s
        if(blins.gt.s) then
         print *,'erreur blins > s',blins,s
        endif
        r(s) = 0
        return
144     continue
        r(s) = 1
        return
145     continue
        r(s) = 0
        return
146     continue
        if(s.le.1) goto 1000
        r(s) = r(s-1)
        type(s) = type(s-1)
        return
      elseif(act.lt.150) then
        blins = blins - 1
        if(blins.le.0) then
          i=scan(2,'qnuexp: erreur block instruction',0,0.d0)
          spins = 1
        endif
        spins = sins(blins)
        return
      elseif(act.lt.200) then
        erreur =.true.
        qnuexp = .false.
       if(act.ge.errmin.and.act.le.errmax) then
         i=scan(2,'erreur expression:on attendait '//cerr(act),act,0.d0)
       else
         i=scan(2,'erreur expression numero: ',act,0.d0)
       endif
      endif
      return
c     erreur
1000  continue
      i=scan(2,' erreur calcul des expressions :pile = ',s,0.d0)
      print *,' 0 < pointeur pile = ',s,'<',m+1,' act =',act
      return
2000  continue
      erreur = .true.
      i=scan(2,' erreur calcul des expressions :action = ',act,0.d0)
      return
3000  continue
      i=scan(2,' erreur calcul des expressions :pile = ',s,0.d0)
      print *,' action inconnue ',act
      stop 'erreur qnuexp'
4000  continue
      i=scan(2,'debordement de la pile des blocks instruction '
     +       ,blins,0.d0)
      stop 'fatal erreur qnuexp'
      end
