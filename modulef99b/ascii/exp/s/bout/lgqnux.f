      logical function lgqnux (act,x,status,ptout)
      integer act,status,ptout
      real*8 x

      integer i,j,k,n,m,s,spins
      parameter (m=512)
      real*8 r(m),pi,r8
      parameter (pi=3.141592653589793238462643d0)
      integer lgscan,type(m),reel,chaine,mark,sins(0:m),blins
      parameter (reel = 1,chaine = 2,mark = 0)
      logical erreur,valid
      integer errmin,errmax
      parameter (errmin=150,errmax=166)
      character*50 cerr(errmin:errmax)
      character*255 string
      save r,s,type,erreur,spins,sins,blins
      

      data s /0/
      data cerr /
     +     'une expression apres (',                                    #FR
     +     'une expression apres +',                                    #FR
     +     'une expression apres -',                                    #FR
     +     'une expression apres *',                                    #FR
     +     'une expression apres /',                                    #FR
     +     'une expression apres ^',                                    #FR
     +     'une ) apres l''expression',                                 #FR
     +     'la ) de la fonction a un argument',                         #FR
     +     'l''expression de la fonction a 1 argument',                 #FR
     +     'la ( de la fonction a un argument',                         #FR
     +     'la ) de la fonction a N arguments',                         #FR
     +     'l''argument 1 de la fonction a N arguments',                #FR
     +     'une , entre deux arguments d''une fonction',                #FR
     +     'l''argument m de la fonction a n arguments',                #FR
     +     'la ( de la fonction a N arguments)',                        #FR
     +     'une expression apres =',                                    #FR
     +     'une } de la fin d''un bloc d''instructions'/                #FR
c    +     'a expression after (',                                      #GB
c    +     'a expression after +',                                      #GB
c    +     'a expression after -',                                      #GB
c    +     'a expression after *',                                      #GB
c    +     'a expression after /',                                      #GB
c    +     'a expression after ^',                                      #GB
c    +     'a ) after the expression',                                  #GB
c    +     'the ) of the fonction with one argument',                   #GB
c    +     'the expression of the fonction with 1 argument',            #GB
c    +     'the ( of the fonction with one argument',                   #GB
c    +     'the ) of the fonction with N arguments',                    #GB
c    +     'the argument 1 of the fonction with N arguments',           #GB
c    +     'a , between two arguments of a fonction',                   #GB
c    +     'the argument m of the fonction with n arguments',           #GB
c    +     'the ( of the fonction with N arguments)',                   #GB
c    +     'a expression after =',                                      #GB
c    +     'a } of the end of a instructions block'/                    #GB
      data erreur /.false./

      lgqnux = .true.
      if(act.lt.0) then
c       print *,' initialisation de lgqnux',act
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
          write(string,'(a,i3,a,i3)')
     +        ' erreur de la pile '                                     #FR
c    +        ' error in the stack '                                    #GB
     +        ,s,'<>',spins
          call printy(string,ptout)
          r(s) = r(s+1)
          x = r(s)
          type(s) = reel
          lgqnux = .false.
          goto 2000
        endif
        if(erreur) then
          x = 0.
          call printy('erreur dans l''expression: sa valeur sera nulle' #FR
c         call printy('error in expression: it value will be nul'       #GB
     +                ,ptout)
        elseif(type(s).eq.reel.and.type(s+1).eq.reel) then
          x = r(s+1)
c          print '(a,i2,a,g24.15E3)','<instruction>(',s,') = ',x
        else
          write(string,'(a,g16.5,i3)')
     +     'erreur on ne rend qu''une valeur reelle'                    #FR
c    +     'error we only send back a real value'                       #GB
     +     ,s,type(s)
          call printy(string,ptout)
          x = 0.
        endif
        r(s) = x
        type(s) = reel
        lgqnux = .not.erreur
        erreur = .false.
        s = spins
      elseif(act.lt.120) then
c       operateur unaire
        if(erreur) return
        if(s.le.0) goto 1000
        if(type(s).ne.reel) then
         if(type(s).ne.mark.or.act.lt.115) then
           write(string,'(a,i3,a,g16.5)')
     +       ' erreur lgqnux: type incorrect '                          #FR
c    +       ' error lgqnux: incorrect type '                           #GB
     +       ,type(s),'<>',reel
         call printy(string,ptout)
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
         write(string,'(a,g16.5,a)')'error lgqnux: log (', r(s),' < 0)'
         call printy(string,ptout)
         goto 2000
        endif
        r(s)=log(r(s))
        return
108     continue
        if(r(s).lt.0) then
         write(string,'(a,g16.5,a)')
     +     'error lgqnux: log10 (', r(s),' < 0)'
         call printy(string,ptout)
         goto 2000
        endif
        r(s)=log10(r(s))
        return
109     continue
        if(r(s).lt.0) then
         write(string,'(a,g16.5,a)')'error lgqnux: srqt (', r(s),' <0)'
         call printy(string,ptout)
         goto 2000
        endif
        r(s)=sqrt(r(s))
        return
110     continue
        r(s)=abs(r(s))
        return
111     continue
        r(s)=aint(r(s))
        return
112     continue
        r(s)=anint(r(s))
        return
113     continue
        if(r(s).lt.-1.or.r(s).gt.1) then
         write(string,'(a,g16.8,a)')
     +     'error lgqnux: asin ( -1 <', r(s),' < 1 )'
         call printy(string,ptout)
         goto 2000
        endif
        r(s)=asin(r(s))
        return
114     continue
        if(r(s).lt.-1.or.r(s).gt.1) then
         write(string,'(a,g16.5,a)')
     +     'error lgqnux: acos ( -1 <', r(s),' < 1 )'
         call printy(string,ptout)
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
           write(string,'(a,i5,a,i4)') 
     +       'max: mauvais type d''argument '                           #FR
c    +       'max: wrong argument type '                                #GB
     +       ,i-s,',type=',type(i)
           call printy(string,ptout)
          endif
11510   continue
        write(string,'(a,i4)')
     +       'max: probleme avec le nombre d''argument '                #FR
c    +       'max: wrong arguments number '                             #GB
     +       ,s
        call printy(string,ptout)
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
           write(string,'(a,i4,a,i3)') 
     +         'min: mauvais type d''argument '                         #FR
c    +         'min: wrong argument type '                              #GB
     +         ,i-s,',type=',type(i)
           call printy(string,ptout)
          endif
11610   continue
        s = 0
        call printy('min: probleme avec le nombre d''arguments=0'       #FR
c       call printy('min: wrong arguments number: =0'                   #GB
     +        ,ptout)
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
          write(string,'(a,i4,a,i4,a,g16.5)')
     +         'erreur lgqnux: type incorrect ',type(s),' ou '          #FR
c    +         'error lgqnux: wrong type ',type(s),' with '             #GB
     +          ,type(s+1),' <> ',reel
         call printy(string,ptout)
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
          call printy(' erreur division : diviseur nulle ',ptout)       #FR
c         call printy(' error divide by zero',ptout)                    #GB
          goto 2000
        else
          r(s)=r(s)/r(s+1)
        endif
        return
124     continue
        if(r(s).le.0.d00)then
          call printy(' erreur exponentielle : operande <=0 ',ptout)    #FR
c         call printy(' error exponential  : operande <=0 ',ptout)      #GB
          goto 2000
        endif
        if((log10(r(s))+1.)*abs(r(s+1)).gt.300.)then
          call printy(
     +         ' erreur exponentielle : |exposant| trop grand '         #FR
c    +         ' erreur exponential : |exponant| trop big '             #GB
     +         ,ptout)
          goto 2000
        endif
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
          write(string,'(a,i4,i4)')'error blins > s',blins,s
          call printy(string,ptout)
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
          i=lgscan(2,'lgqnux: error instructions block',0,0.d0
     +                            ,' ',status,ptout)
          spins = 1
        endif
        spins = sins(blins)
        return
      elseif(act.lt.200) then
        erreur =.true.
        lgqnux = .false.
       if(act.ge.errmin.and.act.le.errmax) then
         i=lgscan(2,
     +        'erreur expression:on attendait '                         #FR
c    +        'error expression: we expected '                          #GB
     +        //cerr(act),act,0.d0,' ',status,ptout)
       else
         i=lgscan(2,
     +       'erreur expression numero: '                               #FR
c    +       'error expression number: '                                #GB
     +       ,act,0.d0,' ',status,ptout)
       endif
      endif
      return
c     erreur
1000  continue
      i=lgscan(2,
     +      ' erreur calcul des expressions :pile = '                   #FR
c    +      ' error during expressions evaluation: stack = '            #GB
     +      ,s,0.d0,' ',status,ptout)
      write(string,'(a,i4,a,i4,a,i4)')
     +   ' 0 < pointer pile = ',s,'<',m+1,' act =',act
      call printy(string,ptout)
      return
2000  continue
      erreur = .true.
      i=lgscan(2,
     +       ' erreur calcul des expressions :action = '                #FR
c    +       ' error during expressions evaluation:action = '           #GB
     +       ,act,0.d0,' ',status,ptout)
      return
3000  continue
      i=lgscan(2,
     +       ' erreur calcul des expressions :pile = '                  #FR
c    +       ' error during expressions evaluation :pile = '            #GB
     +       ,s,0.d0,' ',status,ptout)
      call wchari(act,' action inconnue ')                              #FR
c     call wchari(act,' unknown action ')                               #GB
      stop 'error lgqnux'
4000  continue
      i=lgscan(2,
     +       'debordement de la pile des blocks instruction '           #FR
c    +       'instructions block stack overflow '                       #GB
     +       ,blins,0.d0,' ',status,ptout)
      stop 'fatal error lgqnux'
      end
