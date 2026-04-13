      logical function execod (code,lcode,inst,action,scan)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      external action,scan
      logical action
      integer scan
      integer lcode,code(lcode),inst
c--------
      integer mxvar
      parameter (mxvar=1000)
      real*8 valvar(mxvar)
      logical setvar(mxvar)
c---------------------------
c-------- pour coder un real*8 dans 2 entier ------
      real*8 xi
      integer ix(2)
      equivalence (xi,ix)
c----------------------------
c----------------------------
c     les action de qnuexp
c----------------------------
      external qnuexp
      logical  qnuexp

      integer   readtp,gettop,puttop,wait,aller
      parameter (readtp = 119, gettop = 130, puttop = 141)
      parameter (wait = -2**30,aller=1000)
c--------------------------------------
      integer i
      real*8 s2
c-------------------------------------
c  les variables remanentes et locales
c--------------------------------------
      real*8 x
      character*256 ident
      integer lident,type
      save x,ident,type,lident
      data x,type,lident,ident /0.d0,0,0,' '/
c-------------- execution du code ----------------
c---------------------------------------------------
10    continue
      if(inst.gt.lcode) return
c        print *,'                                      action=',
c     +          code(inst),',instrution=',inst,',code=',lcode
        goto (1000,1001,1002,1003,1004,1005,1006,1007,1008,1009
     +       ,1010                   )code(inst)-999
        if(code(inst).eq.1999) stop 'stop lg'
        if(code(inst).ge.100.and.code(inst).lt.200) then
          execod = qnuexp(code(inst),scan,x)
        else
          execod =  action (code(inst),type,ident,lident,x,scan)
          if(code(inst).eq.-1) then
            execod = qnuexp(code(inst),scan,x)
            do 101 i=1,mxvar
             setvar(i)=.false.
101        continue
          endif
        endif
        goto 9999
1000    continue
c        goto

         if(code(inst+1).eq.wait)  return
         inst = code(inst+1)
         goto 10
1001    continue
c        print *,exp
         execod = qnuexp(gettop,scan,x)
         if (x.lt.2**30 .and.x.gt.-2**30) then
          i = nint(x)
         else
          i = 0
         endif
         if(dble(i).eq.x) then
           print '(1x,i14,$)',i
         elseif(x.lt.1000.0 .and.x.gt.-1000.0) then
           print '(1x,f14.9,$)',x
         else
           print '(1x,g14.5E3,$)',x
         endif
         goto 9999
1002    continue
         if(lident.gt.0) then
           print '(1x,a,$)',ident(1:lident)
         endif
        goto 9999
1003    continue
          print '()'
        goto 9999
1004    continue
c         puttype
          inst = inst + 1
          type = code(inst)
        goto 9999
1005    continue
c        print *,'putnombre',x
           inst = inst + 1
           ix(1) = code(inst)
           inst = inst + 1
           ix(2) = code(inst)
           execod = qnuexp(puttop,scan,xi)
        goto 9999
1006    continue
          inst  = inst + 1
          x = code(inst)
c          print *,' putvar ',ident(1:lident),code(inst)
          execod = qnuexp(puttop,scan,x)
        goto 9999
1007    continue
c       putstring
        inst  = inst + 1
        lident = code(inst)
        do 10071 i=1,lident
          inst  = inst + 1
          ident(i:i)=char(code(inst))
10071   continue
        goto 9999
1008    continue
          execod=qnuexp (gettop,scan,x)
          execod=qnuexp (readtp,scan,s2)
c          print *,' setvar ',nint(s2)
          i = nint(s2)
c          if(nomvar(i).ne.' ') then
            valvar(i) = x
            setvar(i) = execod
c            print *,nomvar(i),' = ',x
c          endif
        goto 9999
1009    continue
          execod=qnuexp (gettop,scan,x)
c          print *,'getval',nint(x)
          if(setvar(nint(x))) then
            x = valvar(nint(x))
          else
            print *,'erreur: la variable ',nint(x)
     +              ,' n''est pas definie on prend 0'
            x = 0
          endif
          execod=qnuexp (puttop,scan,x)
        goto 9999
1010    continue
c        if
         execod=qnuexp(gettop,scan,x)
         if(x.ne.0) then
           inst = inst + 2
         endif
         goto 9999
c------------ instruction suivante
9999   continue
       inst = inst + 1
       goto 10
      end

