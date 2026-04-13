      logical function lgexec (code,lcode,inst,action,status,ptout)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      external action
      logical action
      integer lcode,code(lcode),inst,status,ptout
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
c     les action de lgqnux
c----------------------------
      external lgqnux
      logical  lgqnux
 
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
      character*255 ident,string
      integer lident,type
      save x,ident,type,lident
      data x,type,lident,ident /0.D0,0,0,' '/
c-------------- execution du code ----------------
c---------------------------------------------------
10    continue
      if(inst.gt.lcode) return
        goto (1000,1001,1002,1003,1004,1005,1006,1007,1008,1009
     +       ,1010                   )code(inst)-999
        if(code(inst).eq.1999) stop 'stop lg'
        if(code(inst).ge.100.and.code(inst).lt.200) then
          lgexec = lgqnux(code(inst),x,status,ptout)
        else
          lgexec =  action (code(inst),type,ident,lident,x)
          if(code(inst).eq.-1) then
            lgexec = lgqnux(code(inst),x,status ,ptout)
            do 101 i=1,mxvar
             setvar(i)=.false.
101        continue
          elseif(code(inst).eq.-2) then
            lgexec = lgqnux(code(inst),x,status,ptout )
          endif
        endif
        goto 9999
1000    continue
c        goto
 
         if(code(inst+1).eq.wait)  return
         inst = code(inst+1)
         goto 10
1001    continue
         lgexec = lgqnux(gettop,x,status,ptout)
         write(string,'(1x,g14.5E3)') x
         call printy(string,ptout)
         goto 9999
1002    continue
         if(lident.gt.0) then
           call printy(ident(1:lident),ptout)
         endif
        goto 9999
1003    continue
          call printy('()',ptout)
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
           lgexec = lgqnux(puttop,xi,status,ptout)
        goto 9999
1006    continue
          inst  = inst + 1
          x = code(inst)
c          print *,' putvar ',ident(1:lident),code(inst)
          lgexec = lgqnux(puttop,x,status,ptout)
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
          lgexec=lgqnux (gettop,x,status,ptout)
          lgexec=lgqnux (readtp,s2,status,ptout)
          i = nint(s2)
            valvar(i) = x
            setvar(i) = lgexec
        goto 9999
1009    continue
          lgexec=lgqnux (gettop,x,status,ptout)
c          print *,'getval',nint(x)
          if(setvar(nint(x))) then
            x = valvar(nint(x))
          else
            write(string,'(a,i3,a)')
     +       'erreur: la variable ',nint(x)
     +       ,' n''est pas definie on prend 0'
            call printy(string,ptout)
            x = 0
          endif
          lgexec=lgqnux (puttop,x,status,ptout)
        goto 9999
1010    continue
c        if
         lgexec=lgqnux(gettop,x,status,ptout)
         if(x.ne.0) then
           inst = inst + 2
         endif
         goto 9999
c------------ instruction suivante
9999   continue
       inst = inst + 1
       goto 10
      end
