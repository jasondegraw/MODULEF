      logical function genact (act,type,ident,lident,x,action,scan)
      save
      external action,scan
      logical action
      integer scan
      integer act,lident,type,typep
      integer lcode,lreal,lchaine,inst,nbvar
      character *(*) ident
      logical execod,exec,gener,qnuexp,debug
      integer mxinst,mxvar,mxlab,mxstk
      parameter (mxinst=32000,mxvar=1000,mxlab=500,mxstk=100)
      integer sinst(0:mxstk),slab(0:mxstk),svar(0:mxstk),stk
      character*12 nomvar(mxvar)
      real*8 valvar(mxvar),s2,xscan,x
      integer code(mxinst)
      integer i,lcodol,instol
c     les action de qnuexp
c----------------------------
      integer   readtp,gettop,puttop,wait,aller
      parameter (readtp = 119, gettop = 130, puttop = 141)
      parameter (wait = -2**30,aller=1000)
c--------------------------------------
      character*32 cerr(2001:2013)
      data cerr / 'then',' else ou endif ',' endwhile ou util '
     +            ,' until ',' do ',' = apres la variable du do'
     +            ,' la variable du do ',' une virgule ',' enddo '
     +            ,' ; apres une instruction ',' une instruction '
     +            ,' ; apres le end '
     +            ,' id ou une string apres include '/
c-----------------------------------------------------------------------
      genact = .true.
      if(act.eq.-1) then
        lcode = 0
        inst = 1
        debug = .false.
      endif
      lcodol = lcode
      if (act.ge.2000) then
       if(act.ge.2001.and.act.le.2013) then
          i = scan(2,'il manque : '//cerr(act),act,0.d0)
       else
         if(act.eq.8998) then
           call lgdump(code,lcode,1)
         elseif(act.eq.8997) then
           call lgdump(code,lcode,2)
         elseif(act.eq.8996) then
           i=scan(5,' ',0,0.d0)
         elseif(act.eq.8995) then
           debug = .not.debug
         elseif(act.eq.8994) then
           i=scan(6,' ',0,0.d0)
         else
           i = scan(2,' erreur de syntaxe ',act,0.d0)
         endif
       endif
       return
      endif
      if(debug) print *,'action:',act,' type=',type,' x =',x
     +          ,'''',(ident(i:i),i=1,lident),''''
      call gencod (code,lcode,mxinst,act,type,ident,lident,x,scan)
      genact =  execod (code,lcode,inst,action,scan)
      genact = .true.
      end
