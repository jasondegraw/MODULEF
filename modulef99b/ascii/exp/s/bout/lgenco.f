      subroutine lgenco (code,lcode,lxcode,act,type,ident,lident,x
     +              ,status,ptout)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      integer lcode,lxcode,act,code(lxcode),type,lident,status,ptout
      character *(*) ident
      real*8 x

      integer lgscan
      external lgscan
      save
      integer lgfind,nbvar
      integer mxvar,mxlab,mxstk,mxstkl
      parameter (mxvar=1000,mxlab=500,mxstk=100,mxstkl=20)
      integer  svar(0:mxstk)
     +         ,plab(mxstkl)
     +         ,wlab(mxstkl),wlab1(0:mxstkl)
     +        ,numlab(mxlab),dovar(3,mxstkl)
      integer splab,swlab,nblab
      character*12 nomvar(mxvar),labcur,nomlab(mxlab)
      integer i,j
c-------- pour coder un real*8 dans 2 entier ------
      real*8 xi
      integer ix(2)
      equivalence (xi,ix)
c----------------------------
c     aller = goto
c----------------------------
      integer   wait,aller
      parameter (wait = -2**30,aller=1000)
c
      integer ldoif,ldonx
      parameter (ldoif = 36,ldonx=11)
      integer codoif(1:ldoif),codonx(1:ldonx)
c      do i=deb,fin
c------- dovar ( 1,swlab) = adress de step
c        dovar ( 2,swlab) = adress de fin
c        dovar ( 3,swlab) = adress de i
c--------
c      (step gt {} and findo ge i) or (step lt {} and  findo le i)
      data codoif /                     1006,           1,        1009,
     +         145,         129,         117,        1006,           2,
     +        1009,        1006,           3,        1009,         128,
     +         118,         117,         122,         117,        1006,
     +           1,        1009,         145,         128,         117,
     +        1006,           2,        1009,        1006,           3,
     +        1009,         129,         118,         117,         122,
     +         117,         120,         117       /
c     i = i + step
      data codonx /                     1006,           3,        1006,
     +           3,        1009,        1006,           1,        1009,
     +         120,        1008,         130/
 
c------------------------------------------------------
c------------------------- inite ----------------------
      if(act.eq.-1) then
        lcode = 0
        nbvar = 0
        nblab = 0
        splab = 0
        swlab = 0
      elseif(act.eq.-2) then
        lcode = 0
        nblab = 0
        splab = 0
        swlab = 0
      endif
c----------------------- generation ----------------------
      lcode = lcode + 1
      code(lcode) = act
      goto (1000,1001,1002,1003,1004,1005,1006,1007,1008,1009
     +     ,1010,1011,1012,1013,1014,1015,1016,1017,1018,1019
     +     ,1020,1021,1022,1023,1024
     +       ) code(lcode)-999
        return
1000    continue
c        goto (aller)
         labcur = ident
         i = lgfind(labcur,nomlab,nblab,mxlab,ptout)
         if(i.gt.0) then
           lcode = lcode + 1
           code(lcode) = abs(numlab(i))
         else
           numlab(-i) = -lcode
           lcode = lcode + 1
c           code(lcode)= lcode+1
c           lcode = lcode + 1
c           code(lcode) = aller
c           lcode = lcode + 1
           code(lcode)= wait
         endif
        return
1001    continue
        return
1002    continue
        return
1003    continue
        return
1004    continue
c       puttype
          lcode = lcode + 1
          code(lcode)   = type
        return
1005    continue
           xi = x
           lcode = lcode + 1
           code(lcode) = ix(1)
           lcode = lcode + 1
           code(lcode) = ix(2)
        return
1006    continue
           lcode = lcode + 1
           code(lcode) = abs(lgfind(ident(1:lident),nomvar,nbvar,mxvar
     +                      ,ptout))
        return
1007    continue
c       putstring
        lcode = lcode + 1
         code(lcode) = lident
         do 10071 i = 1,lident
           lcode = lcode + 1
           code(lcode) = ichar(ident(i:i))
10071    continue
        return
1008    continue
        return
1009    continue
        return
1010    continue
c        if
         lcode = lcode + 1
         code (lcode) = aller
         lcode = lcode + 1
         code(lcode) = wait
         splab = splab + 1
         plab(splab)= lcode
         lcode = lcode
        return
1011    continue
c        else
         code(plab(splab)) = lcode + 2
         splab = splab - 1
         code(lcode) = aller
         lcode = lcode + 1
         code(lcode) =  wait
         splab = splab + 1
         plab(splab)= lcode
        return
1012    continue
c        endif
         code(plab(splab)) = lcode
         lcode = lcode - 1
         splab = splab - 1
         return
1013    continue
c         puttoplabel
         swlab = swlab + 1
         wlab(swlab) = lcode
         lcode = lcode - 1
         return
1014    continue
c        resettoplabel
        lcode = lcode - 1
        swlab = swlab - 1
        return
1015    continue
c       setbotlabel
        lcode = lcode - 1
        wlab1(swlab) = lcode-1
        return
1016    continue
        x= 0
1017    continue
c       gototop
        i = nint(x)
        if(i.ge.0.and.i.lt.swlab) then
          code(lcode)=aller
          lcode = lcode + 1
          code(lcode)=wlab(swlab-i)
        else
          i=lgscan(2,'erreur exit, on le supprime',i,0.d0,' ',status
     +       ,ptout)
          lcode = lcode - 1
          return
        endif
        return
1018    continue
        x= 0
1019    continue
c       gotoend
        i = nint(x)
        if(i.ge.0.and.i.lt.swlab) then
          code(lcode)=aller
          lcode = lcode + 1
          code(lcode)=wlab1(swlab-i)
        else
          i=lgscan(2,'erreur next, on le supprime',swlab-i,0.d0
     +                       ,' ',status,ptout)
          lcode = lcode - 1
          return
        endif
        return
c------------------------------------------
1020    continue
c        label
         labcur = ident
         i=lgfind(labcur,nomlab,nblab,mxlab,ptout)
         numlab(abs(i))=lcode
         if(i.gt.0) then
           if(numlab(i).lt.0) then
             code(-numlab(i)+1)=lcode
           else
             i=lgscan(2,'erreur le label '//labcur//
     +      ' est deja definit;on le redefinit',0,0.d0,' ',status,ptout)
           endif
         endif
         lcode = lcode - 1
        return
c------------------------------------------
1021    continue
c       initdo
c
c       attention: il faut mettre swlab+1
c          car on na pas encore fait l'action puttoplabel
c
        dovar(3,swlab+1)=abs(lgfind(ident(1:lident),nomvar,nbvar,mxvar
     +           ,ptout))
        dovar(2,swlab+1)=abs(lgfind(' ',nomvar,nbvar,mxvar,ptout))
        dovar(1,swlab+1)=abs(lgfind(' ',nomvar,nbvar,mxvar,ptout))
        lcode = lcode - 1
        do 10211 i=1,3
           lcode = lcode + 1
           code(lcode) = 1006
           lcode = lcode + 1
           code(lcode) = dovar(i,swlab+1)
10211   continue
        return
c------------------------------------------
1022    continue
c       doif
        lcode = lcode -1
        j = 0
        do 10221 i=1,ldoif
         lcode = lcode + 1
         if(j.eq.1006) then
           code(lcode) = dovar(codoif(i),swlab)
         else
           code(lcode) = codoif(i)
         endif
         j = code(lcode)
10221   continue
        return
1023    continue
c        donext
        lcode = lcode -1
        j = 0
        do 10231 i=1,ldonx
         lcode = lcode + 1
         if(j.eq.1006) then
           code(lcode) = dovar(codonx(i),swlab)
         else
           code(lcode) = codonx(i)
         endif
         j = code(lcode)
10231   continue
        return
1024    continue
c       include
        i = lgscan (4,ident(1:lident),lident,x,' ',status,ptout)
        lcode = lcode - 1
        return
      end
