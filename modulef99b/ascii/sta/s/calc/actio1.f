      logical function actio1 (act,type,ident,lident,x,scan)
      integer act,lident,type,scan
      character *256 ident
      external scan

      integer   readtp,gettop,puttop,wait,aller
      parameter (readtp = 119, gettop = 130, puttop = 141)
      parameter (wait = -2**30,aller=1000)
      external qnuexp
      logical  qnuexp
c--------------------------------------
      real*8 x
      logical imprime
      save imprime
      actio1 = .true.
      goto (1,2,3) act
        if(act.gt.0)  then
          print*, 'actio1: erreur appel action pb grammaire act=',act
          stop
        endif
        imprime = .true.
      return
1     continue
      if(imprime) then
          actio1 = qnuexp(gettop,scan,x)
         print *,x
      endif
      return
2     continue
        imprime = .false.
      return
3     continue
        imprime = .true.
      end  
