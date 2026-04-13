      subroutine notaut(vi,va,xi,pas)
c calcul auto graduations
c ( vi, va) intervalle reel
c xi valeur initiale a considerer
c pas : intervalle de graduation
      deltat=abs(va-vi)
      x=log10(deltat)
      if(x.ge.0) then
        ne=x
      else
        ne=x-1
      endif
      xp10=10.**ne
      al=deltat/xp10
      if(al.lt.1.2) then
         pas=.2
      elseif(al.lt.3.) then
         pas=.5
      elseif(al.lt.6.) then
         pas=1.
      else
         pas=2.
      endif
      pas=pas*xp10
c      if(va-vi .gt.0) then
        xx=vi/pas
c      else
c        xx=va/pas
c      endif
      if(xx.ge.0) then
        nn=xx
      else
        nn=xx-1
      endif
      if(vi.gt.va) nn=nn+1
      xi=nn*pas
      pas=sign(pas,va-vi)
      end
