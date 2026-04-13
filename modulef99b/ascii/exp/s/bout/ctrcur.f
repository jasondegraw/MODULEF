      subroutine ctrcur(a)
c     elle calcul le centrage pour affiche les valeurs
c     in:
      real a ! angle au quel sera affiche la valeur 
      include 'type_but.ins'
c==========================================================================
      real alpha,da

      alpha=mod(a,2.*pi)
      da=pi/4.
      if(alpha.le.da)then
        call ctrtxt(1.,1.)
      elseif(alpha.le.pi/2.)then
        call ctrtxt(1.,1.)
      elseif(alpha.le.3.*da)then
        call ctrtxt(0.,1.)
      elseif(alpha.le.pi)then
        call ctrtxt(0.,1.)
      elseif(alpha.le.5.*da)then
        call ctrtxt(0.,0.)
      elseif(alpha.le.3.*pi/2.)then
        call ctrtxt(0.,0.)
      elseif(alpha.le.7.*da)then
        call ctrtxt(1.,0.)
      else
        call ctrtxt(1.,0.)
      endif
      end
