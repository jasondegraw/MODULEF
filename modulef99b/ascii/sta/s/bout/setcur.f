      subroutine setcur(ptbut,valmi,valma,valdef)
      integer ptbut
      real valmi,valma,valdef
c     modification du curseur de type "curs"
c     en in:
c       ptbut = pointeur sur le bouton
c       valmi   = valeur mini du curseur
c       valma   = valeur maxi du curseur
c       valdef  = valeur par defaut du curseur
       include 'boutons.ins'
c ======================================================================

      if(ptbut.le.0)return
      valgra(ptbut)=valdef
      if(valmi.lt.valma)then
        minmax(1,ptbut)=valmi
        minmax(2,ptbut)=valma
      else
        minmax(1,ptbut)=valdef-1.
        minmax(2,ptbut)=valdef+1.
      endif
      call prcur(ptbut)
      call afcur(ptbut)
      end
