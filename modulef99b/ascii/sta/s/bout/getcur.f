      subroutine getcur(ptbut,valmi,valma,valdef)
      integer ptbut
      real valmi,valma,valdef
c     lit parametres du curseur de type "curs"
c     en in:
c       ptbut = pointeur sur le bouton
c     en out:
c       valmi   = valeur mini du curseur
c       valma   = valeur maxi du curseur
c       valdef  = valeur par defaut du curseur
       include 'boutons.ins'
c ======================================================================

      if(ptbut.le.0)return
      valmi=minmax(1,ptbut)
      valma=minmax(2,ptbut)
      valdef=valgra(ptbut)
      end
