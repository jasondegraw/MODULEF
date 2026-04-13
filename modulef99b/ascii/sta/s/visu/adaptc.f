      subroutine adaptc(ptbut,valmi,valma,val)
      integer ptbut
      real valmi,valma,val
c     adaptation des extremas d'un curseur en fonction de la valeur cliquee
c    en in:
c       ptbut = pointeur sur curseur clique
c       valmi,valma,val = extremas et valeur clique
c    en out:
c       valmi,valma,val = extremas et valeur par defaut
       include 'td2d.ins'
c ======================================================================
      real si,sa

      if(val.ge.valmi+0.9*(valma-valmi))then
        sa=valma
        valma=sa   +(sa-valmi)/2.
        valmi=valma-(sa-valmi)
        call setcur(ptbut,valmi,valma,val)
      elseif(val.le.valmi+0.1*(valma-valmi))then
        si =valmi       
        valmi=si   -(valma-si)/2.
        valma=valmi+(valma-si)
        call setcur(ptbut,valmi,valma,val)
      else
        call valcur(ptbut,val)
      endif
      end
