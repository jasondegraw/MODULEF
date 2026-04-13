      integer function cou1rf(rf)
c   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c   but : affectation des couleurs pour emc2
c   ---
c   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      integer mxcou
c        mxcou intervient dans: inicol iniiso cou1rf
      parameter(mxcou=20)
c      coulls(1)       fond
c      coulls(2)       pas_fond
c      coulls(3:mxcou) autre couleur
      common/ctabco/coulls(mxcou)
      integer coulls
      integer rf
c
      if ( rf .eq. -1 ) then
c        couleur particuliere (pas couleur du fond)
         cou1rf = coulls(2)
      elseif(rf.eq.-2)then
c        couleur des textes   (pas couleur du fond)
         cou1rf=coulls(2)
      else
c        couleurs des references vont de 3 a mxcou pour les ref -= 0
         cou1rf = coulls(mod(abs(rf),mxcou-2)+2)
      end if
c      print*,'cou1rf: reference=',rf,' cou1rf=',cou1rf
      end
