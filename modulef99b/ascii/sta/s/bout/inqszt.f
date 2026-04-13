      subroutine inqszt(ptbut,siz)
      integer ptbut
      real siz
c     retourne taille du texte du bouton ptbut
       include 'boutons.ins'
c ======================================================================
      siz=siztxt(ptbut)
      end  
