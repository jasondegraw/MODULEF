      subroutine rxvoid(rflex,token,ptbut,xcm,ycm,x,y,car,texte,ltexte)
      integer rflex,ptbut,ltexte,token
      real xcm,ycm,x,y
      character*1 car
      character*(*) texte
c     en in:
c        rflex  = numero du reflexe a execute
c        token  = token rendu (generalement icode(ptbut) )
c         ptbut = pointeur sur bouton
c       xcm,ycm = coordonnees en cm. du clique
c           x,y = coordonnees relative au bouton clique
c           car = caracter du clique
c        texte  = texte eventuellement entre
c       ltexte  = nombre de caracter du texte 'texte'
c     en out:
c        token  = token rendu (generalement icode(ptbut) )
c        ptbut,xcm,ycm,x,y,texte,ltexte 
c      
c ======================================================================

c     routine bidon ( pas de reflexe)

      end
