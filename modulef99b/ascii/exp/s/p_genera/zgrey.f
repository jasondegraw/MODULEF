c      zgrey
c      elle permet aux personnes fatiguees d'initialiser une table de
c       couleur en niveaux de gris
c      attention la couleur 0 est le noir.....
c      cette programation n'est pas geniale
c      les personnes dynamiques pouront faire mieux pour leur terminal
c       particulier
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
      subroutine zgrey(rouge,vert,bleu,nbcolo)
      integer nbcolo
      real rouge(0:nbcolo-1),vert(0:nbcolo-1),bleu(0:nbcolo-1)
c   en entree:
c     nbcolo = nombre de couleurs
c   en sortie:
      do 10 i = 0,nbcolo-1
        rouge(i)= float(i)/float(nbcolo-1)
        vert(i)=rouge(i)
        bleu(i)=rouge(i)
10    continue
      rouge(nbcolo-1)=1.
      vert(nbcolo-1)=1.
      bleu(nbcolo-1)=1.
      end
