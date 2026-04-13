      integer function  aleato(nbpage)
      integer nbpage
c---------rend un nombre entier aleatoir entre 1 et nbpage > 0
c           on initialise la fonction avec nbpage <0
      real random
      external random
c
      if(nbpage.lt.0) then
        aleato=ifix(random(nbpage)*(nbpage-1)+0.5)+1
      else
        aleato=ifix(random(0)*(nbpage-1)+0.5)+1
      endif
      end
