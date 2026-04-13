      real function verifc(ptcomp)
      integer ptcomp
c
c     verifie si la composante ptcomp est fermee et que
c     les numeros de ref des extremitees des lignes sont les memes)
c     elle retire les elements pendants de la composante (ptcomp)
c
c     elle link les elements de la bd dans le tableau link
c     de facon a ce que l'on parcourt les elements dans le sens defini
c     par celui d'adresse ptcomp jusqu'a ce que la composante soit ferme
c       elle renvoie la valeur de la surface de la composante
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      real surfa,surfs,surfsp
      external surfa,surfs,surfsp
 
      integer i,adress,adres2,pt,pttbd,nuextr
 
      verifc=0.
      if(ptcomp.eq.nil)then
        call scrtch('COMPOSANTE VIDE')
        return
      endif
      if(link.ne.nil)then
        call freel(link)
      endif
      adress=caar(ptcomp)
      adres2=adress
c     chainage des arc et des segments et des splines dans la liste link
c     on met en tete l'element adress
      link=cons(adress,nil)
      nuextr=cdar(ptcomp)
      pttbd=adress
c     on suit les chainages conx a partir de adress
c     jusqu"a ce que l'on retrouve adres2
2     continue
 
c       calcule de la surface
        i=pttbd
c       si la composante est a meme a gauche et a droite alors on saute
c       l'element de bd (interieur vide)
        if(compos(gauche,i).ne.compos(droit,i)) then
          if(nuextr.eq.droit)then
c            print*,'verifc:composante droite'
            if(bd(0,i).eq.segmen)then
              verifc=verifc-surfs(bd(1,i),bd(2,i),bd(3,i),bd(4,i))
            elseif(bd(0,i).eq.arc)then
              verifc=verifc-surfa(bd(1,i),bd(2,i),bd(3,i),bd(4,i)
     +                           ,bd(5,i),nbnode(i),raison(i))
            else
c             spline
              verifc=verifc-surfsp(i)
            endif
          else
c            print*,'verifc:composante gauche'
            if(bd(0,i).eq.segmen)then
              verifc=verifc+surfs(bd(1,i),bd(2,i),bd(3,i),bd(4,i))
            elseif(bd(0,i).eq.arc)then
              verifc=verifc+surfa(bd(1,i),bd(2,i),bd(3,i),bd(4,i)
     +                           ,bd(5,i),nbnode(i),raison(i))
            else
c             spline
              verifc=verifc+surfsp(i)
            endif
          endif
        endif
      pt=conx(nuextr,pttbd)
      nuextr=cnx(nuextr,pttbd)
      pttbd=pt
c     dans le cas ou adress=adres2 on ne veut pas mettre adress 2 fois
      if(pttbd.ne.adress)then
c       on rajoute l"element en queue de la liste
        cdr(last(link))=cons(pttbd,nil)
      endif
      if(pttbd.ne.adres2.or.nuextr.ne.cdar(ptcomp))then
        goto 2
      endif
c      print*,'verifc: surface=',verifc
      end
