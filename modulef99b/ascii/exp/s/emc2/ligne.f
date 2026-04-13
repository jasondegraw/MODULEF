      integer function ligne(adress,ptcomp,adres2)
 
      integer adress,ptcomp,adres2
c
c     elle link les elements de la bd dans une liste de tete ligne
c     de facon a ce que l'on parcourt les elements depuis celui
c     d'adresse adress jusqu'a celui d'adresse adres2. et cela en
c     tournant dans le sens de la composante
c     dans le cas de fissure:
c     les adresses sont >0 si on considere l'element a gauche
c                       <0 si on considere l'element a droite
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer  pkcomp
      external pkcomp
 
      integer pt,pttbd,nuextr,cote
c      integer count
 
      ligne=nil
c     verification que adres2 est bien dans ptcomp
      if(   compos(gauche,adres2).eq.nil
     + .and.compos(droit,adres2) .eq.nil)then
        call scrtch('LIGNE:ERREUR:LA 2IEME EXTREMITEE N''APPARTIENT'
     +           // ' A AUCUNE COMPOSANTE')
       return
      elseif(ptcomp.ne.compos(gauche,adres2)
     +  .and.ptcomp.ne.compos(droit,adres2))then
        call scrtch('LIGNE:ERREUR:LA 2IEME EXTREMITEE N''APPARTIENT'
     +           // ' PAS A LA MEME COMPOSANTE')
       return
      endif
c     chainage des arc et des segments et des splines dans la liste lign
      nuextr=cdr(car(ptcomp))
      pttbd=car(car(ptcomp))
      if(nuextr.ne.droit.and.nuextr.ne.gauche)then
        call scrtch('ligne: ERREUR dans chainage composante???...')
        return
      endif
c     recherche de adress
3     continue
      pt=conx(nuextr,pttbd)
      nuextr=cnx(nuextr,pttbd)
      pttbd=pt
      cote=nuextr
      if(pttbd.ne.adress)then
        goto 3
      else
c       on met en tete l'element adress
        if(fissur(pttbd))then
          if(cote.eq.gauche)then
            ligne=appenx(ligne,cons(pttbd,nil))
          else
            ligne=appenx(ligne,cons(-pttbd,nil))
          endif
        else
          ligne=appenx(ligne,cons(pttbd,nil))
        endif
c        count=1
      endif
 
c     on suit les chainages conx a partir de adress
c     jusqu"a ce que l'on retrouve adres2
2     continue
      pt=conx(nuextr,pttbd)
      nuextr=cnx(nuextr,pttbd)
      pttbd=pt
      cote=nuextr
c     dans le cas ou adress=adres2 on ne veut pas mettre adress 2 fois
      if(pttbd.ne.adress)then
c       on met l'element en fin de liste ligne
        if(fissur(pttbd))then
          if(cote.eq.gauche)then
            ligne=appenx(ligne,cons(pttbd,nil))
          else
            ligne=appenx(ligne,cons(-pttbd,nil))
          endif
        else
          ligne=appenx(ligne,cons(pttbd,nil))
        endif
c        count=count+1
      endif
      if(pttbd.ne.adres2)then
        goto 2
      endif
c      print*,'ligne: nombre d''elements=',count
      return
      end
