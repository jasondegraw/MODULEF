      integer function nxadja(i,extrmi,extrma)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i,extrmi,extrma
c
c     entree:i,extrmi
c     sortie:nxadja,extrma
c     nxadja= adresse dans bd du precedant dans la liste des adjacents
c         de i (en son extremite extrmi)
c     extrma= extremite de nxadja
 
      integer tete,pt1,preced,pttbd
 
      pttbd=i
c     recherche de pttbd dans la liste des adjacents en son extremite ex
c      print*,'nxadja:adp1(',pttbd,')=',adp1(pttbd)
c     +           ,' ,adp2(',pttbd,')=',adp2(pttbd)
c     +           ,' ,extrmi=',extrmi
      if(extrmi.eq.gauche)then
        tete=adjabd(adp1(pttbd))
      else
        tete=adjabd(adp2(pttbd))
      endif
2     continue
      preced=nil
      pt1=tete
1     continue
      if(pt1.ne.nil)then
        if(caar(pt1).ne.pttbd.or.cdar(pt1).ne.extrmi)then
          preced=pt1
          pt1=cdr(pt1)
          goto 1
        else
c         on a retrouver pttbd en pt1, son precedant est preced
          if(preced.eq.nil)then
            preced=last(tete)
          endif
          nxadja=caar(preced)
          extrma=cdar(preced)
          return
        endif
      endif
      print*,'NXADJA:ERREUR ON N''A PAS RETROUVER L''ELEMENT DANS'
     +      ,' LA LISTE DES ADJACENTS',pttbd
      nxadja=nil
      extrma=nil
      return
      end
