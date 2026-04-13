      subroutine bd2bdg(err)
      integer err
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
c     elle converti la bd appli2 en bd pour gener2 
c      - fait la separation des extremitees des fissures,
c      - chaine circulairement par adp1 les points ainsi separes,
c      - met l'adresse du point extremite d'un element dans nuref1 et nu
c      - met le numero de ref de l'extremite dans le nurefg du point,
c      - cree aux points les adjabd correctement)
c      - garde dans adp2 du point la liste des adjacents en bd appli2
c                                   (pour bd3bd2)
c
      integer refere(2),adress(2),pt,j,i,nuextr,nurfjp,nurfjn
      integer nfislm
      real xx,yy
 
      err=0
      if(typebd.eq.apli3)then
        call scrtch('bd2bdg:on est deja dans le type "g" de bd')
        return
      endif
c      print*,'bd2bdg: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      do 1 i=1,finbd
c       pour chaque point i extremite
        if(bd(0,i).eq.point)then
c         sauvetage de l'ancienne liste des adjacents
          adp2(i)=adjabd(i)
c         pour tous elements  adjacents au point i,
c         on cherche si il y a une fissure ecartee en i
          xx=bd(1,i)
          yy=bd(2,i)
c           init pour la recherche
c         dans refere et adress, on a le numero de ref et l'adresse
c         du point extremite, ils sont mis a jour en cas d'ecartement
c         du point (duplication)
          refere(1)=-1
          refere(2)=-1
          adress(1)=nul
          adress(2)=nul
c         pour tous les adjacents au point i, pt est le pointeur courant
c         la liste des adjacents au point i.
c         (elle trouve les elements en tournant dans le sens >0 autour d
c         donc le suivant d'un element est adjacent par son cote <0 au p
c         par son cote >0),  a la fin  il est en plus adjacent par son c
c         au premier par son cote <0)
c         comptage du nombre d'elements fissures adjacents en ce point
          nfislm=0
          pt=adjabd(i)
3         continue
          if(pt.ne.nil)then
            if(fissur(caar(pt)))then
              nfislm=nfislm+1
            endif
            pt=cdr(pt)
            goto 3
          endif
          pt=adjabd(i)
2         continue
          if(pt.ne.nil)then
c           j= adresse de l'element adjacent au point i
            j=caar(pt)
c           nuextr=numero de l'extremite de l'element j qui est adjacent
c           au point i
            nuextr=cdar(pt)
            if(nuextr.eq.1)then
c             nuref du cote obtenu en tournant dans le sens >0 autour de
              nurfjp=nuref1(gauche,j)
c             nuref du cote obtenu en tournant dans le sens <0 autour de
              nurfjn=nuref1(droit ,j)
            else
c             nuref du cote obtenu en tournant dans le sens <0 autour de
              nurfjn=nuref2(gauche,j)
c             nuref du cote obtenu en tournant dans le sens >0 autour de
              nurfjp=nuref2(droit ,j)
            endif
c           on ecarte si le nombre d'elements fissures en ce point est >
c            (on n'ecartera pas les extremitees d'une ligne fissuree)
            if(nurfjn.ne.nurfjp.or.nfislm.gt.1)then
c             fissure ecartee au point
c             recherche dans refere la reference
              if(refere(2).eq.nurfjn)then
c               egalite du cote <0
c                 adresse du point extremite dans le nuref1/2 de l'eleme
                if(nuextr.eq.1)then
                  nuref1(droit,j)=adress(2)
                else
                  nuref2(gauche,j)=adress(2)
                endif
c               complete adjabd au point extremite
                adjabd(adress(2))=cons(cons(j,nuextr),adjabd(adress(2)))
c               teste si on est en fin de liste adjabd
                if(cdr(pt).ne.nil)then
c                 on n'est pas en fin de liste de adjabd
c                 pour le cote >0 on cree un point
                  finbd=finbd+1
                  bd(0,finbd)=point
                  bd(1,finbd)=xx
                  bd(2,finbd)=yy
                  nuref(gauche,finbd)=nurfjp
                  adjabd(finbd)=cons(cons(j,nuextr),nil)
c                 chainage circulair dans adp1 du point duplique
                  adp1(finbd)=adp1(i)
                  adp1(i)=finbd
                  adp2(finbd)=nul
                  refere(2)=nurfjp
                  adress(2)=finbd
                  if(nuextr.eq.1)then
                    nuref1(gauche,j)=adress(2)
                  else
                    nuref2(droit,j)=adress(2)
                  endif
                else
c                 fin de la liste adjabd (fermeture)
c                 teste si egalite du cote >0 en
                  if(refere(1).ne.nurfjp)then
                    call scrtch('bd2bdg:ERREUR fermeture du noeud')
                    print*,'bd2bdg:ERREUR fermeture du noeud',i
     +                    ,' nurfjp=',nurfjp
                    err=1
                    return
                  endif
c                 fermeture
                  if(nuextr.eq.1)then
                    nuref1(gauche,j)=adress(1)
                  else
                   nuref2(droit,j)=adress(1)
                  endif
c                 complete adjabd au point extremite si different du pre
                  if(adress(1).ne.adress(2))then
                    adjabd(adress(1))=cons(cons(j,nuextr)
     +                                           ,adjabd(adress(1)))
                  endif
                endif
              else
c               pas trouve (init)
c               pour le cote <0 on prend le point i
                nuref(gauche,i)=nurfjn
                adjabd(i)=cons(cons(j,nuextr),nil)
                refere(1)=nurfjn
                adress(1)=i
                if(nuextr.eq.1)then
                  nuref1(droit,j)=adress(1)
                else
                  nuref2(gauche,j)=adress(1)
                endif
                adjabd(adress(1))=cons(cons(j,nuextr),nil)
c               chainage circulair dans adp1 des points crees
                adp1(adress(1))=adress(1)
c               pour le cote >0 on cree un point
                finbd=finbd+1
                bd(0,finbd)=point
                bd(1,finbd)=xx
                bd(2,finbd)=yy
                nuref(gauche,finbd)=nurfjp
                adjabd(finbd)=cons(cons(j,nuextr),nil)
c               chainage circulair des points crees
                adp1(finbd)=adp1(i)
                adp1(i)=finbd
                adp2(finbd)=nul
                refere(2)=nurfjp
                adress(2)=finbd
                if(nuextr.eq.1)then
                  nuref1(gauche,j)=adress(2)
                else
                  nuref2(droit,j)=adress(2)
                endif
              endif
            else
c             pas de fissure ou pas d'ecartement au point i (nurfjp=nurf
c             recherche dans refere la reference
              if(refere(2).eq.nurfjp)then
c               egalite >0 et <0
                if(nuextr.eq.1)then
                  nuref1(gauche,j)=adress(2)
                  nuref1(droit,j)=adress(2)
                else
                  nuref2(gauche,j)=adress(2)
                  nuref2(droit,j)=adress(2)
                endif
c               completer adjabd
                adjabd(adress(2))=cons(cons(j,nuextr),adjabd(adress(2)))
c               teste si fin de liste adjabd
                if(cdr(pt).eq.nil)then
c                 fin de liste adjabd (fermeture)
c                 teste si egalite >0 et <0 ( fermeture)
                  if(refere(1).ne.nurfjp)then
                    call scrtch('bd2bdg:ERREUR fermeture du noeud')
                    print*,'bd2bdg:ERREUR fermeture du noeud',i
     +                    ,' nurfjp=',nurfjp
                  endif
                  if(nuextr.eq.1)then
                    nuref1(gauche,j)=adress(1)
                    nuref1(droit,j)=adress(1)
                  else
                    nuref2(gauche,j)=adress(1)
                    nuref2(droit,j)=adress(1)
                  endif
c                 complete adjabd au point extremite si different du pre
                  if(adress(1).ne.adress(2))then
                    adjabd(adress(1))=cons(cons(j,nuextr)
     +                                           ,adjabd(adress(1)))
                  endif
                endif
              else
c               init (pour les 2 cotes on prend i)
                nuref(gauche,i)=nurfjn
                adjabd(i)=cons(cons(j,nuextr),nil)
c               chainage circulair
                adp1(i)=i
                refere(2)=nurfjn
                refere(1)=nurfjn
                adress(2)=i
                adress(1)=i
                if(nuextr.eq.1)then
                  nuref1(gauche,j)=i
                  nuref1(droit,j)=i
                else
                  nuref2(gauche,j)=i
                  nuref2(droit,j)=i
                endif
              endif
            endif
            pt=cdr(pt)
            goto 2
          endif
        endif
1     continue
      typebd=apli3
      finbd3=finbd
c      print*,'bd2bdg: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      return
      end
