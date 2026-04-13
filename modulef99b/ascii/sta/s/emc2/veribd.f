      subroutine veribd
c     verifie la bd (ellimination des elements en doubles)
c                   (extremitee en plein dans un element)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
       external eqbd
       logical eqbd
 
       integer i,j,newbd,pt,pt1
c
c     creation de touts les supports des elements
c       on les met apres ptbd (entre ptbd+1 et newbd)  inclus
c       le nuref du support sert de tete de liste des elements qui ont l
c        support
      newbd=ptbd
      do 1 i=1,ptbd
        if(newbd.gt.mxbd-3)then
          call scrtch('ERREUR:VERIBD:PLUS DE PLACE EN BD POUR VERIFIER')
          goto 999
        endif
 
c       ellimination des degenerescences de bd(*,adr)
        call degen(i)
 
        if(bd(0,i).eq.arc)then
          if(abs(abs(bd(5,i))-2.*pi).le.epsilo)then
c           arc ferme on force 4 noeuds
            nbnode(i)=max(nbnode(i),4)
          elseif(abs(bd(5,i)).ge.pi-epsilo)then
c           arc d'angle > pi on force 3 noeuds
            nbnode(i)=max(nbnode(i),3)
          endif
c         on force l'angle de l'arc a etre positif
          if(bd(5,i).lt.0.)then
            call invers(i)
          endif
          newbd=newbd+1
          bd(0,newbd)=sqrt((bd(3,i)-bd(1,i))**2+(bd(4,i)-bd(2,i))**2)
          bd(1,newbd)=bd(1,i)
          bd(2,newbd)=bd(2,i)
          bd(3,newbd)=0.
        elseif(bd(0,i).eq.segmen)then
          nbnode(i)=max(nbnode(i),2)
          newbd=newbd+1
          bd(0,newbd+1)=point
          bd(1,newbd+1)=bd(1,i)
          bd(2,newbd+1)=bd(2,i)
          bd(0,newbd+2)=point
          bd(1,newbd+2)=bd(3,i)
          bd(2,newbd+2)=bd(4,i)
          call drp1p2(bd(0,newbd),bd(0,newbd+1),bd(0,newbd+2))
c         normalisation de la droite
          if(bd(1,newbd).lt.-epsilo)then
            bd(1,newbd)=-bd(1,newbd)
            bd(2,newbd)=-bd(2,newbd)
            bd(3,newbd)=-bd(3,newbd)
          elseif(abs(bd(1,newbd)).le.epsilo)then
            if(bd(2,newbd).lt.-epsilo)then
              bd(2,newbd)=-bd(2,newbd)
              bd(3,newbd)=-bd(3,newbd)
            endif
          endif
        elseif(bd(0,i).eq.spline)then
          pt=car(int(bd(2,i)))
          pt1=car(last(int(bd(2,i))))
          if(pt.eq.nil.or.pt1.eq.nil)then
            bd(0,i)=vide
            goto 1
          endif
          if(sqrt((bd(1,pt1)-bd(1,pt))**2+(bd(2,pt1)-bd(2,pt))**2)
     +      .le.eps)then
c           spline fermee on lui force 4 noeuds
            nbnode(i)=max(nbnode(i),4)
          endif
          goto 1
        else
c         autre type, on ne fait rien
          goto 1
        endif
 
c       recherche si le support (newbd) cree n'existe pas deja  (j)
c       on chaine l'element i dans la liste (nuref) du support (j ou new
        do 2 j=ptbd+1,newbd-1
          if(eqbd(bd(0,newbd),bd(0,j)))then
c           support identiques on chaine i sur j et on elimine newbd
            nuref(gauche,j)=cons(i,nuref(gauche,j))
            newbd=newbd-1
            goto 1
          endif
2       continue
c       ici on n'a pas trouve de support identique: on garde celui ci
        nuref(gauche,newbd)=cons(i,nil)
1     continue
 
999   continue
c     parcourt des supports, ceux qui ont plusieurs elements dessus sont
c     interessant, car dans ce cas, il faut tester si les elements se
c     superposent
      do 3 i=ptbd+1,newbd
c       teste si il a plusieurs elements sur ce support
        if(length(nuref(gauche,i)).gt.1)then
c         plusieurs elements sur ce support on suprime ceux qui se super
          call overdc(i)
        endif
3     continue
      do 4 i=ptbd+1,newbd
        bd(0,i)=vide
4     continue
      end
