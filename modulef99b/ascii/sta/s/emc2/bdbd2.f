      subroutine bdbd2
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external rpcnt1,adjatr
      integer rpcnt1,adjatr
 
c
c     elle converti la bd standard en bd pour appli2
c     elle renvoie dans adjabd(*) la tete de liste des adjacents en ce p
c        adjabd(*)=nil si l'element n'est pas un point
c     si il n'y a pas de composantes deja definies, elle fabrique toutes
c     composantes connexes
c     elle renvoie dans conx(*,*),cnx(*,*) le chainage circulaire des el
c      appartenants aux composantes connexes gauches et droites / a l'el
c          aux quelles appartient l'element
c      conx(j,i)=adresse du suivant de i par l'extremite nextrm(j)
c                     ( i commence a l'extremitee j)
c      cnx(j,i)=donne l'extremitee de depart du suivant de i par l'extre
c                       nextrm(i)
c
                        
      integer nbhcd,maxcas,ndim
      parameter(nbhcd=1024,maxcas=16,ndim=2)
      real c1(ndim,2),box(2,ndim),epsr,coef
      integer hcd(0:nbhcd-1),cas(maxcas),nbcas
      integer i,k,pp,iex,l
 
c      print*,'debut bdbd2: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd
      if(typebd.eq.apli2)then
        call scrtch('bdbd2: la b.d. est deja dans le type apli2 '
     +        // ' on abandonne')
        return
      endif
      finbd=ptbd
      call scrtch('keep cool : on converti la bd en bd pour maillage')
c      print*,'bdbd2:keep cool : on converti la bd en bd pour maillage'
c     +      ,' eps=',epsilo
      call qboite
      call veribd
c     xmin
      box(1,1)=boite(3)-boite(1)*0.01
c     ymin
      box(1,2)=boite(4)-boite(2)*0.01
c     xmax
      box(2,1)=boite(3)+boite(1)*1.01
c     ymax
      box(2,2)=boite(4)+boite(2)*1.01
      epsr = 1.e-20
      do 35 i=1,ndim
       epsr = max(epsr,box(2,i)-box(1,i))
35    continue
      coef = 1./(epsr*max(epsilo*2.,1./(2.**10)))
      epsr = epsr*epsilo
c      print*,'epsr=',epsr,' box =',box,' coef =',coef
      do 40 i=0,nbhcd-1
       hcd(i)=0
40    continue
 
c     creation des points extremites et des refs sur eux
      do 1 i=1,ptbd
        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen
     +  .or.bd(0,i).eq.spline)then
            if(finbd+2.gt.mxbd)then
              call scrtch('bdbd2:ERREUR plus de place de libre'
     +                 // ' dans la bd')
              return
            endif
            call extrm2(i,c1(1,1),c1(2,1),c1(1,2),c1(2,2) )
            do 100 iex=1,2
c             cases pres du point c1(iex)
              call rpcnt2(ndim,box,c1,iex,cas,nbcas,coef)
c              print*,'nbcas=',nbcas,' cas=',(cas(k),k=1,nbcas)
              do 90 k=1,nbcas
               pp=hcd(mod(cas(k),nbhcd))
70             continue
               if(pp.ne.0) then
                 do 80 l=1,ndim
                  if(abs(bd(l,pp)-c1(l,iex)).gt.epsr) then
                    pp = work(pp)
                    goto 70
                  endif
80               continue
c                 print*,'les points',pp,' et ',i,iex,' sont egaux'
                goto  95
               endif
90            continue
c              print*,'le point',i,iex,' n''a pas ete retrouve, on cree'
c     $              ,finbd+1,',x,y=',c1(1,iex),c1(2,iex)
              finbd=finbd+1
              bd(0,finbd)=point
              bd(1,finbd)=c1(1,iex)
              bd(2,finbd)=c1(2,iex)
              fissur(finbd)=.false.
              adjabd(finbd)=nil
              if(iex.eq.1)then
                nuref(gauche,finbd)=nuref1(gauche,i)
              else
                nuref(gauche,finbd)=nuref2(gauche,i)
              endif
              k = mod(rpcnt1(ndim,box,c1,iex,coef),nbhcd)
              work(finbd)=hcd(k)
              hcd(k)=finbd
              pp = finbd
95            continue
              if(iex.eq.1)then
               adp1(i)=pp
              else
               adp2(i)=pp
              endif
c             creation des listes des adjacents aux points extremites
c                       ( liste non ordonnee )
              adjabd(pp)=cons(cons(i,iex),adjabd(pp) )
100         continue
        endif
1     continue
c     ordonnancement des listes adjabd
      do 2 i=ptbd+1,finbd
        adjabd(i)=adjatr(adjabd(i))
2     continue
 
c     a partir d'ici : l'ancienne bd est                1 ... ptbd
c                      les points extremites sont  ptbd+1 ... finbd
 
 
c     fabrication de toutes les composantes connexes
      call connex
 
c     coherence sur les extremitees
cold      do 10 i=ptbd+1,finbd
      do 10 i=1,ptbd
        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen
     +  .or.bd(0,i).eq.spline)then
        call coherx(i,1)
        call coherx(i,2)
        endif
10    continue
 
c     coherence de fissur(*)
      call cohefi
 
      link=nil
      typebd=apli2
      finbd3=finbd
c      print*,'fin bdbd2: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      return
      end
