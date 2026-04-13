      subroutine bd3bd2
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
c     elle converti la bd appli3 en bd pour appli2
c
      integer i,j,afinbd,pt
      external back
      if(typebd.eq.apli2)then
        call scrtch('BD3BD2:ON EST DEJA DANS LE TYPE APPLI2 DE BD')
        return
      endif
c      print*,'bd3bd2:ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      afinbd=finbd
cbad      do 2 i=ptbd+1,finbd3
cbad        if(bd(0,i).eq.point)then
cbadc         liberation des listes d'adjacence pour les points extremit
cbad          j=mapc(back,adjabd(i))
cbadc         on remet les adjacences vrais
cbad          adjabd(i)=adp2(i)
cbad          adp1(i)=nul
cbad          adp2(i)=nul
cbad        endif
cbad2     continue
      do 3 i=1,finbd3
        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen
     +        .or.bd(0,i).eq.spline)then
c         remet nuref1 et nuref normals
          nuref1(gauche,i)=nuref(gauche,nuref1(gauche,i))
          nuref1(droit ,i)=nuref(gauche,nuref1(droit ,i))
          nuref2(gauche,i)=nuref(gauche,nuref2(gauche,i))
          nuref2(droit ,i)=nuref(gauche,nuref2(droit ,i))
          if(bd(0,i).eq.spline)then
c           on marque dans adp1 tous les points de la spline pour ne pas
            pt=bd(2,i)
10          continue
            if(pt.ne.nil)then
              adp1(car(pt))=-1
              pt=cdr(pt)
              goto 10
            endif
          endif
        endif
3     continue
 
      do 1 i=ptbd+1,finbd3
        if(bd(0,i).eq.point)then
          if(adjabd(i).eq.nil)then
c           detruits les points extremites
            if(adp1(i).eq.nul)then
c             detruits les points extremites
              bd(0,i)=vide
            else
c             point de definition de spline
              adp1(i)=nul
            endif
          else
c           autres points
            nuref (droit,i)=nuref (gauche,i)
            nuref1(droit,i)=nuref1(gauche,i)
            nuref2(droit,i)=nuref2(gauche,i)
          endif
        endif
1     continue
 
c     recherche du 1er element non vide a partir du sommet ===> finbd,fi
      j=ptbd+1
      do 4 i=finbd3,ptbd+1,-1
        if(bd(0,i).ne.vide)then
          j=i
          goto 5
        endif
4     continue
5     continue
      finbd=j
      finbd3=j
 
c     recherche du 1er element autre qu'un point a partir du sommet ===>
      j=1
      do 6 i=finbd3,1,-1
        if(bd(0,i).ne.point.and.bd(0,i).ne.vide)then
          j=i
          goto 7
        endif
6     continue
7     continue
      ptbd=j
 
      typebd=apli2
      if(finbd.gt.afinbd.or.ptbd.gt.afinbd)then
c       il y eu des restaures chez hecht, on refabrique les composantes
        ptbd=max(finbd,finbd3)
        call bd2bd
        call bdbd2
      endif
c     print*,'bd3bd2:ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      nbs = 0
      nbt = 0
      nba = 0
      nbsd= 0
c      print *,' *********************************************** '
c      call dumpbd
c      print *,' *********************************************** '
      return
      end
