      subroutine markf(bbool,res)
c     marque la fenetre marquee
c     si bbool on la trace vraiment sinon on l'effece
      integer res
      logical bbool
      include 'td2d.ins'
c ======================================================================
      integer colfnd,coltxt   
      real xcm,ycm,thik
                        
      res=1
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:MARKF: pas de fenetre marquee')      #FR
c       call instxt(outfil,'ERROR:MARKF: No marked window')             #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call  colbut(ptecran,colfnd,coltxt)
      if(bbool)then
        call ligh3(-1,-1,coltxt)
      else
        call ligh3(-1,-1,colfnd)
      endif
      call clip(.false.)
      call draw3(0)
      xcm=f(1,fmark)+0.3   ! position de la marque 
      ycm=f(4,fmark)-0.3
      call clique_fen(xcm,ycm)
      if(lev.le.0)return
c     trace du marquage de la fenetre
c     teste si on est dans un soft copy
      if(.not.in_soft)then
        thik=1.      !  1 mm.
        call thick(thik)
        call drect(f(1,fmark)+thik/20.,f(3,fmark)+thik/20.,
     +             f(2,fmark)-f(1,fmark)-thik/10.,
     +             f(4,fmark)-f(3,fmark)-thik/10.)
      endif
      if(stkfen(lev).eq.fmark)then ! si la fenetre a marquer est sur le dessus 
        res=0
      else
        res=1
      endif
      end
