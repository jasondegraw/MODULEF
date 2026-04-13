      subroutine drawad(ad,imode)
      integer ad,imode
c
c      elle trace l'element d'adresse ad dans la bd
c      elle le fait selon l'appication en cours
c      imode=-1 fond
c      imode=0 normal
c      imode=1 hight light
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      common /F3D6/idevic
      integer idevic
c
      logical  drawp,drawa,draws,drawsp
      external drawp,drawa,draws,drawsp
      integer cou1rf,mode
      external cou1rf
c
      if(idevic.eq.0)then
        return
      endif

      if(ad.eq.nil)then
c        print*,'drawad:adresse nulle: goto 11111'
        goto 11111
      endif
      call thick(mince)
      call draw3(0)
 
      if(appli.ne.apli2)then
c       constr
        mode=imode
      else
c       appli2 ou appli3
c       teste si fissure
        if(fissur(ad).and.imode.ne.-1)then
          mode=1
        else
          mode=imode
        endif
      endif
 
      if(appli.eq.const)then
c       affichage pour construction
        if(bd(0,ad).eq.vide)then
          goto 11111
        elseif(bd(0,ad).eq.droite) then
          call draw3(2)
          call ligh3(-1,-1,coloro)
        elseif(bd(0,ad).eq.point) then
          call draw3(2)
          call ligh3(-1,-1,coloro)
        elseif(bd(0,ad).gt.point) then
          call draw3(2)
          call ligh3(-1,-1,coloro)
        elseif(bd(0,ad).eq.arc)then
          call ligh3(-1,-1,colove)
        elseif(bd(0,ad).eq.segmen)then
          call ligh3(-1,-1,colove)
        elseif(bd(0,ad).eq.spline)then
          call ligh3(-1,-1,colove)
        endif
        if(mode.eq.-1)then
          call ligh3(-1,-1,fond)
        endif
        call draw(bd(0,ad))
      elseif(appli.eq.apli2)then
c        print*,'drawad:affichage pour application 2'
        if(mode.eq.0)then
          call draw3(0)
          call thick(mince)
        else
          call draw3(0)
          call thick(epais)
        endif
        if(bd(0,ad).eq.vide)then
          goto 11111
        elseif(bd(0,ad).eq.droite) then
          goto 11111
        elseif(bd(0,ad).eq.point) then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawp(bd(0,ad)))then
            call noeud2(ad,mode)
          endif
        elseif(bd(0,ad).gt.point) then
          goto 11111
        elseif(bd(0,ad).eq.arc)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawa(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        elseif(bd(0,ad).eq.segmen)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(draws(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        elseif(bd(0,ad).eq.spline)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawsp(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        endif
      elseif(appli.eq.apli3)then
c        print*,'drawad:affichage pour application 3 (temporaire)'
        if(mode.eq.0)then
          call thick(mince)
          if(fissur(ad)) then
            call draw3(2)
          else
            call draw3(4)
          endif
        else
         call draw3(0)
         call thick(epais)
        endif
        if(bd(0,ad).eq.vide)then
          goto 11111
        elseif(bd(0,ad).eq.droite) then
          goto 11111
        elseif(bd(0,ad).eq.point) then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawp(bd(0,ad)))then
            call noeud2(ad,mode)
          endif
          goto 11111
        elseif(bd(0,ad).gt.point) then
          goto 11111
        elseif(bd(0,ad).eq.arc)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawa(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        elseif(bd(0,ad).eq.segmen)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(draws(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        elseif(bd(0,ad).eq.spline)then
          if(mode.eq.-1)then
            call ligh3(-1,-1,fond)
          else
            call ligh3(-1,-1,cou1rf(nuref(gauche,ad)))
          endif
          if(drawsp(bd(0,ad)))then
c             tracer des noeud2 et des refs
            call noeud2(ad,mode)
          endif
        endif
      else
        print*,'DRAWAD:APPLICATION INCONNUE'
      endif
11111 continue
      call thick(mince)
      call draw3(0)
      end
