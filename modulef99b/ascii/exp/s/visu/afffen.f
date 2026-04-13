      subroutine afffen(ptf)
      integer ptf
c     affiche la fenetre  ptf
      include 'td2d.ins'
      include 'bds.ins'
      integer longg
      external longg
c ======================================================================
      integer i,res,colfnd,coltxt,adrc
      real bbeta
      integer pto,ptoc  
      character*80 buf
    
      if(ptf.le.0)then
        call instxt(outfil,'ERREUR:AFFFEN: pas de fenetre marquee')     #FR
c       call instxt(outfil,'ERREUR:AFFFEN: no marked window')           #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(etafen(ptf).ne.allume)then
        return
      endif
      write(buf,'(a,i3,a)')'<<<<< DEBUT AFFICHAGE FENETRE',ptf,' >>>>>'
      i=longg(buf)
      call commen(buf(1:i))
      call  colbut(ptecran,colfnd,coltxt)
      call ligh3(-1,-1,coltxt)
      call draw3(0)
      call commen('Debut cadre de la fenetre')
      call thick(0.5)
      call rect(f(1,ptf),f(3,ptf),f(2,ptf),f(4,ptf))
      call commen('Fin cadre de la fenetre')
      call fentr2(f(1,ptf),f(2,ptf),f(3,ptf),f(4,ptf))
      bbeta=atan((f(4,ptf)-f(3,ptf))/(f(2,ptf)-f(1,ptf))
     +                 *tan(alpha(ptf)))
      call aff_mdf(ptf,bbeta)
      if(dimfen(ptf).eq.3)then           ! voir en 3D 
        ptoc=ptocc(ptf)
111     continue
        if(ptoc.gt.0)then
          pto=ptobj(ptoc)
c         shrink / barycentre de chaque objet
          call v_shrink(xm(adcoor(pto)),nbsobj(pto),dimfen(ptf)
     +              ,vshrnk(ptf))
          ptoc=nxtocc(ptoc)
          goto 111
        endif
        call aff_3d(ptf,bbeta)
        ptoc=ptocc(ptf)
222     continue
        if(ptoc.gt.0)then
          pto=ptobj(ptoc)
c         shrink / barycentre de chaque objet (transformation inverse)
          call v_ishrink(xm(adcoor(pto)),nbsobj(pto),dimfen(ptf)
     +              ,vshrnk(ptf))

          ptoc=nxtocc(ptoc)
          goto 222
        endif
      elseif(dimfen(ptf).eq.2)then    
        call aff_2d(ptf,bbeta) ! voir en 2D 
      endif
c     decorations
      adrc=adcomm(ptf)
1     continue
      if(adrc.gt.0)then
        call affcom(0,adrc,ptf)
        call affcom(1,adrc,ptf)
        adrc=lkcomm(adrc)
        goto 1
      endif
      if(fmark.eq.ptf)then
        call markf(.true.,res)
      endif
      write(buf,'(a,i3,a)')'<<<<<< FIN AFFICHAGE FENETRE',ptf,' >>>>>>'
      i=longg(buf)
      call commen(buf(1:i))
      call update
      end

