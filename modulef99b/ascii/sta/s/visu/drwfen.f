      subroutine drwfen(ptf)
      integer ptf
c     affiche le pourtour de la fenetre ptf et ses decorations
      include 'td2d.ins'
c ======================================================================
      integer i,colfnd,coltxt,res,adrc
      character*80 buf

      if(ptf.le.0)then
        call instxt(outfil,'ERREUR:DRWFEN: pas de fenetre definie')     #FR
c       call instxt(outfil,'ERREUR:DRWFEN: no defined window')          #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(etafen(ptf).ne.allume)then
        return
      endif
      write(buf,'(a,i3,a)')'<<<<<< DEBUT POURTOUR FENETRE',ptf,' >>>>>>'
      i=longg(buf)
      call commen(buf(1:i))
      call facf(f(1,ptf))
      call  colbut(ptecran,colfnd,coltxt)
      call ligh3(-1,-1,coltxt)
      call draw3(0)
      call thick(0.5)
      call clip(.false.)
      call rect(f(1,ptf),f(3,ptf),f(2,ptf),f(4,ptf))
      if(fmark.eq.ptf)then
        call markf(.true.,res)
      endif
      call ligh3(-1,-1,colfnd)
      write(buf,'(a,i3,a)')'<<<<<<< FIN POURTOUR FENETRE',ptf,' >>>>>>>'
      i=longg(buf)
      call commen(buf)
      call ligh3(-1,-1,coltxt)

c     decorations
      write(buf,'(a,i3,a)')'<<<< DEBUT DECORATIONS FENETRE',ptf,' >>>>'
      i=longg(buf)
      call commen(buf)
      adrc=adcomm(ptf)
1     continue
      if(adrc.gt.0)then
        call affcom(1,adrc,ptf)
        adrc=lkcomm(adrc)
        goto 1
      endif
      call ligh3(-1,-1,colfnd)
      write(buf,'(a,i3,a)')'<<<<< FIN DECORATIONS FENETRE',ptf,' >>>>>'
      i=longg(buf)
      call commen(buf(1:i))
      call ligh3(-1,-1,coltxt)

c      call update
      end
