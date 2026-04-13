      subroutine setvisu3d
c    force les valeurs des curseur et autres boutons variables pour la fenetre marquee
      include 'td2d.ins'
c ======================================================================
      character*64 nommn(8)
      integer lmn(8),n
      real obsph(3)        ! Angle/ox (quelconque)                            
                           ! Angle elevation/xoy [ -pi/2 ... pi/2 ]           
                           ! Distance/pvu ( >=0 )                             
      character*2 vert(3)
      data vert/'OX','OY','OZ'/
       
      call commen('SETVISU3D')
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:SETVISU3D: pas de fenetre marquee')  #FR
c       call instxt(outfil,'ERROR:SETVISU3D: no marked window')         #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
        
      call valcur(ptlon,obsph(1)*180./pi)
      call valcur(ptlat,obsph(2)*180./pi)
      call valcur(ptouv,alpha(fmark)*180./pi)
      call setcur(ptobsx,0.5*pobs(1,fmark),2.*pobs(1,fmark)
     +                       ,pobs(1,fmark))  ! on met le x de l'observateur au milieu du curseur 
      call setcur(ptobsy,0.5*pobs(2,fmark),2.*pobs(2,fmark)
     +                       ,pobs(2,fmark))  ! on met le y de l'observateur au milieu du curseur 
      call setcur(ptobsz,0.5*pobs(3,fmark),2.*pobs(3,fmark)
     +                       ,pobs(3,fmark))  ! on met le z de l'observateur au milieu du curseur 
      call setcur(ptpvux,0.5*pvu(1,fmark),2.*pvu(1,fmark)
     +                       ,pvu(1,fmark))  ! on met le x du point vu au milieu du curseur 
      call setcur(ptpvuy,0.5*pvu(2,fmark),2.*pvu(2,fmark)
     +                       ,pvu(2,fmark))  ! on met le y du point vu au milieu du curseur 
      call setcur(ptpvuz,0.5*pvu(3,fmark),2.*pvu(3,fmark)
     +                       ,pvu(3,fmark))  ! on met le z du point vu au milieu du curseur 
      call setcur(ptdis,0.5*obsph(3),2.*obsph(3),obsph(3)) ! on met la distance courante au milieu du curseur 
      call setitm(ptvert,'Verticale\\'//vert(verti(fmark)) )
      n=8
      call inqstk('fmenus',nommn,lmn,n)
      if(nommn(n)(1:lmn(n)).ne.'visu3d')then 
        return
      endif
c     mise a jour de l'ecran de control
      call ecran_ctrl
      end
