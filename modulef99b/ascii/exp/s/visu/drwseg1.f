      subroutine drwseg1 (p1,p2,atrbut,nuiso)
      real p1(3),p2(3)
      integer atrbut(4),nuiso
c ======================================================================
       include 'td2d_params.ins'
       character*16 buf
       integer lbuf
       real lzc,szc,ang,xc(2),yc(2),dxc,dyc,alpha
       external longg,atang,tstrjt
       integer longg
       real atang
       logical tstrjt

      call ligh3 (0,0,atrbut(1))
      call thick (float(atrbut(2))*.01)
      call draw3 (atrbut(3))
      if(atrbut(4).eq.0)then   ! affiche le numero
        call ctrtxt(0.5,0.5)
        call posit3(p1(1),p1(2),p1(3),xc(1),yc(1))  ! converti en cm.
        call posit3(p2(1),p2(2),p2(3),xc(2),yc(2))  ! converti en cm.
        dxc=xc(2)-xc(1)
        dyc=yc(2)-yc(1)
        ang=atang(dyc,dxc)
        if(ang.gt.pi/2..and.ang.lt.3.*pi/2.)ang=ang-pi
        if(ang.lt.0.)ang=ang+2*pi
        ang=ang/(pi/2.)
        write(buf,'(i6)')nuiso-1
        lbuf=longg(buf)
        lzc=sqrt(dxc**2+dyc**2)   ! longueur du trait en cm.
        szc=lzc/3.     ! encombrement total du texte en cm. ( 1/3 de la longueur du trait)
        szc=min(max(szc/lbuf,0.17),0.27) ! taille des caracteres
        call drw3tx(szc,ang,0)
        call txt3d(buf,lbuf,0.5*(p1(1)+p2(1)), 0.5*(p1(2)+p2(2))
     +                     ,0.5*(p1(3)+p2(3)))
        szc=szc*lbuf ! encombrement du texte
        if(lzc.ge.1.2*szc)then  ! trace traits avant et apres texte
          alpha=0.5*(1.-szc/lzc)
          call mov3to(p1(1),p1(2),p1(3))
          call lin3of((p2(1)-p1(1))*alpha, (p2(2)-p1(2))*alpha
     +               ,(p2(3)-p1(3))*alpha)
          call mov3to(p2(1), p2(2), p2(3))
          call lin3of((p1(1)-p2(1))*alpha, (p1(2)-p2(2))*alpha
     +               ,(p1(3)-p2(3))*alpha)
        endif
      else ! trait uniquement
        call mov3to (p1(1),p1(2),p1(3))
        call lin3to (p2(1),p2(2),p2(3))
      endif
      if(atrbut(4).ge.0)then
        if(.not.tstrjt(0))then  ! si ligne trace
          atrbut(4)=mod(atrbut(4)+1,freqiso)
        endif
      endif
      end

