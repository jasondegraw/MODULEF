      integer function zfndtc(rc,vc,bc,r,v,b,nbcolo)
      real rc,vc,bc
      integer nbcolo
      real r(0:nbcolo-1),v(0:nbcolo-1),b(0:nbcolo-1)
c      routine generique de recherche de la couleur la + proche dans la
c       table de couleur
c      elle peut servir de model
c      cette programation n'est pas geniale
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c     elle renvoie l'index dans la table de couleur de la couleur la +
c       proche de RC,VC,BC
c     R,V,B = Table de couleurs
c     NBCOLO = nombre de couleurs dans la table
c     TOUTES LES COULEURS SONT ENTRE 0. ET 1.
 
      integer i
      real dist,dd,dd1,dd2,dd3
 
      if(nbcolo.eq.2)then
        if(rc.eq.r(0).and.vc.eq.v(0).and.bc.eq.b(0))then
          zfndtc=0
        else
          zfndtc=1
        endif
      else
        dist=1000.
        do i=0,nbcolo-1
c         On recherche la distance minimale selon 3 normes
          dd1=sqrt((rc-r(i))**2+(vc-v(i))**2+(bc-b(i))**2)
          dd2=max(abs(rc-r(i)),abs(vc-v(i)),abs(bc-b(i)))
          dd3=(abs(rc-r(i))+abs(vc-v(i))+abs(bc-b(i))) /3.
c         min des 3 normes
          dd=min(dd1,dd2,dd3)
          if(dd.lt.dist)then
            zfndtc=i
            dist=dd
          endif
        enddo
      endif
      end
