      subroutine ecrnop(m,lm,nfnopo,err)
      integer lm,m(lm),nfnopo,err
      include 'emc2_commons.ins'
      integer ndsd,ndsr,nef,lnop5,lpgdn,i,k
      integer nbrfsd,nbrfs,i4
      i4(i)=i
c
c calcul des aretes,numerotation,generation de nop5 ,
c en meme temps calcul de nef,lnop5,lpgon
c
      err = 0
c     calcule de ndsd (nb de sous domaine
      ndsd = nbrfsd (m,lm)
c     calcule de ndsr (nb de ref)
      ndsr = nbrfs  (m,lm)
      lnop5 = lm
      call gnop5(m,lnop5,nef,lpgdn,err)
      if(err.ne.0) then
        print *,'ERREUR ecrnop : la longueur de nop5 est trop grand: '
     +         ,lnop5,'<',lm
        return
      endif
      print 2000,nbsrft,nbtria,nbquad,ndsd,ndsr,nef,lnop5,lpgdn
 2000 format(1x,'quelques parametres lies au maillage'/
     +       1x,'------------------------------------'/
     + 5x,i10,' noeud2'/
     + 5x,i10,' triangles'/
     + 5x,i10,' quadrangles'/
     + 5x,i10,' sous-domaine'/
     + 5x,i10,' references differentes'/
     + 5x,i10,' elements avec au moins une reference'/
     + 5x,i10,' (encombrement reel de nop5)'/
     + 5x,i10,' (1/2 largeur de bande'/)
c
c ecriture sur nfnopo des tableaux de sd nopo
c-------------------------------------------
c     descripteur
c----------------------------
      rewind (nfnopo)
      write (nfnopo) i4(13),i4(6),i4(32),i4(0),i4(27),i4(0),nbsrft*2
     +                     ,lnop5,i4(1 ),i4(1),i4(1 ),i4(1),i4(2),i4(1)
c nop0  lon=32
c-------------
      write (nfnopo) i4(32) , ('GEME','SH  ',i=1,10)
     +                 ,('    ',i=1,8),'NOPO',i4(0),i4(1),i4(0)
c
c nop1 inexistant (ntcam=0)
c nop2
      write (nfnopo) i4(27)  
     +       ,i4(2)  ,ndsr     ,ndsd    ,i4(1)  ,nbtria+nbquad
     +       ,i4(0)  ,i4(0)    ,nbtria  ,nbquad ,i4(0)
     +       ,i4(0)  ,i4(0)    ,i4(0)   ,nef    ,nbsrft
     +       ,i4(0)  ,i4(0)    ,i4(0)   ,i4(0)  ,i4(0)
     +       ,i4(0)  ,nbsrft   ,i4(2)   ,lpgdn  ,i4(0)
     +       ,lnop5  ,i4(1)
c nop3 inexistant (nbem=0)
c nop4 coordonnees simple precision
      write (nfnopo) nbsrft*2,((cr(k,nsorig(i)),k=1,2),i=1,nbsrft)
 
c nop5
      write (nfnopo) lnop5,(m(i),i=1,lnop5)
c
      print 1000,nfnopo
 1000 format(1x,10(1h*),' fin generation nopo sur fichier',i5/)
      return
      end
