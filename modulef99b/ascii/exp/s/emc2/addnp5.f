      subroutine addnp5 (m,ia,ncopnp,ndsde,npo,nopoi,nref,err)
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c             s.p. addnp5
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  but : clear le tableau nop5
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  programmeur : f. hecht inria
c ......................................................................
      integer m(*),npo,nopoi(*),nref(*),err,ia,ncopnp
      integer ns(3:4),na(3:4),ng(3:4)
      integer ncge,ndsde,nmae,ining,ka,ks,k1,i
      data ns /3,4/
      data na /3,4/
      data ng /6,8/
      err = 0
      ncge=m(ia)
      if(ncge.ne.3.and.ncge.ne.4) then
       print *,'addnop5: ERREUR type de l''element =',ncge
       err = -105
       return
      endif
      ia=ia+1
      nmae=m(ia)
      ia=ia+1
      ndsde=m(ia)
      ia=ia+1
      npo=m(ia)
      if(npo.gt.5.and.ncopnp.eq.1) goto 9995
      do 1 i=1,npo
      ia=ia+1
      if(ncopnp.eq.1) nopoi(i)=m(ia)
    1 continue
      if (ncopnp.ne.1) then
        ia=ia+1
        npo=m(ia)
        if(npo.gt.5) goto 9995
        do 2 i=1,npo
         ia=ia+1
         nopoi(i)=m(ia)
    2   continue
      endif
      do 5 i=1,ng(ncge)
       nref(i)=0
    5 continue
      ia=ia+1
      if (nmae.eq.0) return
      if (ncge.gt.7) return
      ining=m(ia)
      ks=ns(ncge)
      ka=ks+na(ncge)
      goto (30,40,50) ining
   30 err=-1005
      return
   40 k1=ks+1
      if(k1.gt.ka) goto 9999
      do 7 i=k1,ka
       ia=ia+1
       nref(i)=m(ia)
    7 continue
   50 k1=1
      if(k1.gt.ks) goto 9999
      do 8 i=1,ks
       ia=ia+1
       nref(i)=m(ia)
    8 continue
      ia=ia+1
      return
 9999 write(*,9998 ) ining,ncge
 9998 format (' il y a une incompatibilite entre les numeros de '
     +,'references et le type de l element',/,/,' ining =',i9,/,
     +' ncge =',i9,/,/,'ERREUR dans addnp5',/,132('&'))
      err = 1
      return
 9995 write (*,*) ' nb point trop grand dans nop5 ',npo
      err=2
      end
