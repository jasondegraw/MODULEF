      subroutine adnop5 (m,lm,ia,ncopnp,ndsde,npo,ncge,nopoi,nref,err)
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c             s.p. adnop5
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  but : clear le tableau nop5
c ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
c  programmeur : f. hecht inria
c ......................................................................
      integer lm,m(lm),npo,nopoi(8),nref(14),err,ia,ncopnp
      integer ns(3:5),na(3:5),ng(3:5),nf(3:5)
      integer ncge,ndsde,nmae,ining,ka,ks,kf,k1,i
      data ns /3,4,4/
      data na /3,4,6/
      data ng /6,8,14/
      data nf /0,0,4/

      err = 0
      ncge=m(ia)
      if(ncge.ne.3.and.ncge.ne.4.and.ncge.ne.5) then
       print *,'addnop5: erreur type de l''element =',ncge              #FR
c      print *,'addnop5: error on element type =',ncge                  #GB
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
      do i=1,npo
        ia=ia+1
        if(ncopnp.eq.1) nopoi(i)=m(ia)
      enddo
      if (ncopnp.ne.1) then
        ia=ia+1
        npo=m(ia)
        if(npo.gt.5) goto 9995
        do i=1,npo
          ia=ia+1
          nopoi(i)=m(ia)
        enddo
      endif
      do i=1,14
        nref(i)=0
      enddo
      ia=ia+1
      if (nmae.eq.0) return
      if (ncge.gt.7) return
      ining=m(ia)
      ks=ns(ncge)      ! sommets 
      ka=ks+na(ncge)   ! sommets + aretes 
      kf=ka+nf(ncge)   ! sommets + aretes + faces 
      goto (30,40,50) ining
30    continue
        k1=ka+1
        if(k1.gt.kf) goto 9999
        do i=k1,kf  ! faces
          ia=ia+1
          nref(i)=m(ia)
        enddo
40    continue
        k1=ks+1
        if(k1.gt.ka) goto 9999
        do i=k1,ka      ! aretes 
          ia=ia+1
          nref(i)=m(ia)
        enddo
50    continue
        k1=1
        if(k1.gt.ks) goto 9999
        do i=1,ks     ! sommets 
          ia=ia+1
          nref(i)=m(ia)
        enddo
        ia=ia+1
        return
 9999 write(*,9998 ) ining,ncge
 9998 format (' il y a une incompatibilite entre les numeros de '
     &,'references et le type de l element',/,/,' ining =',i9,/,
     &' ncge =',i9,/,/,'erreur dans adnop5',/,132('&'))
      err = 1
      return
 9995 write (*,*) ' nb point trop grand dans nop5 ',npo
      err=2
      end
