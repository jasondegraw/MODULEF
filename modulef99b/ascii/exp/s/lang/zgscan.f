      subroutine zgscan(type,carte)
      integer type
      character*131 carte
      save
c     lit sur eti 4 les tables de mots cles
c     lit sur si le texte a analyser
c     ecrit sur lo ses commentaires
c
c     renvoit dans type le numero du terminal trouve
c     type=valeur du caractere si special (0...128)
c     type=300 si nombre, typval=entier,reel,double  (ival,rval)
c     type=400 si ident, (ident=chaine carac),(sizden=nb carac)
c     type=401 si '.....'(ident=chaine carac),(sizden=nb carac)
c     type=valeur du mot cle  (typval=type)
c
c         
      integer i
c
      external zgnumm
      logical zgnumm
c
      integer icount,ii,j,k,l,lcmx,ptcles,oldetiq
      logical ferr,fend
      character buf*131
      logical dbg
      parameter(dbg=.false.)
c      parameter(dbg=.true.)
c
c
      include 'zgcommon.ins'
      include 'zg_mots_cles.ins'
      data icount/0/
c      
      if(icount.eq.0)then
        lcmx=0
c       pas de trace
        tracet=0
        goto 3
      endif
      if(nuetiq.le.0)then
        oldetiq=nuetiq
      elseif(nuetiq.eq.consol)then
        oldetiq=consol
      endif
c
c
c
2     continue
      ptbuf=ptbuf+1
      if(ptbuf.gt.lcmx)goto 3
      if(buf(ptbuf:ptbuf).eq.' ')goto 2 

      if(buf(ptbuf:ptbuf).eq.'>')then
        type=gtt
        typval=type
        return
      elseif(buf(ptbuf:ptbuf).eq.'<')then
        type=ltt
        typval=type
        return
      elseif(buf(ptbuf:ptbuf).eq.'&')then
        type=andd
        typval=type
        return
      elseif(buf(ptbuf:ptbuf).eq.'|')then
        type=orr
        typval=type
        return
      elseif(buf(ptbuf:ptbuf).eq.'~')then
        type=nott
        typval=type
        return
      endif
      if(ptbuf+1.le.lcmx)then
        if(buf(ptbuf:ptbuf+1).eq.'==')then
          type=eqq
          ptbuf=ptbuf+1
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+1).eq.'**')then
          type=expon
          ptbuf=ptbuf+1
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+1).eq.'>=')then
          type=geq
          ptbuf=ptbuf+1
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+1).eq.'<=')then
          type=leq
          ptbuf=ptbuf+1
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+1).eq.'/='
     +    .or. buf(ptbuf:ptbuf+1).eq.'<>')then
          type=neq
          ptbuf=ptbuf+1
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+1).eq.'//')then
          type=concat
          ptbuf=ptbuf+1
          typval=type
          return
        endif
      endif
      if(ptbuf+3.le.lcmx)then
        if(buf(ptbuf:ptbuf+3).eq.'.eq.')then
          type=eqq
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.ge.')then
          type=geq
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.le.')then
          type=leq
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.ne.')then
          type=neq
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.gt.')then
          type=gtt
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.lt.')then
          type=ltt
          ptbuf=ptbuf+3
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+3).eq.'.or.')then
          type=orr
          ptbuf=ptbuf+3
          typval=type
          return
        endif
      endif
      if(ptbuf+4.le.lcmx)then
        if(buf(ptbuf:ptbuf+4).eq.'.and.')then
          type=andd
          ptbuf=ptbuf+4
          typval=type
          return
        elseif(buf(ptbuf:ptbuf+4).eq.'.not.')then
          type=nott
          ptbuf=ptbuf+4
          typval=type
          return
        endif
      endif
      if(ptbuf+5.le.lcmx)then
        if(buf(ptbuf:ptbuf+5).eq.'.true.')then
          type=991
          ptbuf=ptbuf+5
          typval=type
          ival=vrais
          return
        endif
      endif
      if(ptbuf+6.le.lcmx)then
        if(buf(ptbuf:ptbuf+6).eq.'.false.')then
          type=992
          ptbuf=ptbuf+6
          typval=type
          ival=faux
          return
        endif
      endif

c     
c     teste si c'est un caractere special
c
c     on saute  le point
      if(buf(ptbuf:ptbuf).ne.'.')then
        if(buf(ptbuf:ptbuf).eq.'''')goto 100
        do i=1,nbspc
          if(buf(ptbuf:ptbuf).eq.specia(i:i))goto 100
        enddo
c       teste si commentaire on-line  !
        if(buf(ptbuf:ptbuf).eq.'!')then
c         on saute tout et on lit la carte suivante
          goto 3
        endif
      endif
c

c     teste si c'est un nombre
      sizden=0
      if(zgnumm(buf)) then
        type=nombre
         if(dbg)print*,'zgscan:nombre type=',type
         return
      endif



c     c'est un ident ou un mot cle
c     teste si c'est un alpha + @ et _
      if((lge(buf(ptbuf:ptbuf),'A').and.lle(buf(ptbuf:ptbuf),'Z')).or.
     &   (lge(buf(ptbuf:ptbuf),'a').and.lle(buf(ptbuf:ptbuf),'z')).or.
     &     buf(ptbuf:ptbuf).eq.'@'.or.buf(ptbuf:ptbuf).eq.'_')goto 300
      goto  100

300   continue
      sizden=sizden+1
      ident(sizden:sizden)=buf(ptbuf:ptbuf)
      ptbuf=ptbuf+1
      if(ptbuf.gt.lcmx)goto 900
c     teste si c'est un alpha_nu + '@' + '_' + '$'
      if((lge(buf(ptbuf:ptbuf),'A').and.lle(buf(ptbuf:ptbuf),'Z')).or.
     & (lge(buf(ptbuf:ptbuf),'a').and.lle(buf(ptbuf:ptbuf),'z'))
     & .or.buf(ptbuf:ptbuf).eq.'@'
     & .or.buf(ptbuf:ptbuf).eq.'_'
     & .or.buf(ptbuf:ptbuf).eq.'$'
     & .or.(lge(buf(ptbuf:ptbuf),'0').and.lle(buf(ptbuf:ptbuf),'9'))
     + )goto 300
      ptbuf=ptbuf-1
900   continue
c     fin de l'identificateur il est dans ident et a sizden caracs
c              ===================================================
c
c
c     teste si mot cles
      do i=1,nbcles
        ptcles=adr(i)
        if(nbc(i).ne.sizden)goto 20
        k=nbc(i)
        do j=1,k
          l=ptcles+j-1
          if(cles(l).ne.ident(j:j))then
            goto 20
          endif
        enddo
        type=val(i)
        typval=type
        do ii=sizden+1,80
          ident(ii:ii)=' '
        enddo
        if(dbg)print*,'zgscan: mot cle:''',ident(1:sizden),'''  type='
     +               ,type
        return
20      continue
      enddo
      type=id
      typval=type
      do i=sizden+1,80
        ident(i:i)=' '
      enddo
      if(dbg)then
       print*,'zgscan:identificateur:"',ident(1:sizden),'"  type=',type
      endif
      return

100   continue
c     carac special
      type=ichar(buf(ptbuf:ptbuf))
      if(ptbuf+1.gt.lcmx)then
        typval=type
        if(dbg)print*,'zgscan:special  type=',type
        return
      endif
      
c     teste si 'caracteres'
      if(buf(ptbuf:ptbuf).eq.'''')then
        sizden=0
110       continue
        ptbuf=ptbuf+1
        if(buf(ptbuf:ptbuf).ne.'''')then
c         on bouffe tout sauf '
          sizden=sizden+1
          ident(sizden:sizden)=buf(ptbuf:ptbuf)
          goto 110
        else
c         on teste si on a ''
          if(buf(ptbuf+1:ptbuf+1).eq.'''')then
            sizden=sizden+1
            ident(sizden:sizden)=buf(ptbuf:ptbuf)
            ptbuf=ptbuf+1
            goto 110
          endif
        endif
c       la chaine est dans ident et a sizden caracteres
c          ============================================
        type=stringg
        typval=type
        do i=sizden+1,80
          ident(i:i)=' '
        enddo
        if(dbg)print*,'stringg:''',ident(1:sizden),'''  type=',type
        return
      endif
      typval=type
      if(dbg)print*,'special?  type=',type,'  "',buf(ptbuf:ptbuf),'"'
      return
c
c
c
c     lecture de la carte
3     continue
      ptbuf=0
      icount=icount+1
31    continue
      ferr=.false.
      fend=.false.
      if(nuetiq.eq.consol)then
        if(listing)print*,'>'
        call zgread(5,'(a131)',ferr,fend,buf)
      elseif(nuetiq.gt.0)then
        call zgread(nuetiq,'(a131)',ferr,fend,buf)
      else
        if(icount.eq.1)then
          buf=carte
        else
         type=0
         icount=0
         return
        endif
      endif
      if(ferr)goto 40
      if(fend)goto 500
501   continue
      lcmx=0
      do i=1,131
        if(buf(i:i).ne.' ')then
          lcmx=i
        endif
      enddo
c     teste si on doit trace sur un fichier ce qu'on lit a la consol
      if(tracet.eq.99)then
c       on trace
        if(lcmx.gt.0)then
          write(tracet,*)buf(1:lcmx)
        else
          write(tracet,*)' '
        endif
      else
c       reflet sur la console
        if(lcmx.gt.0)then
          if(listing)write(*,9998)icount,buf(1:lcmx)
        endif
      endif
c     teste si carte commentaire( c en colonne 1)
      if(buf(1:1).eq.'c'.or.buf(1:1).eq.'C')goto 3
c     teste si carte suite
      if(buf(1:5).eq.'     '.and.buf(6:6).ne.' ')then
         buf(6:6)=' '
         goto 2
      endif
      goto 2

500   continue
c     end of file
      if(nuetiq.eq.consol)then
        print*,'#  EOF SUR LA CONSOLE, ON DECLANCHE FIN DE COMPIL'
        buf='run'
        ptbuf=0
        goto 501
      else
        close(nuetiq)
        if(nuetiq.eq.20)then
          nuetiq=oldetiq
          icount=0
        else
          nuetiq=nuetiq-1
        endif
        goto 31
      endif
c
40    continue
      print*,'######### erreur lecture zgscan'
      goto 31
c
9998  format(1x,i4,3x,5h>>>> ,a)
      end
