      subroutine ygibbs
      include 'emc2_commons.ins'
      integer prenu,pptvoi,pvois,plibre,lvois,err,pfold,pfnew
      character*256 buf

      if(nbs.le.0.or.nbt.le.0) return
      prenu  = 1
      pptvoi  = prenu + nbs + 1
      pvois  = pptvoi + nbs + 1
      lvois  = lwork - pvois + 1 - 3*nbt
      call gibbsv(work(pptvoi),work(pvois),lvois,work(prenu)
     +           ,work(lwork-3*nbt+1),err)
      if(err.ne.0) return
      plibre = pvois + lvois
      if(lwork-plibre+1.ge.nbs*11+1) then
        call gibbsa(nbs,work(pptvoi),work(pvois),work(prenu)
     +             ,work(plibre        )
     +             ,work(plibre+  nbs  )
     +             ,work(plibre+3*nbs+1)
     +             ,work(plibre+4*nbs+1)
     +             ,work(plibre+5*nbs+1)
     +             ,work(plibre+6*nbs+2)
     +             ,work(plibre+7*nbs+2)
     +             ,pfold,pfnew,0,6)
        if(pfnew.ge.pfold) then
          write (buf,'(a,2(a,i10))') 'on ne renumerote pas parce que :',
     +       'profile avant =',pfold,' , profile apres =',pfnew
          call scrtch(buf)
        else
          write (buf,'(a,2(a,i10))') 'on renumerote :',
     +       'profile avant =',pfold,' , profile apres =',pfnew
         call scrtch(buf)
         call mshrnm(work(prenu),work(pptvoi),xwork(pptvoi))
        endif
      else
        print *,' plibre =',plibre
        print *,' long util =',lwork-plibre+1
        print *,' long demande =',nbs*3+1
        call scrtch('PAS ASSEZ DE PLACE MEMORE POUR RENUMEROTER')
      endif
      end
