!include 'consts.f95'
!include 'enums.f95'
!include 'macros.f95'
!include 'error.f95'
!include 'datetime.f95'
!include 'keywords.f95'
!include 'globals.f95'

MODULE headers
   USE consts
   USE macros
   USE error
   USE moddatetime
   USE keywords
   USE globals
   IMPLICIT NONE(TYPE, EXTERNAL)
   !-----------------------------------------------------------------------------
   !   headers.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !   Author:  L. Rossman
   !
   !   Header files included in most SWMM5 modules.
   !
   !   DO NOT CHANGE THE ORDER OF THE #INCLUDE STATEMENTS
   !-----------------------------------------------------------------------------
   !#define  EXTERN extern
   !use text
END MODULE headers
!use objects, objects uses enum and consts
