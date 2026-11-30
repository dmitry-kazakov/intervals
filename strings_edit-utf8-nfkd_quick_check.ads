--                                                                    --
--  function                        Copyright (c)  Dmitry A. Kazakov  --
--     Strings_Edit.UTF8.NFKD_Quick_Check          Luebeck            --
--  Interface                                      Summer, 2026       --
--                                                                    --
--                                Last revision :  19:19 03 Aug 2026  --
--                                                                    --
--  This  library  is  free software; you can redistribute it and/or  --
--  modify it under the terms of the GNU General Public  License  as  --
--  published by the Free Software Foundation; either version  2  of  --
--  the License, or (at your option) any later version. This library  --
--  is distributed in the hope that it will be useful,  but  WITHOUT  --
--  ANY   WARRANTY;   without   even   the   implied   warranty   of  --
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU  --
--  General  Public  License  for  more  details.  You  should  have  --
--  received  a  copy  of  the GNU General Public License along with  --
--  this library; if not, write to  the  Free  Software  Foundation,  --
--  Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.    --
--                                                                    --
--  As a special exception, if other files instantiate generics from  --
--  this unit, or you link this unit with other files to produce  an  --
--  executable, this unit does not by  itself  cause  the  resulting  --
--  executable to be covered by the GNU General Public License. This  --
--  exception  does not however invalidate any other reasons why the  --
--  executable file might be covered by the GNU Public License.       --
--____________________________________________________________________--
--
--  This package  provides  quick check of code points for NFKD property
--  as defined by DerivedNormalizationProps file.
--
with Strings_Edit.UTF8.Normalization;

function Strings_Edit.UTF8.NFKD_Quick_Check (Value : UTF8_Code_Point)
   return Strings_Edit.UTF8.Normalization.NFKD_QC;
