--                                                                    --
--  package                         Copyright (c)  Dmitry A. Kazakov  --
--     Strings_Edit.                               Luebeck            --
--        Unbounded_String_Streams                 Autumn, 2026       --
--  Implementation                                                    --
--                                Last revision :  10:24 29 Nov 2026  --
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
with Ada.IO_Exceptions;  use Ada.IO_Exceptions;

package body Strings_Edit.Unbounded_String_Streams is

   function Get_Size (Stream : Unbounded_String_Stream)
      return Stream_Element_Count is
   begin
      return
      (  Stream_Element_Offset
         (  Length (Stream.Data)
         -  Stream.Position
         +  1
         )
      /  Char_Count
      );
   end Get_Size;

   procedure Read
             (  Stream : in out Unbounded_String_Stream;
                Item   : out Stream_Element_Array;
                Last   : out Stream_Element_Offset
             )  is
   begin
      if Stream.Position > Length (Stream.Data) then
         raise End_Error;
      end if;
      Last := Item'First - 1;
      for Index in Item'Range loop
         declare
            Data : String (1..Char_Count);
            pragma Import (Ada, Data);
            for Data'Address use Item (Index)'Address;
         begin
            for Character in Data'Range loop
               Data (Character) :=
                  Element (Stream.Data, Stream.Position);
               Stream.Position := Stream.Position +  Char_Count;
            end loop;
            Last := Index;
         end;
      end loop;
   end Read;

   procedure Rewind (Stream : in out Unbounded_String_Stream) is
   begin
      Stream.Position := 1;
   end Rewind;

   procedure Write
             (  Stream : in out Unbounded_String_Stream;
                Item   : Stream_Element_Array
             )  is
      subtype Item_String is String (1..Item'Length * Char_Count);
      Data : Item_String;
      pragma Import (Ada, Data);
      for Data'Address use Item'Address;
   begin
      Append (Stream.Data, Data);
   end Write;

   function Unread (Stream : Unbounded_String_Stream) return String is
   begin
      return Slice (Stream.Data, Stream.Position, Length (Stream.Data));
   end Unread;

end Strings_Edit.Unbounded_String_Streams;
