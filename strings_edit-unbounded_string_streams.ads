--                                                                    --
--  package                         Copyright (c)  Dmitry A. Kazakov  --
--     Strings_Edit.                               Luebeck            --
--        Unbounded_String_Streams                 Autumn, 2026       --
--  Interface                                                                  --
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
--  The package provides  stream interface to Unbounded_String.  Reading
--  from  the stream takes data from the string.  Writing appends data to
--  the string.
--
with Ada.Streams;            use Ada.Streams;
with Ada.Strings.Unbounded;  use Ada.Strings.Unbounded;

with System.Storage_Elements;

package Strings_Edit.Unbounded_String_Streams is
--
-- Unbounded_String_Stream -- A string stream, when read,  Data starting
--                            at  Position  is  the   amount   of   data
-- available to read. When written the data are  added  to  the  end  of
-- Data.
--
   type Unbounded_String_Stream is new Root_Stream_Type with record
      Position : Positive := 1;
      Data     : Unbounded_String;
   end record;
--
-- Get_Size -- Number of stream elements available to write or to read
--
--    Stream - The stream object
--
   function Get_Size (Stream : Unbounded_String_Stream)
      return Stream_Element_Count;
--
-- Read -- Overrides Ada.Streams...
--
-- Reading starts at Stream.Position and advances it further.
--
   procedure Read
             (  Stream : in out Unbounded_String_Stream;
                Item   : out Stream_Element_Array;
                Last   : out Stream_Element_Offset
             );
--
-- Rewind -- The stream
--
--    Stream - The stream object
--
-- This procedure moves Stream.Position to the  beginning.  This  undoes
-- all reading actions.
--
   procedure Rewind (Stream : in out Unbounded_String_Stream);
--
-- Unread -- The contents of the stream available to read
--
--    Stream - The stream object
--
-- Returns :
--
--    String unread
--
   function Unread (Stream : Unbounded_String_Stream) return String;
--
-- Write -- Overrides Ada.Streams...
--
-- Exceptions :
--
--    End_Error - No room in the string
--
   procedure Write
             (  Stream : in out Unbounded_String_Stream;
                Item   : Stream_Element_Array
             );

private
   use System.Storage_Elements;

   pragma Inline (Get_Size);
--
-- Char_Count -- Number of characters per string elements
--
   Char_Count : constant := Stream_Element'Size / Character'Size;
--
-- Stream_Element'Size must be a  multiple  of  Character'Size  and  the
-- later be a multiple of Storage_Element'Size.
--
   subtype Confirmed is Boolean range True..True;
   Assert : constant Confirmed :=
            (  Char_Count * Character'Size = Stream_Element'Size
            and then
               Character'Size mod Storage_Element'Size = 0
            );
end Strings_Edit.Unbounded_String_Streams;
