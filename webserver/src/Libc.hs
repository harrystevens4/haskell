module Libc where

import Foreign.C.Error
import Foreign.C.String
import Foreign.C.Types
import Foreign.Marshal.Alloc
import Foreign.Ptr
foreign import ccall "unistd.h chroot" libc_chroot :: CString -> IO CInt
foreign import ccall "string.h strerror" libc_strerror :: CInt -> IO CString
foreign import ccall "strftime" libc_strftime :: CString -> CSize -> CString -> Ptr () -> IO ()
foreign import ccall "localtime" libc_localtime :: Ptr CLong -> IO (Ptr ())
foreign import ccall "time" libc_time :: Ptr CLong -> IO CLong

chroot :: FilePath -> IO ()
chroot path = do
    status <- withCAString path libc_chroot
    Errno errno <- getErrno
    errorMsg <- libc_strerror errno >>= peekCString
    if status /= 0 then error $ "chroot failed: " ++ errorMsg else pure ()

strftime :: String -> IO String
strftime fmt = do
    timePtr <- malloc
    _ <- libc_time timePtr
    tm <- libc_localtime timePtr
    outputBuffer <- mallocBytes 1024
    withCString fmt $ \f -> libc_strftime outputBuffer 1024 f tm
    outputStr <- peekCString outputBuffer
    free outputBuffer
    free timePtr
    pure outputStr
