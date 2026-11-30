module Network.HTTP2.TLS.Internal (
    module Network.HTTP2.TLS.IO,
) where

-- What needs the connection's watchdog, which cannot be made from outside,
-- is left out.
import Network.HTTP2.TLS.IO hiding (
    TLSBackend (..),
    mkBackend,
    tcpIOBackend,
    watchedIOBackend,
 )
