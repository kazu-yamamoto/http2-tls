module Network.HTTP2.TLS.Internal (
    module Network.HTTP2.TLS.IO,
) where

-- What needs the connection's watchdog, which cannot be made from outside,
-- is left out, and so is what only the runners use.
import Network.HTTP2.TLS.IO hiding (
    TLSBackend (..),
    mkBackend,
    requireH2,
    tcpIOBackend,
    watchedIOBackend,
 )
