<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** What a regression models: the response, or its logarithm (R's response_transform). */
enum ResponseTransform: int
{
    /** The response as it is */
    case None = 0;
    /** log(y), for a response above 0; predictions are on the scale of y */
    case Log = 1;
}
