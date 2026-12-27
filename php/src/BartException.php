<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/**
 * Something went wrong in the engine that is not a wrong argument, such as a lack of memory or a library that cannot be loaded. Wrong
 * arguments are an \InvalidArgumentException.
 */
class BartException extends \RuntimeException
{
}
