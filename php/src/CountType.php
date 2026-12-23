<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** What a use of a feature by the trees is: R's argument type of get_var_counts_over_chain(), get_var_props_over_chain(), investigate_var_importance() and tidy(). */
enum CountType: string
{
    /** Every split on the feature */
    case Splits = 'splits';
    /** Every tree that splits on the feature, however often */
    case Trees = 'trees';
}
