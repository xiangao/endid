# endid: Engression-Based Distributional Difference-in-Differences

Suppose we want to know whether the policy raises the lower end of the
distribution more than the upper end. We can’t tell from the average
effect. In endid we first use each unit’s own history to transform the
panel as in Lee & Wooldridge (2025). We then fit the conditional
distribution by engression allowing for nonlinearity. We can compare
quantiles (QTE), conditional means (CATE) or the whole counterfactual
distributions. We bootstrap in both cases, a common treatment date and
staggered adoption.

## See also

Useful links:

- <https://github.com/xiangao/endid>

- Report bugs at <https://github.com/xiangao/endid/issues>

## Author

**Maintainer**: Xiang Ao <xiangao@example.com>
