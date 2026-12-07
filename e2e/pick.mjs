/** Choose an option in the app's dropdown (it is not a native <select>). */
export async function pick(page, label, optionText) {
  await page.getByRole('combobox', { name: label, exact: true }).click()
  await page.getByRole('option', { name: optionText, exact: true }).first().click()
}
